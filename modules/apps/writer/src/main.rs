//! Small dictation tool. Run it once to record, run it again to stop, or press Esc to cancel. An overlay at the top of the
//! screen shows the microphone spectrum and a preview of the transcript while you speak; the final
//! transcript is typed into the focused window.
//!
//! GTK allows one instance per application ID, so the second run only sends an `activate` to the
//! first one. The process exits when the last session ends.

mod config;
mod overlay;
mod spectrum;
mod transcribe;

use std::cell::RefCell;
use std::error::Error;
use std::io::{Read, Write};
use std::process::{Child, ChildStdout, Command, Stdio};
use std::rc::Rc;
use std::sync::mpsc;
use std::time::Duration;

use async_channel::Sender;
use gtk::prelude::*;
use gtk::{gio, glib};
use gtk4 as gtk;

use config::Config;
use overlay::Overlay;
use spectrum::{BARS, Spectrum};

/// The realtime API accepts only this rate.
const SAMPLE_RATE: usize = 24_000;
/// 43 ms of audio, which is also what pw-record writes at once (4096 bytes of f32).
const BLOCK_SAMPLES: usize = 1024;

const ERROR_LINGER: Duration = Duration::from_secs(4);

type Result<T> = std::result::Result<T, Box<dyn Error + Send + Sync>>;

enum Event {
    /// Bar heights from 0 to 1.
    Levels([f32; BARS]),
    /// The preview of the transcript so far.
    Text(String),
    /// The final transcript.
    Done(String),
    Cancel,
    Error(String),
}

fn main() -> glib::ExitCode {
    let app = gtk::Application::builder()
        .application_id("dev.fedeizzo.writer")
        .build();
    let (config, config_error) = match Config::load() {
        Ok(config) => (config, None),
        Err(error) => (Config::default(), Some(error.to_string())),
    };
    let overlay_config = config.overlay.clone();
    app.connect_startup(move |_| overlay::load_css(&overlay_config));

    let recorder: Rc<RefCell<Option<Child>>> = Rc::default();
    app.connect_activate(move |app| {
        if let Some(child) = &*recorder.borrow() {
            // SIGTERM makes pw-record flush its buffer. The child is not reaped until the session
            // ends, so the PID cannot have been reused.
            unsafe { libc::kill(child.id() as i32, libc::SIGTERM) };
            return;
        }
        let audio = match &config_error {
            Some(error) => Err(error.clone()),
            None => record().map_err(|error| format!("pw-record: {error}")),
        };
        start_session(app, &recorder, &config, audio);
    });
    app.run()
}

fn start_session(
    app: &gtk::Application,
    recorder: &Rc<RefCell<Option<Child>>>,
    config: &Config,
    recording: std::result::Result<(Child, ChildStdout), String>,
) {
    let (sender, events) = async_channel::unbounded();
    let weak_sender = sender.downgrade(); // does not keep the session going
    match recording {
        Ok((child, audio)) => {
            *recorder.borrow_mut() = Some(child);
            // Listening has its own thread, so no audio is lost while the model loads.
            let (blocks, received) = mpsc::channel();
            let levels = sender.clone();
            let max_blocks = config.max_duration_secs as usize * SAMPLE_RATE / BLOCK_SAMPLES;
            std::thread::spawn(move || listen(audio, max_blocks, &blocks, &levels));
            let config = config.clone();
            std::thread::spawn(move || {
                if let Err(error) = dictate(&config, &received, &sender) {
                    let _ = sender.send_blocking(Event::Error(error.to_string()));
                }
            });
        }
        Err(error) => {
            let _ = sender.send_blocking(Event::Error(error));
            drop(sender);
        }
    }

    let recorder = recorder.clone();
    let linger = Duration::from_millis(config.overlay.linger_ms);
    let overlay = Overlay::new(app, &config.overlay, move || {
        if let Some(sender) = weak_sender.upgrade() {
            let _ = sender.send_blocking(Event::Cancel);
        }
    });
    glib::spawn_future_local(async move {
        let mut linger = linger;
        // Ends when both threads are done, or on Esc.
        while let Ok(event) = events.recv().await {
            match event {
                Event::Levels(levels) => overlay.set_levels(levels),
                Event::Text(text) => overlay.set_text(&text),
                Event::Done(text) => {
                    overlay.set_text(&text);
                    overlay.release_keyboard().await;
                    let typed = gio::spawn_blocking(move || type_text(&text)).await;
                    if let Ok(Err(error)) = typed {
                        overlay.set_error(&error.to_string());
                        linger = ERROR_LINGER;
                    }
                }
                Event::Cancel => {
                    linger = Duration::ZERO;
                    break;
                }
                Event::Error(error) => {
                    overlay.set_error(&error);
                    overlay.release_keyboard().await;
                    linger = ERROR_LINGER;
                }
            }
        }
        drop(events); // tells the threads to stop, before the recording ends
        // From here a new run starts a new session, even while this overlay is still visible.
        if let Some(mut child) = recorder.borrow_mut().take() {
            let _ = child.kill();
            let _ = child.wait();
        }
        glib::timeout_future(linger).await;
        overlay.close();
    });
}

fn record() -> std::io::Result<(Child, ChildStdout)> {
    let mut child = Command::new("pw-record")
        .args(["--raw", "--format", "f32", "--channels", "1", "--rate"])
        .args([&SAMPLE_RATE.to_string(), "-"])
        .stdout(Stdio::piped())
        .spawn()?;
    let audio = child.stdout.take().expect("stdout is piped");
    Ok((child, audio))
}

/// Forwards the recording until it stops, or until the transcription fails and hangs up.
fn listen(
    mut audio: ChildStdout,
    max_blocks: usize,
    blocks: &mpsc::Sender<Vec<f32>>,
    events: &Sender<Event>,
) {
    let mut spectrum = Spectrum::new();
    for _ in 0..max_blocks {
        let mut bytes = Vec::with_capacity(BLOCK_SAMPLES * 4);
        let read = audio
            .by_ref()
            .take(BLOCK_SAMPLES as u64 * 4)
            .read_to_end(&mut bytes);
        let samples: Vec<f32> = bytes
            .chunks_exact(4)
            .map(|b| f32::from_le_bytes([b[0], b[1], b[2], b[3]]))
            .collect();
        let last = read.is_err() || samples.len() < BLOCK_SAMPLES;
        if !last {
            let _ = events.send_blocking(Event::Levels(spectrum.levels(&samples)));
        }
        if blocks.send(samples).is_err() || last {
            break;
        }
    }
    let _ = events.send_blocking(Event::Levels([0.0; BARS]));
}

fn dictate(
    config: &Config,
    blocks: &mpsc::Receiver<Vec<f32>>,
    events: &Sender<Event>,
) -> Result<()> {
    let text = transcribe::transcribe(
        config,
        blocks,
        |text| {
            let _ = events.send_blocking(Event::Text(text.to_owned()));
        },
        || events.is_closed(),
    )?;
    let text = text.trim();
    if text.is_empty() {
        return Err("No speech recognized".into());
    }
    let _ = events.send_blocking(Event::Done(text.to_owned()));
    Ok(())
}

fn type_text(text: &str) -> Result<()> {
    if let Err(error) = pipe_to("wtype", &["-"], text) {
        pipe_to("wl-copy", &[], text)?;
        return Err(format!("Copied to the clipboard, typing failed: {error}").into());
    }
    Ok(())
}

/// Sends the text on stdin, so it does not show up in the process list.
fn pipe_to(program: &str, args: &[&str], text: &str) -> Result<()> {
    let mut child = Command::new(program)
        .args(args)
        .stdin(Stdio::piped())
        .spawn()
        .map_err(|error| format!("{program}: {error}"))?;
    let written = child
        .stdin
        .take()
        .expect("stdin is piped")
        .write_all(text.as_bytes());
    let status = child.wait()?;
    if !status.success() {
        return Err(format!("{program}: {status}").into());
    }
    Ok(written?)
}
