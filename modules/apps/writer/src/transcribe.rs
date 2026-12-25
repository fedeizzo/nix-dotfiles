//! Client of the OpenAI transcription APIs: Realtime for a preview while recording, and the file
//! endpoint for the final transcript. Live decoding sees little context, so background noise makes
//! it invent or lose words that the pass over the whole recording gets right.

use std::io::ErrorKind;
use std::net::TcpStream;
use std::sync::mpsc::Receiver;
use std::time::Duration;

use base64::Engine;
use base64::engine::general_purpose::STANDARD;
use serde_json::{Value, json};
use tungstenite::http::Uri;
use tungstenite::{Message, WebSocket};

use crate::config::Config;
use crate::{Result, SAMPLE_RATE};

/// Long enough for the model to load.
const REPLY_TIMEOUT: Duration = Duration::from_secs(180);
/// How long to look for new text after each block of audio.
const POLL_TIMEOUT: Duration = Duration::from_millis(1);

/// Transcribes the audio once its sender hangs up. Until then, calls `on_text` with a preview of
/// the transcript so far on every update. A `cancelled` recording is not sent for the final
/// transcript.
pub fn transcribe(
    config: &Config,
    blocks: &Receiver<Vec<f32>>,
    on_text: impl FnMut(&str),
    cancelled: impl Fn() -> bool,
) -> Result<String> {
    let mut pcm = Vec::new();
    if let Err(error) = preview(config, blocks, &mut pcm, on_text) {
        eprintln!("No preview: {error}");
        for samples in blocks {
            pcm.extend(to_pcm16(&samples));
        }
    }
    if cancelled() {
        return Err("Cancelled".into());
    }
    if pcm.is_empty() {
        return Err("No audio recorded".into());
    }
    transcribe_file(config, &pcm)
}

/// Streams the audio until its sender hangs up, and collects it in `pcm`.
fn preview(
    config: &Config,
    blocks: &Receiver<Vec<f32>>,
    pcm: &mut Vec<u8>,
    mut on_text: impl FnMut(&str),
) -> Result<()> {
    // http becomes ws, and https becomes wss.
    let uri: Uri = format!(
        "{}/realtime?intent=transcription&model={}",
        config.url.replacen("http", "ws", 1),
        config.model
    )
    .parse()?;
    let host = uri.host().ok_or("url has no host")?;
    let default_port = if uri.scheme_str() == Some("ws") {
        80
    } else {
        443
    };
    let tcp = TcpStream::connect((host, uri.port_u16().unwrap_or(default_port)))?;
    tcp.set_nodelay(true)?;
    tcp.set_read_timeout(Some(REPLY_TIMEOUT))?;
    // The clone shares the socket, so timeouts set on `tcp` apply below the TLS stream.
    let (mut socket, _) =
        tungstenite::client_tls(uri, tcp.try_clone()?).map_err(|error| error.to_string())?;

    if !config.language.is_empty() {
        let transcription = json!({"model": config.model, "language": config.language});
        let session = json!({
            "type": "transcription",
            "audio": {"input": {"transcription": transcription}},
        });
        send(
            &mut socket,
            json!({"type": "session.update", "session": session}),
        )?;
    }

    let mut text = String::new();
    tcp.set_read_timeout(Some(POLL_TIMEOUT))?;
    for samples in blocks {
        let block = to_pcm16(&samples);
        pcm.extend(&block); // first, so a failure below does not lose it
        if block.is_empty() {
            continue;
        }
        let audio = STANDARD.encode(block);
        send(
            &mut socket,
            json!({"type": "input_audio_buffer.append", "audio": audio}),
        )?;
        while let Some(event) = receive(&mut socket)? {
            if let Some(delta) = text_delta(&event)? {
                text.push_str(delta);
                on_text(&text);
            }
        }
    }
    let _ = socket.close(None);
    Ok(())
}

fn transcribe_file(config: &Config, pcm: &[u8]) -> Result<String> {
    const BOUNDARY: &str = "writer-3f1c9a7e5b2d4860";
    let mut body = Vec::new();
    let mut fields = vec![("model", &config.model)];
    if !config.language.is_empty() {
        fields.push(("language", &config.language));
    }
    for (name, value) in fields {
        body.extend(
            format!(
                "--{BOUNDARY}\r\nContent-Disposition: form-data; name=\"{name}\"\r\n\r\n{value}\r\n"
            )
            .into_bytes(),
        );
    }
    body.extend(
        format!(
            "--{BOUNDARY}\r\nContent-Disposition: form-data; name=\"file\"; \
             filename=\"audio.wav\"\r\nContent-Type: audio/wav\r\n\r\n"
        )
        .into_bytes(),
    );
    body.extend(wav_header(pcm.len() as u32));
    body.extend(pcm);
    body.extend(format!("\r\n--{BOUNDARY}--\r\n").into_bytes());

    let mut response = ureq::post(format!("{}/audio/transcriptions", config.url))
        .config()
        .timeout_global(Some(REPLY_TIMEOUT))
        .http_status_as_error(false)
        .build()
        .header(
            "Content-Type",
            format!("multipart/form-data; boundary={BOUNDARY}"),
        )
        .send(&body[..])?;
    let reply = response.body_mut().read_to_string()?;
    if !response.status().is_success() {
        return Err(format!("{}: {}", response.status(), reply.trim()).into());
    }
    let reply: Value = serde_json::from_str(&reply)?;
    let text = reply["text"].as_str().ok_or("The reply has no text")?;
    Ok(text.to_owned())
}

fn to_pcm16(samples: &[f32]) -> Vec<u8> {
    samples
        .iter()
        .flat_map(|sample| ((sample * 32767.0) as i16).to_le_bytes()) // the cast saturates
        .collect()
}

fn wav_header(data_len: u32) -> Vec<u8> {
    let rate = SAMPLE_RATE as u32;
    let mut header = Vec::with_capacity(44);
    header.extend(b"RIFF");
    header.extend((36 + data_len).to_le_bytes());
    header.extend(b"WAVEfmt ");
    header.extend(16u32.to_le_bytes());
    header.extend(1u16.to_le_bytes()); // PCM
    header.extend(1u16.to_le_bytes()); // channels
    header.extend(rate.to_le_bytes());
    header.extend((rate * 2).to_le_bytes()); // bytes per second
    header.extend(2u16.to_le_bytes()); // bytes per frame
    header.extend(16u16.to_le_bytes()); // bits per sample
    header.extend(b"data");
    header.extend(data_len.to_le_bytes());
    header
}

type Socket = WebSocket<tungstenite::stream::MaybeTlsStream<TcpStream>>;

fn send(socket: &mut Socket, event: Value) -> Result<()> {
    Ok(socket.send(Message::text(event.to_string()))?)
}

/// The next event, or `None` if there is none within the read timeout.
fn receive(socket: &mut Socket) -> Result<Option<Value>> {
    loop {
        match socket.read() {
            Ok(Message::Text(text)) => return Ok(Some(serde_json::from_str(&text)?)),
            Ok(Message::Close(_)) => return Err("The server closed the connection".into()),
            Ok(_) => {}
            Err(tungstenite::Error::Io(error))
                if matches!(error.kind(), ErrorKind::WouldBlock | ErrorKind::TimedOut) =>
            {
                return Ok(None);
            }
            Err(error) => return Err(error.into()),
        }
    }
}

/// The new text in an event, if any.
fn text_delta(event: &Value) -> Result<Option<&str>> {
    match event["type"].as_str() {
        Some("conversation.item.input_audio_transcription.delta") => Ok(event["delta"].as_str()),
        Some("error") => Err(event["error"].to_string().into()),
        _ => Ok(None),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn events_give_text_or_errors() {
        let delta = json!({
            "type": "conversation.item.input_audio_transcription.delta",
            "delta": " you",
        });
        assert_eq!(text_delta(&delta).unwrap(), Some(" you"));
        assert_eq!(
            text_delta(&json!({"type": "session.created"})).unwrap(),
            None
        );
        let error = json!({"type": "error", "error": {"message": "boom"}});
        assert!(text_delta(&error).unwrap_err().to_string().contains("boom"));
    }

    #[test]
    fn pcm_saturates() {
        assert_eq!(to_pcm16(&[0.0, 2.0]), [0, 0, 0xff, 0x7f]);
        assert_eq!(wav_header(0).len(), 44);
    }
}
