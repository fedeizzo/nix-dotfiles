//! The window at the top of the screen: spectrum bars with the transcript below.

use std::cell::Cell;
use std::rc::Rc;
use std::time::Duration;

use gtk::prelude::*;
use gtk::{cairo, gdk, glib};
use gtk4 as gtk;
use gtk4_layer_shell::{Edge, KeyboardMode, Layer, LayerShell};

use crate::config::OverlayConfig;
use crate::spectrum::BARS;

const BAR_WIDTH: f64 = 5.0;
const BAR_GAP: f64 = 3.0;
const BARS_WIDTH: f64 = BARS as f64 * (BAR_WIDTH + BAR_GAP) - BAR_GAP;
const BARS_HEIGHT: f64 = 36.0;
/// How fast bars move to a new level: they jump up and fall back slowly.
const RISE_SECONDS: f32 = 0.03;
const FALL_SECONDS: f32 = 0.15;

type Levels = Rc<Cell<[f32; BARS]>>;

pub struct Overlay {
    window: gtk::ApplicationWindow,
    label: gtk::Label,
    levels: Levels,
    max_chars: usize,
}

pub fn load_css(config: &OverlayConfig) {
    let OverlayConfig {
        background,
        text_color,
        bar_color,
        font_size,
        ..
    } = config;
    let css = gtk::CssProvider::new();
    css.load_from_string(&format!(
        "window.writer {{ background: transparent; }}
        window.writer > box {{
          background: {background};
          color: {bar_color};
          border-radius: 14px;
          padding: 12px 20px;
        }}
        window.writer label {{ color: {text_color}; font-size: {font_size}px; }}
        window.writer label.error {{ color: #ff8080; }}"
    ));
    gtk::style_context_add_provider_for_display(
        &gdk::Display::default().expect("no display"),
        &css,
        gtk::STYLE_PROVIDER_PRIORITY_APPLICATION,
    );
}

impl Overlay {
    /// Shows a click-through window above all others, fullscreen ones included. It holds the
    /// keyboard to receive Esc, until `release_keyboard`.
    pub fn new(
        app: &gtk::Application,
        config: &OverlayConfig,
        on_escape: impl Fn() + 'static,
    ) -> Self {
        let levels = Levels::default();
        let label = gtk::Label::builder()
            .wrap(true)
            .max_width_chars(80)
            .visible(false)
            .build();
        let content = gtk::Box::new(gtk::Orientation::Vertical, 8);
        content.append(&bars(&levels));
        content.append(&label);

        let window = gtk::ApplicationWindow::builder()
            .application(app)
            .child(&content)
            .css_classes(["writer"])
            .build();
        window.init_layer_shell();
        window.set_namespace(Some("writer"));
        window.set_layer(Layer::Overlay);
        window.set_keyboard_mode(KeyboardMode::Exclusive);
        window.set_anchor(Edge::Top, true);
        window.set_margin(Edge::Top, config.margin_top);
        window.connect_map(|window| {
            if let Some(surface) = window.surface() {
                surface.set_input_region(Some(&cairo::Region::create()));
            }
        });
        let keys = gtk::EventControllerKey::new();
        keys.connect_key_pressed(move |_, key, _, _| {
            if key == gdk::Key::Escape {
                on_escape();
            }
            glib::Propagation::Stop
        });
        window.add_controller(keys);
        window.present();
        Self {
            window,
            label,
            levels,
            max_chars: config.max_chars,
        }
    }

    pub fn set_levels(&self, levels: [f32; BARS]) {
        self.levels.set(levels);
    }

    pub fn set_text(&self, text: &str) {
        self.label.set_text(tail(text.trim_start(), self.max_chars));
        self.label.set_visible(true);
    }

    pub fn set_error(&self, error: &str) {
        self.label.add_css_class("error");
        self.set_text(error);
    }

    /// Gives the keyboard back to the window that had it, and waits until that happened.
    pub async fn release_keyboard(&self) {
        self.window.set_keyboard_mode(KeyboardMode::None);
        for _ in 0..50 {
            if !self.window.is_active() {
                break;
            }
            glib::timeout_future(Duration::from_millis(10)).await;
        }
        // The compositor tells the other window right after this one.
        glib::timeout_future(Duration::from_millis(30)).await;
    }

    pub fn close(&self) {
        self.window.close();
    }
}

/// Bars that move smoothly to the levels, which change less often than the screen refreshes.
fn bars(levels: &Levels) -> gtk::DrawingArea {
    let area = gtk::DrawingArea::builder()
        .content_width(BARS_WIDTH as i32)
        .content_height(BARS_HEIGHT as i32)
        .halign(gtk::Align::Center)
        .build();

    let shown = Levels::default();
    let drawn = shown.clone();
    area.set_draw_func(move |area, cairo, _, _| {
        let color = area.color();
        cairo.set_source_rgba(
            color.red().into(),
            color.green().into(),
            color.blue().into(),
            color.alpha().into(),
        );
        for (i, level) in drawn.get().into_iter().enumerate() {
            let height = (f64::from(level) * BARS_HEIGHT).max(2.0);
            let x = i as f64 * (BAR_WIDTH + BAR_GAP);
            cairo.rectangle(x, BARS_HEIGHT - height, BAR_WIDTH, height);
        }
        let _ = cairo.fill();
    });

    let levels = levels.clone();
    let last_frame = Cell::new(None);
    area.add_tick_callback(move |area, clock| {
        let now = clock.frame_time(); // microseconds
        let elapsed = (now - last_frame.replace(Some(now)).unwrap_or(now)) as f32 / 1e6;
        let (from, to) = (shown.get(), levels.get());
        shown.set(std::array::from_fn(|i| {
            let seconds = if to[i] > from[i] {
                RISE_SECONDS
            } else {
                FALL_SECONDS
            };
            to[i] + (from[i] - to[i]) * (-elapsed / seconds).exp()
        }));
        area.queue_draw();
        glib::ControlFlow::Continue
    });
    area
}

/// The last `max` characters, starting at a word.
fn tail(text: &str, max: usize) -> &str {
    let Some((start, _)) = text.char_indices().rev().nth(max) else {
        return text;
    };
    let cut = &text[start..];
    cut.find(' ').map_or(cut, |space| &cut[space + 1..])
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn tail_keeps_whole_words() {
        assert_eq!(tail("short", 10), "short");
        assert_eq!(tail("one two three", 9), "two three");
        assert_eq!(tail("però così è", 6), "così è");
    }
}
