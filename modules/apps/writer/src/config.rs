//! `$XDG_CONFIG_HOME/writer/config.toml`. Every key is optional.

use std::io::ErrorKind;

use gtk4::glib;
use serde::Deserialize;

use crate::Result;

#[derive(Debug, Clone, PartialEq, Deserialize)]
#[serde(default, deny_unknown_fields)]
pub struct Config {
    /// Base URL of the OpenAI-compatible API, `https://` or `http://`.
    pub url: String,
    pub model: String,
    /// Language hint for the model; empty lets it detect the language.
    pub language: String,
    /// Recording stops by itself after this time.
    pub max_duration_secs: u32,
    pub overlay: OverlayConfig,
}

#[derive(Debug, Clone, PartialEq, Deserialize)]
#[serde(default, deny_unknown_fields)]
pub struct OverlayConfig {
    /// Distance from the top of the screen in pixels.
    pub margin_top: i32,
    pub font_size: u32,
    /// Longer transcripts show only their end.
    pub max_chars: usize,
    /// How long the final transcript stays visible.
    pub linger_ms: u64,
    // Any CSS color.
    pub background: String,
    pub text_color: String,
    pub bar_color: String,
}

impl Default for Config {
    fn default() -> Self {
        Self {
            url: "https://llama.fedeizzo.dev/v1".into(),
            model: "qwen3-asr".into(),
            language: String::new(),
            max_duration_secs: 300,
            overlay: OverlayConfig::default(),
        }
    }
}

impl Default for OverlayConfig {
    fn default() -> Self {
        Self {
            margin_top: 12,
            font_size: 17,
            max_chars: 240,
            linger_ms: 1500,
            background: "rgba(20, 20, 24, 0.92)".into(),
            text_color: "#f2f2f2".into(),
            bar_color: "#8ab4f8".into(),
        }
    }
}

impl Config {
    /// The defaults if there is no file.
    pub fn load() -> Result<Self> {
        let path = glib::user_config_dir().join("writer/config.toml");
        match std::fs::read_to_string(&path) {
            Ok(text) => {
                toml::from_str(&text).map_err(|error| format!("{}: {error}", path.display()).into())
            }
            Err(error) if error.kind() == ErrorKind::NotFound => Ok(Self::default()),
            Err(error) => Err(format!("{}: {error}", path.display()).into()),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn missing_keys_keep_their_defaults() {
        let config: Config =
            toml::from_str("model = \"other\"\n[overlay]\nfont_size = 20\n").unwrap();
        let mut expected = Config::default();
        expected.model = "other".into();
        expected.overlay.font_size = 20;
        assert_eq!(config, expected);
    }

    #[test]
    fn unknown_keys_are_errors() {
        assert!(toml::from_str::<Config>("modle = \"other\"").is_err());
    }
}
