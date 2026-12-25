//! Turns blocks of audio into bar heights, in the style of cava.

use std::f32::consts::TAU;
use std::sync::Arc;

use rustfft::num_complex::Complex;
use rustfft::{Fft, FftPlanner};

use crate::{BLOCK_SAMPLES, SAMPLE_RATE};

pub const BARS: usize = 32;

const LOWEST_HZ: f32 = 80.0;
const HIGHEST_HZ: f32 = 8000.0;
/// The bars cover this range below the ceiling.
const RANGE_DB: f32 = 35.0;
/// The ceiling follows the loudest sound, so quiet microphones fill the bars too...
const CEILING_FALL_DB: f32 = 0.15; // per block, about 3.5 dB per second
/// ...but not below this, so silence stays flat.
const LOWEST_CEILING_DB: f32 = -40.0;

pub struct Spectrum {
    fft: Arc<dyn Fft<f32>>,
    ceiling: f32,
}

impl Spectrum {
    pub fn new() -> Self {
        Self {
            fft: FftPlanner::new().plan_fft_forward(BLOCK_SAMPLES),
            ceiling: LOWEST_CEILING_DB,
        }
    }

    /// Heights from 0 to 1 for a block of `BLOCK_SAMPLES`.
    pub fn levels(&mut self, samples: &[f32]) -> [f32; BARS] {
        let size = BLOCK_SAMPLES as f32;
        let mut bins: Vec<Complex<f32>> = samples
            .iter()
            .enumerate()
            .map(|(i, sample)| {
                let hann = 0.5 - 0.5 * (TAU * i as f32 / size).cos();
                Complex::new(sample * hann, 0.0)
            })
            .collect();
        self.fft.process(&mut bins);

        let bin_at = |bar: usize| {
            let hz = LOWEST_HZ * (HIGHEST_HZ / LOWEST_HZ).powf(bar as f32 / BARS as f32);
            (hz * size / SAMPLE_RATE as f32) as usize
        };
        let decibels: [f32; BARS] = std::array::from_fn(|bar| {
            let first = bin_at(bar);
            let last = bin_at(bar + 1).max(first + 1);
            let peak = bins[first..last]
                .iter()
                .map(|bin| bin.norm())
                .fold(0.0, f32::max);
            // A full-scale sine is 0 dB. High bars get 3 dB per octave more, as speech falls off.
            let tilt = 10.0 * (first as f32 / bin_at(0) as f32).log10();
            20.0 * (peak * 4.0 / size).max(1e-9).log10() + tilt
        });

        let loudest = decibels.iter().copied().fold(f32::MIN, f32::max);
        self.ceiling = (self.ceiling - CEILING_FALL_DB)
            .max(loudest)
            .max(LOWEST_CEILING_DB);
        decibels.map(|db| (1.0 + (db - self.ceiling) / RANGE_DB).clamp(0.0, 1.0))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn sine(hz: f32, volume: f32) -> Vec<f32> {
        (0..BLOCK_SAMPLES)
            .map(|i| volume * (TAU * hz * i as f32 / SAMPLE_RATE as f32).sin())
            .collect()
    }

    fn highest(levels: [f32; BARS]) -> usize {
        (0..BARS)
            .max_by(|&a, &b| levels[a].total_cmp(&levels[b]))
            .unwrap()
    }

    #[test]
    fn silence_is_flat() {
        assert_eq!(Spectrum::new().levels(&[0.0; BLOCK_SAMPLES]), [0.0; BARS]);
    }

    #[test]
    fn higher_tones_move_right() {
        let low = Spectrum::new().levels(&sine(200.0, 0.1));
        let high = Spectrum::new().levels(&sine(3000.0, 0.1));
        assert!(highest(low) < BARS / 2 && highest(high) > BARS / 2);
        assert_eq!(low[highest(low)], 1.0);
    }
}
