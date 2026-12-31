//! Sliders and probes of a program that was compiled in another process.

use std::sync::{Arc, Mutex};

use mimium_lang::{compiler::wasmgen::read_custom_section, log};
use ringbuf::{HeapRb, traits::Split};
use serde::{Deserialize, Serialize};

use crate::{GuiAudioHandle, GuiToolPlugin, plot_window::PlotApp};

const SECTION: &str = "mimium.plugin.guitools";

#[derive(Serialize, Deserialize)]
struct Slider {
    name: String,
    init: f64,
    min: f64,
    max: f64,
}

/// Everything that the indices in the code of a program refer to.
#[derive(Default, Serialize, Deserialize)]
pub(crate) struct GuiProgram {
    sliders: Vec<Slider>,
    probes: Vec<String>,
    probe_groups: Vec<(usize, Vec<usize>)>,
}

impl GuiProgram {
    /// Describe the program that `plugin` was used to compile.
    pub(crate) fn new(plugin: &GuiToolPlugin) -> Self {
        let sliders = plugin.slider_instances.iter().map(|slider| {
            let (min, max) = slider.range();
            Slider {
                name: slider.name().to_string(),
                init: slider.get(),
                min,
                max,
            }
        });
        let mut probes = plugin.probe_namemap.iter().collect::<Vec<_>>();
        probes.sort_by_key(|(_, idx)| **idx);
        let groups = plugin.probe_groups.iter();
        Self {
            sliders: sliders.collect(),
            probes: probes.into_iter().map(|(name, _)| name.clone()).collect(),
            probe_groups: groups.map(|(base, group)| (*base, group.clone())).collect(),
        }
    }

    pub(crate) fn to_section(&self) -> Option<(&'static str, Vec<u8>)> {
        if self.sliders.is_empty() && self.probes.is_empty() {
            return None;
        }
        bincode::serialize(self)
            .inspect_err(|e| log::error!("failed to store sliders and probes: {e}"))
            .ok()
            .map(|data| (SECTION, data))
    }

    pub(crate) fn read_from(wasm: &[u8]) -> Self {
        read_custom_section(wasm, SECTION)
            .map(bincode::deserialize)
            .transpose()
            .inspect_err(|e| log::error!("failed to read sliders and probes: {e}"))
            .ok()
            .flatten()
            .unwrap_or_default()
    }

    /// Connect the program to the window. Sliders that exist already keep their value.
    pub(crate) fn connect(self, window: &Mutex<PlotApp>) -> GuiAudioHandle {
        let mut window = window.lock().unwrap_or_else(|e| e.into_inner());
        let sliders = self
            .sliders
            .iter()
            .map(|s| window.get_or_add_slider(&s.name, s.init, s.min, s.max))
            .collect::<Vec<Arc<_>>>();
        let probes = self.probes.iter().map(|name| {
            let (prod, cons) = HeapRb::<f64>::new(4096).split();
            window.add_next_plot(name, cons);
            prod
        });
        GuiAudioHandle {
            probes: probes.collect(),
            sliders: sliders.into(),
            probe_groups: self.probe_groups.into_iter().collect(),
        }
    }
}

#[cfg(test)]
mod tests {
    use mimium_lang::{compiler::wasmgen::append_custom_section, plugin::SystemPlugin};

    use super::*;

    fn module_of(compile: impl FnOnce(&mut GuiToolPlugin)) -> Vec<u8> {
        let mut plugin = GuiToolPlugin::headless();
        compile(&mut plugin);
        let (name, data) = plugin.wasm_program_data().unwrap();
        let mut wasm = b"\0asm\x01\0\0\0".to_vec();
        append_custom_section(&mut wasm, name, &data);
        wasm
    }

    #[test]
    fn next_program_continues_sliders_and_plots() {
        let mut plugin = GuiToolPlugin::headless();
        plugin.build_slider_code_from_name("a", 1.0, 0.0, 10.0);
        let probe = plugin.ensure_probe_id("p").unwrap();
        let mut current = plugin.freeze();
        current.sliders[0].set(5.0);
        current.probe_intercept(0.1, probe as f64);

        let wasm = module_of(|next| {
            next.build_slider_code_from_name("b", 2.0, 0.0, 10.0);
            next.build_slider_code_from_name("a", 1.0, 0.0, 10.0);
            next.ensure_probe_id("q").unwrap();
            next.ensure_probe_id("p").unwrap();
        });
        let mut next = GuiProgram::read_from(&wasm).connect(&plugin.window);
        // The current program plays on until the next one is swapped in.
        current.probe_intercept(0.2, probe as f64);
        assert_eq!([next.get_slider(0.0), next.get_slider(1.0)], [2.0, 5.0]);
        next.probe_intercept(0.3, 0.0);
        next.probe_intercept(0.4, 1.0);
        let received = plugin.window.lock().unwrap().take_received();
        assert_eq!(received, [vec![0.1, 0.2, 0.4], vec![0.3]]);
    }

    #[test]
    fn unused_plot_buffers_are_dropped() {
        let mut plugin = GuiToolPlugin::headless();
        plugin.ensure_probe_id("p").unwrap();
        let wasm = module_of(|next| {
            next.ensure_probe_id("p").unwrap();
        });
        let mut current = plugin.freeze();
        (0..10).for_each(|_| current = GuiProgram::read_from(&wasm).connect(&plugin.window));
        drop(current);
        // That of the last program, and of the one that was playing when it was connected.
        assert_eq!(plugin.window.lock().unwrap().next_buf_counts(), [2]);
    }
}
