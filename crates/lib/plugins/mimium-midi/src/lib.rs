//! ## mimium MIDI Plugin
//!
//! MIDI plugin currently implements a functionality for binding midi note signal to a tuple of float value.
//! Processing for raw MIDI events like midi plugin in VST cannot be realized for now.

use atomic_float::AtomicF64;
use midir::{MidiInput, MidiInputConnection, MidiInputPort};
use mimium_lang::{
    ast::{Expr, Literal},
    function,
    interner::{ToSymbol, TypeNodeId},
    interpreter::Value,
    log, numeric,
    plugin::{SysPluginSignature, SystemPlugin, SystemPluginFnType, SystemPluginMacroType},
    runtime::vm,
    string_t,
    types::{PType, RecordTypeField, Type},
    unit,
};
use mimium_plugin_macros::{mimium_export_plugin, mimium_plugin_fn};
use std::{
    cell::OnceCell,
    sync::{Arc, atomic::Ordering},
};
use wmidi::MidiMessage;

const NUM_CHANNELS: usize = 16;

/// The last note of a MIDI channel.
struct NoteCell {
    /// NaN until the first note arrives.
    pitch: AtomicF64,
    velocity: AtomicF64,
}

impl Default for NoteCell {
    fn default() -> Self {
        Self {
            pitch: AtomicF64::new(f64::NAN),
            velocity: AtomicF64::new(0.0),
        }
    }
}

impl NoteCell {
    fn set(&self, pitch: f64, velocity: f64) {
        self.velocity.store(velocity, Ordering::Relaxed);
        self.pitch.store(pitch, Ordering::Release);
    }

    fn get(&self) -> Option<(f64, f64)> {
        let pitch = self.pitch.load(Ordering::Acquire);
        (!pitch.is_nan()).then(|| (pitch, self.velocity.load(Ordering::Relaxed)))
    }
}

type NoteCells = Arc<[NoteCell; NUM_CHANNELS]>;

/// Main module for Midi Plugin.
pub struct MidiPlugin {
    input: Option<MidiInput>,
    port: OnceCell<MidiInputPort>,
    port_name: Option<String>,
    connection: Option<MidiInputConnection<NoteCells>>,
    notes: NoteCells,
}

impl MidiPlugin {
    pub const GET_MIDI_NOTE: &'static str = "__get_midi_note";

    pub fn try_new() -> Option<Self> {
        let input_res = MidiInput::new("mimium midi plugin");
        match input_res {
            Ok(input) => Some(Self {
                input: Some(input),
                port: OnceCell::new(),
                port_name: None,
                connection: None,
                notes: Default::default(),
            }),
            Err(_e) => None,
        }
    }
    /// This function is exposed to mimium as "set_midi_port(port:string)".
    /// Until this function is called, MIDI plugin tries to the default device.
    #[mimium_plugin_fn]
    pub fn set_midi_port(&mut self, port: String) {
        self.port_name = Some(port);
    }
    /// Macro function for midi_note_mono! that returns runtime code
    /// Arguments: channel:float[0-15], default_note:float[0-127], default_velocity:float[0-127]
    /// Returns: Code that evaluates to a record {pitch:float, velocity:float}
    pub fn midi_note_mono_macro(&mut self, v: &[(Value, TypeNodeId)]) -> Value {
        let zero = Value::Code(
            Expr::Literal(Literal::Float(0.0.to_string().to_symbol())).into_id_without_span(),
        );
        if v.len() != 3 {
            log::error!(
                "midi_note_mono! expects 3 arguments (channel, default_note, default_velocity)"
            );
            return zero;
        }

        let (ch, default_note, default_vel) = match (v[0].0.clone(), v[1].0.clone(), v[2].0.clone())
        {
            (Value::Number(ch), Value::Number(note), Value::Number(vel)) => (ch, note, vel),
            _ => {
                log::error!("midi_note_mono! arguments must be numbers");
                return zero;
            }
        };
        if !(0.0..NUM_CHANNELS as f64).contains(&ch) {
            log::error!("midi_note_mono! the channel must be from 0 to 15, but it is {ch}");
        }

        // Generate code that calls __get_midi_note(channel, default_note, default_velocity).
        // It does not refer to the state of this instance, because a program compiled in
        // another process can replace the running one on a hot reload.
        let args = [ch.trunc(), default_note, default_vel]
            .map(|n| {
                Expr::Literal(Literal::Float(n.to_string().to_symbol())).into_id_without_span()
            })
            .to_vec();
        Value::Code(
            Expr::Apply(
                Expr::Var(Self::GET_MIDI_NOTE.to_symbol()).into_id_without_span(),
                args,
            )
            .into_id_without_span(),
        )
    }

    /// Runtime function to get the last note of a MIDI channel.
    /// Returns: (pitch, velocity) tuple, which has the defaults until the first note arrives
    #[mimium_plugin_fn]
    pub fn get_midi_note(
        &mut self,
        channel: f64,
        default_note: f64,
        default_velocity: f64,
    ) -> (f64, f64) {
        self.notes
            .get(channel as usize)
            .and_then(NoteCell::get)
            .unwrap_or((default_note, default_velocity))
    }

    /// Connect to the MIDI device chosen by `set_midi_port`, or to the first one.
    fn connect(&mut self) {
        if self.connection.is_some() {
            return;
        }
        let Some(input) = self.input.as_ref() else {
            return;
        };
        let ports = input.ports();

        let port_opt = match (&self.port_name, ports.is_empty()) {
            (Some(pname), false) => ports.iter().find(|port| {
                let name = input.port_name(port).unwrap_or_default();
                &name == pname
            }),
            (None, false) => {
                log::info!("trying to connect default MIDI input device...");
                ports.first()
            }
            (_, true) => None,
        };
        if let Some(p) = port_opt {
            let name = input.port_name(p).unwrap_or_default();
            log::info!("Midi Input: Connected to {name}");
            let res = self.input.take().unwrap().connect(
                p,
                &name,
                |_stamp, message, notes: &mut NoteCells| {
                    let (channel, note, velocity) = match MidiMessage::from_bytes(message) {
                        Ok(MidiMessage::NoteOff(channel, note, _)) => (channel, note, 0),
                        Ok(MidiMessage::NoteOn(channel, note, vel)) => (channel, note, vel.into()),
                        _ => return,
                    };
                    notes[channel.index() as usize].set(u8::from(note) as f64, velocity as f64);
                },
                self.notes.clone(),
            );
            match res {
                Ok(c) => self.connection = Some(c),
                Err(e) => {
                    log::error!("{e}")
                }
            }
            let _ = self.port.set(p.clone());
        } else {
            log::warn!("No MIDI devices found.")
        }
    }
}

impl Drop for MidiPlugin {
    fn drop(&mut self) {
        if let Some(c) = self.connection.take() {
            c.close();
        }
    }
}

impl SystemPlugin for MidiPlugin {
    fn as_any_mut(&mut self) -> &mut dyn std::any::Any {
        self
    }

    fn after_main(&mut self, _machine: &mut vm::Machine) -> vm::ReturnCode {
        self.connect();
        0
    }

    #[cfg(not(target_arch = "wasm32"))]
    fn after_main_wasm(
        &mut self,
        _engine: &mut mimium_lang::runtime::wasm::engine::WasmEngine,
    ) -> vm::ReturnCode {
        self.connect();
        0
    }

    fn gen_interfaces(&self) -> Vec<SysPluginSignature> {
        // set_midi_port function
        let ty = function!(vec![string_t!()], unit!());
        let fun: SystemPluginFnType<Self> = Self::set_midi_port;
        let setport = SysPluginSignature::new("set_midi_port", fun, ty);

        // New midi_note_mono! macro (returns code that evaluates to record)
        let midi_note_macro_f: SystemPluginMacroType<Self> = Self::midi_note_mono_macro;
        let record_ty = Type::Record(vec![
            RecordTypeField::new("pitch".to_symbol(), numeric!(), false),
            RecordTypeField::new("velocity".to_symbol(), numeric!(), false),
        ])
        .into_id();
        let midi_note_macro = SysPluginSignature::new_macro(
            "midi_note_mono",
            midi_note_macro_f,
            function!(
                vec![numeric!(), numeric!(), numeric!()],
                Type::Code(record_ty).into_id()
            ),
        );

        // Runtime function __get_midi_note (returns record)
        let get_midi_note_f: SystemPluginFnType<Self> = Self::get_midi_note;
        let get_midi_note = SysPluginSignature::new(
            Self::GET_MIDI_NOTE,
            get_midi_note_f,
            function!(vec![numeric!(), numeric!(), numeric!()], record_ty),
        );

        vec![setport, midi_note_macro, get_midi_note]
    }
}

// -------------------------------------------------------------------------
// Signature helpers for FFI type info export
// -------------------------------------------------------------------------

impl MidiPlugin {
    /// Returns the signature for the `midi_note_mono!` macro.
    ///
    /// Used when exporting type information to the dynamic plugin loader.
    pub fn midi_note_mono_signature() -> SysPluginSignature {
        let midi_note_macro_f: SystemPluginMacroType<Self> = Self::midi_note_mono_macro;
        let record_ty = Type::Record(vec![
            RecordTypeField::new("pitch".to_symbol(), numeric!(), false),
            RecordTypeField::new("velocity".to_symbol(), numeric!(), false),
        ])
        .into_id();
        SysPluginSignature::new_macro(
            "midi_note_mono",
            midi_note_macro_f,
            function!(
                vec![numeric!(), numeric!(), numeric!()],
                Type::Code(record_ty).into_id()
            ),
        )
    }
}

// -------------------------------------------------------------------------
// Dynamic Plugin ABI (generated by mimium_export_plugin!)
// -------------------------------------------------------------------------

mimium_export_plugin! {
    plugin_type: MidiPlugin,
    plugin_name: "mimium-midi",
    plugin_author: "mimium-org",
    constructor: "try_new",
    after_main: connect,
    capabilities: {
        has_audio_worker: false,
        has_macros: true,
        has_runtime_functions: true,
    },
    runtime_functions: [
        ("set_midi_port", set_midi_port),
        ("__get_midi_note", get_midi_note),
    ],
    macro_functions: [
        ("midi_note_mono", midi_note_mono_macro),
    ],
    type_infos: [
        { name: "midi_note_mono", sig: MidiPlugin::midi_note_mono_signature(), stage: 0 },
        { name: "set_midi_port", ty_expr: function!(vec![string_t!()], unit!()), stage: 1 },
        {
            name: "__get_midi_note",
            ty_expr: function!(
                vec![numeric!(), numeric!(), numeric!()],
                Type::Record(vec![
                    RecordTypeField::new("pitch".to_symbol(), numeric!(), false),
                    RecordTypeField::new("velocity".to_symbol(), numeric!(), false),
                ]).into_id()
            ),
            stage: 1
        },
    ],
}

#[cfg(all(test, unix))]
mod tests {
    use super::*;
    use midir::{MidiOutput, os::unix::VirtualOutput};
    use std::time::Duration;

    /// Sends a note to the plugin through a virtual MIDI port.
    ///
    /// macOS always has a MIDI system, but on Linux the ALSA sequencer can be missing, for
    /// example in containers.
    #[test]
    #[cfg_attr(not(target_os = "macos"), ignore = "needs the ALSA sequencer")]
    fn receives_notes_after_connecting() {
        // The test suite runs in one process per backend at the same time.
        let port = format!("mimium midi test {}", std::process::id());

        let mut output = MidiOutput::new(&port)
            .expect("no MIDI system")
            .create_virtual(&port)
            .expect("failed to create a virtual port");

        let mut plugin = MidiPlugin::try_new().expect("no MIDI system");
        // The name of the port has prefixes and suffixes on some systems.
        let input = plugin.input.as_ref().unwrap();
        plugin.port_name = input
            .ports()
            .iter()
            .filter_map(|port| input.port_name(port).ok())
            .find(|name| name.contains(&port));
        assert!(plugin.port_name.is_some(), "virtual port not found");

        plugin.connect();
        assert_eq!(plugin.__get_midi_note_impl(0.0, 69.0, 0.0), (69.0, 0.0));

        output.send(&[0x90, 60, 100]).expect("failed to send");
        let received = (0..100).any(|_| {
            std::thread::sleep(Duration::from_millis(10));
            plugin.__get_midi_note_impl(0.0, 69.0, 0.0) == (60.0, 100.0)
        });
        assert!(received, "the note did not arrive");
    }
}
