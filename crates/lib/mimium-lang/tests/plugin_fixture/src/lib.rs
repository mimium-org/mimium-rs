//! Dynamic plugin for the tests of the plugin loader.

use mimium_lang::{
    function,
    interner::{ToSymbol, TypeNodeId},
    numeric, string_t,
    types::{RecordTypeField, Type},
    unit,
};
use mimium_plugin_macros::{mimium_export_plugin, mimium_plugin_fn};

#[derive(Default)]
pub struct FixturePlugin {
    label: String,
    /// Label at the time of the hook after `main`.
    label_after_main: Option<String>,
}

impl FixturePlugin {
    /// Fails if the environment variable is set, like a plugin for a missing device.
    pub fn try_new() -> Option<Self> {
        std::env::var_os("MIMIUM_FIXTURE_FAILS")
            .is_none()
            .then(Self::default)
    }

    #[mimium_plugin_fn]
    pub fn set_label(&mut self, label: String) {
        self.label = label;
    }

    /// Whether the hook was called after `main` had set the label to `expected`.
    #[mimium_plugin_fn]
    pub fn had_label_after_main(&mut self, expected: String) -> f64 {
        f64::from(self.label_after_main.as_ref() == Some(&expected))
    }

    /// Records are laid out in the order of their field names, so `difference` comes first.
    #[mimium_plugin_fn]
    pub fn sum_and_difference(&mut self, a: f64, b: f64) -> (f64, f64) {
        (a - b, a + b)
    }

    fn after_main(&mut self) {
        self.label_after_main = Some(self.label.clone());
    }

    fn sum_and_difference_type() -> TypeNodeId {
        Type::Record(vec![
            RecordTypeField::new("difference".to_symbol(), numeric!(), false),
            RecordTypeField::new("sum".to_symbol(), numeric!(), false),
        ])
        .into_id()
    }
}

mimium_export_plugin! {
    plugin_type: FixturePlugin,
    plugin_name: "plugin-fixture",
    plugin_author: "mimium-org",
    constructor: "try_new",
    after_main: after_main,
    capabilities: {
        has_audio_worker: false,
        has_macros: false,
        has_runtime_functions: true,
    },
    runtime_functions: [
        ("fixture_set_label", set_label),
        ("fixture_had_label_after_main", had_label_after_main),
        ("fixture_sum_and_difference", sum_and_difference),
    ],
    macro_functions: [],
    type_infos: [
        { name: "fixture_set_label", ty_expr: function!(vec![string_t!()], unit!()), stage: 1 },
        {
            name: "fixture_had_label_after_main",
            ty_expr: function!(vec![string_t!()], numeric!()),
            stage: 1
        },
        {
            name: "fixture_sum_and_difference",
            ty_expr: function!(
                vec![numeric!(), numeric!()],
                FixturePlugin::sum_and_difference_type()
            ),
            stage: 1
        },
    ],
}
