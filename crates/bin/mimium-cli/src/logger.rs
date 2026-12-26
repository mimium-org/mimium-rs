//! Logger setup for the command line frontend.

use std::io::{self, Write};

use env_logger::{Builder, fmt::Formatter};
use mimium_lang::log::{LevelFilter, Record};

/// Aligns the following lines of a message with its first line, which comes after `[X] `.
const CONTINUATION_INDENT: &str = "\n    ";

/// Writes a record as `[X] message`, where `X` is the colored initial of the log level.
fn write_record(buf: &mut Formatter, record: &Record<'_>) -> io::Result<()> {
    let level = record.level();
    let initial = &level.as_str()[..1];
    let style = buf.default_level_style(level);
    let message = record
        .args()
        .to_string()
        .lines()
        .collect::<Vec<_>>()
        .join(CONTINUATION_INDENT);
    writeln!(buf, "[{style}{initial}{style:#}] {message}")
}

/// Installs the global logger, which writes to stderr.
///
/// The filter can be changed with the `RUST_LOG` environment variable, except that debug builds
/// always show every level for the modules that `RUST_LOG` does not name.
pub(crate) fn init() {
    let mut builder = Builder::new();
    builder.format(write_record).filter_level(LevelFilter::Info);
    builder.parse_default_env();
    if cfg!(debug_assertions) {
        builder.filter_level(LevelFilter::Trace);
    }
    builder.init();
}

#[cfg(test)]
mod tests {
    use std::sync::mpsc::{Sender, channel};

    use env_logger::{Target, WriteStyle};
    use mimium_lang::log::{Level, Log};

    use super::*;

    struct ChannelWriter(Sender<Vec<u8>>);

    impl Write for ChannelWriter {
        fn write(&mut self, bytes: &[u8]) -> io::Result<usize> {
            self.0.send(bytes.to_vec()).map_err(io::Error::other)?;
            Ok(bytes.len())
        }

        fn flush(&mut self) -> io::Result<()> {
            Ok(())
        }
    }

    #[test]
    fn multiline_message_is_aligned() {
        let (sender, receiver) = channel();
        let logger = Builder::new()
            .format(write_record)
            .filter_level(LevelFilter::Trace)
            .write_style(WriteStyle::Never)
            .target(Target::Pipe(Box::new(ChannelWriter(sender))))
            .build();
        logger.log(
            &Record::builder()
                .level(Level::Warn)
                .args(format_args!("first\nsecond"))
                .build(),
        );
        drop(logger);
        let output = receiver.iter().flatten().collect::<Vec<_>>();
        assert_eq!(output, b"[W] first\n    second\n");
    }
}
