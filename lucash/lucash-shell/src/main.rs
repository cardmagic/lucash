//! Entry point for the `lucash` shell.

fn main() {
    brush_core::set_source_transform(lucash_syntax::translate);
    brush_shell::lucash::enable();
    brush_shell::entry::run();
}
