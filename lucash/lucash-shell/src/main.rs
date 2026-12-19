//! Entry point for the `lucash` shell.

fn main() {
    brush_core::set_source_transform(lucash_syntax::translate_in_session);
    brush_core::set_product_name("lucash");
    brush_shell::lucash::enable();
    brush_shell::entry::run();
}
