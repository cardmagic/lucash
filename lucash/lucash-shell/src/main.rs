//! Entry point for the `lucash` shell.

mod gate;

fn main() {
    brush_core::set_source_transform(gate::transform);
    brush_core::set_product_name("lucash");
    brush_shell::lucash::enable();
    brush_shell::entry::run();
}
