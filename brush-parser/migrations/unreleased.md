# API migration: 0.5.0 to unreleased

This transition covers required public API migrations for `brush-parser`.
For other transitions and version-selection guidance, see the
[crate migration index](https://github.com/reubeno/brush/blob/main/brush-parser/MIGRATIONS.md).

The baseline is [published 0.5.0](https://docs.rs/brush-parser/0.5.0/brush_parser/).

### Arithmetic array elements keep their subscript text

`brush_parser::ast::ArithmeticTarget::ArrayElement` has a third field: the
subscript as written, blanks and all, such as `" x "` for `m[ x ]`. An
associative array uses it as the key. Add the field to each constructor, and
a binding or `_` for it to each pattern. With the `serde` feature, the variant
serializes as a sequence of three values.

Before:

```rust,ignore
ArithmeticTarget::ArrayElement(name, index) => element(name, index),
```

After:

```rust,ignore
ArithmeticTarget::ArrayElement(name, index, _text) => element(name, index),
```

To verify, build the code that matches or constructs the variant, and parse
`m[ x ]` to see that the third field is `" x "`.
