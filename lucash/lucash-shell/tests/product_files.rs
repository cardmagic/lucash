//! Checks the paths that the product name gives.

#[cfg(test)]
mod product_files {
    #[test]
    fn the_config_file_of_lucash_is_in_a_lucash_folder() {
        brush_core::set_product_name("lucash");

        let path = brush_shell::config::default_config_path().unwrap();

        assert!(path.ends_with("lucash/config.toml"), "{}", path.display());
    }
}
