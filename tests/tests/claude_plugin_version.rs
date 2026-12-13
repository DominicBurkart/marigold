use std::fs;
use std::path::Path;

fn read(relative: &str) -> String {
    let path = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("..")
        .join(relative);
    fs::read_to_string(&path).unwrap_or_else(|e| panic!("{}: {e}", path.display()))
}

fn package_version(manifest: &str) -> &str {
    manifest
        .lines()
        .skip_while(|line| line.trim() != "[package]")
        .skip(1)
        .take_while(|line| !line.starts_with('['))
        .find_map(|line| line.strip_prefix("version = \"")?.strip_suffix('"'))
        .expect("a version in [package]")
}

#[test]
fn claude_plugin_version_matches_the_language_server_crate() {
    let plugin: serde_json::Value =
        serde_json::from_str(&read("integrations/claude/.claude-plugin/plugin.json"))
            .expect("plugin.json is JSON");
    assert_eq!(
        plugin["version"].as_str(),
        Some(package_version(&read("marigold-lsp/Cargo.toml"))),
        "set \"version\" in integrations/claude/.claude-plugin/plugin.json to the marigold-lsp version"
    );
}
