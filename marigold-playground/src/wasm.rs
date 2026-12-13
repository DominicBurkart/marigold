use wasm_bindgen::prelude::wasm_bindgen;

#[wasm_bindgen]
pub fn inspect(source: &str) -> String {
    crate::inspect_json(source)
}

#[wasm_bindgen]
pub fn build_info() -> String {
    crate::build_info_json()
}
