//! The canister embeds the frontend assets in `dist` with `include_dir!`, which
//! Cargo does not track. This tells Cargo to rebuild the crate whenever anything
//! in `dist` changes, so a build never embeds assets older than the ones on disk.
fn main() {
    println!("cargo:rerun-if-changed=../../dist");
}
