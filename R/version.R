# MicroHub version =============================================================
# Single source of truth for the app version. tools/check-version.sh (run in
# CI) checks that package.json, src-tauri/tauri.conf.json and
# src-tauri/Cargo.toml match, and release tags must be "v" + this value.
MICROHUB_VERSION <- "2.1.0"
