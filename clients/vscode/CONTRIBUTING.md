# Contributing to the VS Code extension

## Build from source

From the repository root:

```bash
bash clients/vscode/scripts/build-vsix.sh --install
```

This script regenerates the `oxabl.toml` schema, bundles the extension with esbuild, packages a `.vsix` with `vsce`, and installs it into VS Code.

## Documentation

`README.md` is the listing on the VS Code Marketplace and Open VSX. The manual of the extension is the VS Code section of https://docs.oxabl.org, in the `oxabl-project/oxabl-docs` repository (`src/content/toolchain/vscode/`). Change it there in the same change as the extension.

## Releases

A platform VSIX (`linux-x64`, `alpine-x64`, `win32-x64`) carries the `oxabl` binary of the crate release that `crates/oxabl/Cargo.toml` names at the extension's release tag. A release of the crate alone does not release the extension, so the VSIXs keep the binary of the last extension release. To ship a new binary in the extension, merge a commit that changes `clients/vscode` before the release pull request, so that the extension is in the same release as the crate.
