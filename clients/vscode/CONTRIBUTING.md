# Contributing to the VS Code extension

## Build from source

From the repository root:

```bash
bash clients/vscode/scripts/build-vsix.sh --install
```

This script regenerates the `oxabl.toml` schema, bundles the extension with esbuild, packages a `.vsix` with `vsce`, and installs it into VS Code.

## Documentation

`README.md` is the listing on the VS Code Marketplace and Open VSX. The manual of the extension is the VS Code section of https://docs.oxabl.org, in the `oxabl-project/oxabl-docs` repository (`src/content/toolchain/vscode/`). Change it there in the same change as the extension.
