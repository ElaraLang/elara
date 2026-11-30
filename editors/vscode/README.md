# Elara for VS Code

Provides syntax highlighting and diagnostics from `elara lsp`.

## Building

Requires **npm** and Node 24 or newer

```sh
npm install
npm run check     # typecheck
npm run package   # build elara-lsp-<version>.vsix
code --install-extension elara-lsp-*.vsix
```
