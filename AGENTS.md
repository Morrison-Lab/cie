<!-- ai-config:begin (managed by Morrison-Lab/ai-config scripts/wire-repo-config.py) -->
## Cross-project agent rules (ai-config)

This repository follows the maintainer's cross-project agent rules in
[Morrison-Lab/ai-config](https://github.com/Morrison-Lab/ai-config).
If your harness has not already loaded them (Claude Code loads them through
the ai-config plugin), read
[AGENTS.md](https://github.com/Morrison-Lab/ai-config/blob/main/AGENTS.md)
before starting work, and follow it alongside this file.
This file's own instructions add to those rules, and win only where they are
more specific.
<!-- ai-config:end -->

## Shared files

`dependency-graph.js`, `tools/build_dependency_graph.py`, its test, `offwhite.scss`, and `theme-picker.html`
are copies of files that Morrison-Lab/gha and Morrison-Lab/qwt own.
Edit them there, not here:
`.github/workflows/sync-site-scaffolding.yml` brings each change in by pull request.
