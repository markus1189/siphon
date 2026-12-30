# siphon

Polls Reddit in the background and serves the posts that pass a score rule as RSS.

Design: https://claude.ai/artifact/W14DuKTiJKACK9s6BaAmN9

- `nix develop`, then `cabal build` / `cabal test`
- `nix build` builds the executable and runs the tests
- `nix flake check` also lets elfeed read the golden feeds (`test/elfeed.el`)
