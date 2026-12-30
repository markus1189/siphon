# siphon

- Design doc, the source of truth for decisions, architecture and build order:
  https://claude.ai/artifact/W14DuKTiJKACK9s6BaAmN9
  It is a Claude Doc: read it with the Claude Docs `read` tool (`ref` = object
  `project`, id = the link), never with web fetch. Without that tool, ask Markus
  for an export instead of guessing.
- Read it before design or feature work. If the code has to deviate, update the
  doc in the same session.
- New files must be `git add`ed before `nix build` sees them.
