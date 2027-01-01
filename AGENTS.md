# siphon

- Design doc, the source of truth for decisions, architecture and build order:
  https://claude.ai/artifact/W14DuKTiJKACK9s6BaAmN9
  It is a Claude Doc: get it as markdown with the Claude Docs `export` tool
  (`container` = kind `project`, id = the link's last part; `file` = the tab ID
  that `read` lists; the text is base64 in `bytes_b64`), never with web fetch.
  The two diagrams come out as bare labels. Without that tool, ask the user for
  an export instead of guessing.
- Read it before design or feature work. If the code has to deviate, update the
  doc in the same session.
- New files must be `git add`ed before `nix build` sees them.
