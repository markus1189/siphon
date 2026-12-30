# siphon

Polls Reddit in the background and serves the posts that pass a score rule as RSS.

Design: https://claude.ai/artifact/W14DuKTiJKACK9s6BaAmN9

## Run

    siphon settings.dhall

- [`examples/settings.dhall`](examples/settings.dhall) lists all settings. Only `databasePath` is required.
- Reddit's login comes from the environment: `REDDIT_CLIENT_ID`, `REDDIT_CLIENT_SECRET` and `REDDIT_USER`.
- It listens on 127.0.0.1 and logs to stderr, with systemd's severity prefixes.
- SIGTERM ends it with exit code 0, any failure with 1 after one line that says why.

There are two pages:

- `/?subreddit=emacs&threshold=60` is the feed of the posts in r/emacs with at least 60% of the average score of the
  month's top 100. The first request adds the feed and waits up to 10 seconds for its posts. If that is not enough, it
  is empty, and the posts are there the next time.
- `/health` answers 200, or 503 with the reasons as plain text.

To try it without a login, run `python3 test/mock-reddit.py 8081`, set `tokenUrl` and `listingUrl` to
`http://127.0.0.1:8081`, and the three variables to anything.

## Develop

- `nix develop`, then `cabal build` / `cabal test`
- `nix build` builds the executable and runs the tests
- `nix flake check` also lets elfeed read the golden feeds (`test/elfeed.el`) and fetch one from the executable
  (`test/daemon.sh`)
