# siphon

Polls Reddit in the background and serves the posts that pass a score rule as RSS.

Design: https://claude.ai/artifact/W14DuKTiJKACK9s6BaAmN9

## Run

    siphon settings.dhall

- [`examples/settings.dhall`](examples/settings.dhall) lists all settings. Only `databasePath` is required.
- Reddit's login comes from the environment: `REDDIT_CLIENT_ID`, `REDDIT_CLIENT_SECRET` and `REDDIT_USER`.
- It listens on 127.0.0.1 and logs to stderr, with systemd's severity prefixes.
- SIGTERM ends it with exit code 0, any failure with 1 after one line that says why.

There are three pages:

- `/?subreddit=emacs&threshold=60` is the feed of the posts in r/emacs with at least 60% of the average score of the
  month's top 100. The first request adds the feed and waits up to 10 seconds for its posts. If that is not enough, it
  is empty, and the posts are there the next time.
- `/preview?subreddit=emacs&threshold=60` helps to choose a threshold: it shows how many posts pass at several of
  them, and the highest one that each post in hot passes at. `threshold` is optional. It only reads what polling has
  stored and adds no feed, so the subreddit needs one already, with any threshold. The counts for the last 7 days are
  complete once it has had one for that long.
- `/health` answers 200, or 503 with the reasons as plain text.

To try it without a login, run `python3 test/mock-reddit.py 8081`, set `tokenUrl` and `listingUrl` to
`http://127.0.0.1:8081`, and the three variables to anything.

## NixOS

    imports = [ inputs.siphon.nixosModules.default ];

    services.siphon = {
      enable = true;
      environmentFile = "/run/agenix/siphon.env";
    };

- The file holds the three variables, and only root has to be able to read it. systemd treats quotes and backslashes in
  it differently from docker and podman.
- `port` is 9999 unless set. The database is `/var/lib/siphon/siphon.db`.
- `siphon-check.service` asks `/health` 10 minutes after boot and then hourly. While something is wrong it is `failed`,
  with the reasons in `journalctl -u siphon-check`.

[`scripts/compare-feeds.py`](scripts/compare-feeds.py) compares the feeds with those of a running Upvote RSS.

## Develop

- `nix develop`, then `cabal build` / `cabal test`
- `nix build` builds the executable and runs the tests
- `nix flake check` also lets elfeed read the golden feeds (`test/elfeed.el`) and fetch one from the executable
  (`test/daemon.sh`), tests the comparison script, and runs the NixOS module in a VM (`nix/vm-test.nix`), which needs
  KVM and takes about 90 seconds
