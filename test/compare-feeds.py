"""Tests scripts/compare-feeds.py against local fake servers. Run by `nix flake check`.

Usage: SIPHON=path/to/siphon python3 test/compare-feeds.py

The databases have the schema of the real siphon, and one test compares a running one with a fake Upvote RSS.
"""

import argparse
import contextlib
import datetime
import html
import importlib.util
import io
import json
import os
import pathlib
import socket
import sqlite3
import subprocess
import sys
import tempfile
import threading
import time
import unittest
import urllib.request
from email.utils import format_datetime
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from unittest import mock

TESTS = pathlib.Path(__file__).resolve().parent
SCRIPT = TESTS.parent / "scripts" / "compare-feeds.py"
SIPHON = os.environ["SIPHON"]

spec = importlib.util.spec_from_file_location("compare_feeds", SCRIPT)
compare_feeds = importlib.util.module_from_spec(spec)
spec.loader.exec_module(compare_feeds)

HOUR, DAY = 60 * 60, 24 * 60 * 60
START = 1_800_000_000


def post(name, **changes):
    address = f"https://www.reddit.com/r/emacs/comments/{name}/title/"
    return {
        "title": f"Post {name}",
        "link": f"https://example.com/{name}",
        "comments": address,
        "guid": address,
    } | changes


def feed(posts, built=None):
    items = "".join(
        "<item>" + "".join(f"<{name}>{html.escape(value)}</{name}>" for name, value in item.items()) + "</item>"
        for item in posts
    )
    built = built and datetime.datetime.fromtimestamp(built, datetime.UTC)
    date = f"<lastBuildDate>{format_datetime(built)}</lastBuildDate>" if built else ""
    return f'<?xml version="1.0"?><rss version="2.0"><channel><title>/r/emacs</title>{date}{items}</channel></rss>'


@contextlib.contextmanager
def server(answer):
    """Answers each path with what answer returns: status and body."""

    class Handler(BaseHTTPRequestHandler):
        def do_GET(self):
            status, body = answer(self.path)
            self.send_response(status)
            self.end_headers()
            self.wfile.write(body.encode())

        def log_message(self, *_):
            pass

    with ThreadingHTTPServer(("127.0.0.1", 0), Handler) as fake:
        threading.Thread(target=fake.serve_forever, args=(0.01,), daemon=True).start()
        try:
            yield f"http://127.0.0.1:{fake.server_port}"
        finally:
            fake.shutdown()


def free_port():
    with socket.socket() as probe:
        probe.bind(("127.0.0.1", 0))
        return probe.getsockname()[1]


@contextlib.contextmanager
def running_siphon(directory, reddit):
    port = free_port()
    (directory / "settings.dhall").write_text(
        f'{{ port = {port}, databasePath = "{directory}/siphon.db", tokenUrl = "{reddit}", listingUrl = "{reddit}" }}'
    )
    login = {f"REDDIT_{name}": "made-up" for name in ("CLIENT_ID", "CLIENT_SECRET", "USER")}
    process = subprocess.Popen(
        [SIPHON, directory / "settings.dhall"], env=os.environ | login, stderr=subprocess.PIPE, text=True
    )
    with process:
        try:
            assert "listening" in process.stderr.readline()
            # Siphon would wait once the pipe is full.
            threading.Thread(target=process.stderr.read, daemon=True).start()
            yield f"http://127.0.0.1:{port}"
        finally:
            process.terminate()


def stored(moment):
    """As Siphon.Store.Format writes it."""
    return datetime.datetime.fromtimestamp(moment, datetime.UTC).strftime("%Y-%m-%dT%H:%M:%S.000000000000Z")


class Week(unittest.TestCase):
    """Both feeds and Siphon's database are set by hand, and hours pass between the runs."""

    @classmethod
    def setUpClass(cls):
        cls.template = tempfile.TemporaryDirectory()
        cls.addClassCleanup(cls.template.cleanup)
        with running_siphon(pathlib.Path(cls.template.name), "http://127.0.0.1:1"):
            pass

    def setUp(self):
        directory = tempfile.TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        self.directory = pathlib.Path(directory.name)
        self.now = START
        self.siphon, self.upvote, self.asked = [], [], []
        self.built = 0
        self.database = self.directory / "siphon.db"
        source = pathlib.Path(self.template.name) / "siphon.db"
        with (
            contextlib.closing(sqlite3.connect(source)) as old,
            contextlib.closing(sqlite3.connect(self.database)) as new,
        ):
            old.backup(new)
        with self.write() as db:
            db.execute(
                "INSERT INTO feeds VALUES ('r/emacs', 'threshold=60', 'r/emacs', ?, ?, 0)", [stored(self.now)] * 2
            )
        self.polled(average=100)
        (self.directory / "feeds.txt").write_text("emacs 60\n")
        self.siphon_url = self.enterContext(server(lambda path: self.answer("siphon", path)))
        self.upvote_url = self.enterContext(server(lambda path: self.answer("upvote", path)))

    def answer(self, side, path):
        self.asked.append((side, path))
        posts = getattr(self, side)
        if isinstance(posts, tuple):
            return posts
        return 200, feed(posts, self.now + self.built if side == "upvote" else None)

    @contextlib.contextmanager
    def write(self):
        with contextlib.closing(sqlite3.connect(self.database)) as db, db:
            yield db

    def polled(self, average):
        """The last rounds, of hot and of the month. What was in hot stays there."""
        moment = stored(self.now)
        with self.write() as db:
            last_hot = "(SELECT succeeded FROM sources WHERE listing = 'hot')"
            db.execute(f"UPDATE posts SET last_seen = ? WHERE last_seen = {last_hot}", (moment,))
            db.execute("DELETE FROM sources")
            for listing, known in (("hot", None), ("top-month", average)):
                db.execute(
                    "INSERT INTO sources VALUES ('r/emacs', ?, ?, ?, NULL, NULL, ?)", (listing, moment, moment, known)
                )

    def knows(self, name, score, hot=True, qualified=None, body="text", listing="hot"):
        with self.write() as db:
            content = json.dumps({"body": {"type": "crosspost", "original": {"type": body}}})
            seen = stored(self.now if hot else self.now - DAY)
            db.execute("INSERT OR REPLACE INTO posts VALUES (?, ?, 0, ?, ?, ?)", (name, score, seen, seen, content))
            if qualified is not None:
                moment = stored(qualified)
                db.execute("INSERT OR REPLACE INTO qualified VALUES ('r/emacs', 'threshold=60', ?, ?)", (name, moment))
                db.execute(
                    "INSERT INTO rounds (source, listing, time, duration, fetched, qualified)"
                    " VALUES ('r/emacs', ?, ?, 1, 1, 1)",
                    (listing, moment),
                )

    def run_once(self, hours=1, database=True):
        """Lets the time pass after the run."""
        options = argparse.Namespace(
            siphon=self.siphon_url,
            upvote=self.upvote_url,
            feeds=self.directory / "feeds.txt",
            database=self.database if database else None,
            output=self.directory / "runs.jsonl",
        )
        with mock.patch.object(compare_feeds.time, "time", lambda: self.now), contextlib.redirect_stdout(None):
            compare_feeds.run(options)
        self.now += hours * HOUR
        # The listings of the next hour.
        self.polled(self.average())

    def average(self):
        with self.write() as db:
            return db.execute("SELECT average FROM sources WHERE listing = 'top-month'").fetchone()[0]

    def runs(self):
        return compare_feeds.read_runs(self.directory / "runs.jsonl")

    def verdicts(self):
        return {(d.kind, d.post): d.verdict for d in compare_feeds.evaluate(self.runs())[3]}

    def expect(self, **verdicts):
        self.assertEqual(self.verdicts(), {("siphon", name): verdict for name, verdict in verdicts.items()})

    def expect_upvote(self, **verdicts):
        self.assertEqual(self.verdicts(), {("upvote", name): verdict for name, verdict in verdicts.items()})

    # Equal and nearly equal

    def test_equal_feeds(self):
        self.siphon = self.upvote = [post("a"), post("b")]
        self.run_once()
        self.run_once()
        self.assertEqual(self.verdicts(), {})
        report = compare_feeds.render(self.runs())
        self.assertIn("2 runs", report)
        self.assertIn("## Open\n\nNothing.", report)

    def test_asks_for_the_url_that_elfeed_uses(self):
        self.run_once()
        path = "/?subreddit=emacs&threshold=60&view=rss"
        self.assertEqual(self.asked, [("upvote", path), ("siphon", path)])

    def test_gone_in_the_next_run(self):
        for side, verdict in (("siphon", self.expect), ("upvote", self.expect_upvote)):
            with self.subTest(side):
                self.setUp()
                setattr(self, side, [post("a")])
                self.run_once()
                verdict(a="open")
                self.siphon = self.upvote = [post("a")]
                self.run_once()
                verdict(a="timing")
                self.assertIn(
                    "Timing: in one run, gone in the next | " + ("1 | 0" if side == "siphon" else "0 | 1"),
                    compare_feeds.render(self.runs()),
                )

    def test_comes_and_goes(self):
        for _ in range(2):
            self.upvote = [post("a")]
            self.run_once()
            self.upvote = []
            self.run_once()
        self.expect_upvote(a="open")

    def test_twice_in_a_row_is_more_than_timing(self):
        self.upvote = [post("a")]
        self.run_once()
        self.run_once()
        self.siphon = self.upvote
        self.run_once()
        self.expect_upvote(a="open")

    def test_a_failed_fetch_is_no_end_of_a_difference(self):
        self.upvote = [post("a")]
        self.run_once()
        self.siphon = (500, "broken")
        self.run_once()
        self.expect_upvote(a="open")
        self.siphon = []
        self.run_once()
        self.expect_upvote(a="open")

    # Only in Siphon

    def test_kept_after_upvote_dropped_it(self):
        self.siphon = self.upvote = [post("a"), post("b"), post("c")]
        for name in "abc":
            self.knows(name, 70, qualified=self.now)
        self.run_once()
        self.upvote = []
        self.knows("a", 70, hot=False)
        self.knows("b", 59)
        self.run_once()
        self.run_once()
        # Upvote RSS had no reason to drop c, so its feed may be broken.
        self.expect(a="kept", b="kept", c="open")

    def test_dropped_by_upvote_without_the_database(self):
        self.siphon = self.upvote = [post("a")]
        self.run_once(database=False)
        self.upvote = []
        self.run_once(database=False)
        self.run_once(database=False)
        self.expect(a="open")

    def test_kept_after_leaving_hot(self):
        self.siphon = [post("a"), post("b")]
        self.knows("a", 70, hot=False, qualified=self.now - HOUR)
        self.knows("b", 50, hot=False, qualified=self.now - HOUR)
        self.run_once()
        self.run_once()
        # Nothing shows that b ever had enough points.
        self.expect(a="kept", b="open")

    def test_kept_although_the_score_fell(self):
        self.siphon = [post("a")]
        self.knows("a", 60, qualified=self.now)
        self.run_once()
        self.knows("a", 59)
        self.run_once()
        self.run_once()
        self.expect(a="kept")

    def test_kept_for_too_long(self):
        self.siphon = self.upvote = [post("a")]
        self.knows("a", 70, qualified=self.now)
        self.run_once(hours=7 * 24 + 1)
        self.upvote = []
        self.run_once()
        self.siphon = []
        self.run_once()
        self.expect(a="open")

    def test_kept_for_too_long_without_the_database(self):
        self.siphon = self.upvote = [post("a")]
        self.run_once(hours=7 * 24 + 1, database=False)
        self.upvote = []
        self.run_once(database=False)
        self.expect(a="open")

    def test_caught_up_after_a_gap(self):
        self.siphon = [post("a")]
        self.knows("a", 70, hot=False, qualified=self.now - HOUR, listing="top-week")
        self.run_once()
        self.run_once()
        self.expect(a="caught-up")

    def test_newer_than_the_cached_feed(self):
        self.siphon = [post("a"), post("b")]
        self.built = -600
        self.knows("a", 70, qualified=self.now - 300)
        self.knows("b", 70, qualified=self.now - 900)
        self.run_once()
        self.expect(a="cache", b="open")

    def test_average_of_upvote_is_higher(self):
        self.siphon = [post("a"), post("b")]
        self.polled(average=120)
        self.run_once()
        self.polled(average=100)
        self.knows("a", 71, qualified=self.now)
        self.knows("b", 72, qualified=self.now)
        self.run_once()
        self.run_once()
        self.expect(a="averages", b="open")
        # The old average no longer counts.
        self.now += 2 * DAY
        self.run_once()
        self.run_once()
        self.expect(a="open", b="open")

    def test_siphon_only_for_no_reason(self):
        self.siphon = [post("a")]
        self.knows("a", 70, qualified=self.now)
        self.run_once()
        self.run_once()
        self.expect(a="open")
        self.assertIn("score 70, Siphon's cutoff 60, in hot", compare_feeds.render(self.runs()))

    def test_dropped_too_early(self):
        for database in (True, False):
            with self.subTest(database=database):
                self.setUp()
                self.run_once()
                self.siphon = self.upvote = [post("a")]
                self.knows("a", 70, qualified=self.now)
                self.run_once(database=database)
                self.siphon = self.upvote = []
                self.run_once(database=database)
                self.run_once(database=database)
                self.assertEqual(self.verdicts(), {("dropped", "a"): "open"})

    def test_dropped_after_7_days(self):
        self.siphon = self.upvote = [post("a")]
        self.knows("a", 70, qualified=self.now)
        self.run_once(hours=7 * 24)
        self.siphon = self.upvote = []
        self.run_once()
        self.assertEqual(self.verdicts(), {})

    # Only in Upvote RSS

    def test_expired(self):
        self.upvote = [post("a")]
        self.knows("a", 70, qualified=self.now - 7 * DAY)
        self.run_once()
        self.run_once()
        self.expect_upvote(a="expired")

    def test_expired_without_the_database(self):
        self.siphon = self.upvote = [post("a")]
        self.run_once(hours=7 * 24, database=False)
        self.siphon = []
        self.run_once(database=False)
        self.run_once(database=False)
        self.expect_upvote(a="expired")

    def test_qualified_but_not_shown(self):
        self.upvote = [post("a")]
        self.knows("a", 70, qualified=self.now - DAY)
        self.run_once()
        self.run_once()
        self.expect_upvote(a="open")

    def test_removed(self):
        self.upvote = [post("a")]
        self.knows("a", 70, body="removed")
        self.run_once()
        self.run_once()
        self.expect_upvote(a="removed")

    def test_no_average(self):
        self.upvote = [post("a")]
        self.knows("a", 1)
        self.polled(average=None)
        self.run_once()
        self.run_once()
        self.expect_upvote(a="no-average")

    def test_no_average_yet(self):
        self.upvote = [post("a")]
        self.knows("a", 1)
        with self.write() as db:
            db.execute(
                "UPDATE sources SET average = NULL, succeeded = NULL, failed_rounds = 1, problem = ?"
                " WHERE listing = 'top-month'",
                (json.dumps({"type": "private"}),),
            )
        self.run_once()
        self.expect_upvote(a="open")
        self.assertIn("Siphon has no average yet", compare_feeds.render(self.runs()))

    def test_average_of_upvote_is_lower(self):
        self.upvote = [post("a"), post("b")]
        self.polled(average=80)
        self.run_once()
        self.polled(average=100)
        self.knows("a", 48)
        self.knows("b", 47)
        self.run_once()
        self.run_once()
        self.expect_upvote(a="averages", b="open")

    def test_upvote_only_for_no_reason(self):
        self.upvote = [post("a"), post("b")]
        self.knows("a", 60)
        self.run_once()
        self.run_once()
        self.expect_upvote(a="open", b="open")
        report = compare_feeds.render(self.runs())
        self.assertIn("score 60, Siphon's cutoff 60, in hot", report)
        self.assertIn("Siphon does not know it", report)

    def test_without_the_database_it_stays_open(self):
        self.siphon, self.upvote = [post("a")], [post("b")]
        self.knows("a", 70, hot=False, qualified=self.now)
        self.knows("b", 70, body="removed")
        self.database.rename(self.directory / "elsewhere.db")
        for _ in range(2):
            with mock.patch.object(self, "polled"), mock.patch.object(self, "average"):
                self.run_once()
        self.assertEqual(self.verdicts(), {("siphon", "a"): "open", ("upvote", "b"): "open"})
        report = compare_feeds.render(self.runs())
        self.assertIn("2 of them without Siphon's database", report)
        self.assertIn("could not be read: OperationalError", report)
        self.assertFalse(self.database.exists())

    # Fields

    def expect_field(self, name, ours, theirs, verdict):
        with self.subTest(ours=ours, theirs=theirs):
            self.setUp()
            self.siphon, self.upvote = [post("a", **{name: ours})], [post("a", **{name: theirs})]
            self.run_once()
            self.run_once()
            self.assertEqual(self.verdicts(), {(name, "a"): verdict})

    def test_titles(self):
        for ours, theirs, verdict in (
            ("“Fancy” – it’s  «x»\u200b", '"Fancy" - it\'s "x"', "punctuation"),
            ("5 &gt; 3 e\u0301", "5 > 3 é", "punctuation"),
            ("R & D at AT&T (example.com)", "R  D at ATT (example.com)", "ampersand"),
            ("Look (/r/ClaudeAI) [NSFW]", "Look (/r/claudeai) [NSFW]", "spelling"),
            ("Look", "Look [NSFW]", "open"),
            ("Look (/r/ClaudeAI)", "Look (/r/codex)", "open"),
            ("Look (Gallery)", "Look (i.redd.it)", "open"),
            ("“Fancy”", "Fancy", "open"),
        ):
            self.expect_field("title", ours, theirs, verdict)

    def test_links(self):
        link = "https://example.com/"
        for ours, theirs, verdict in (
            (link + "%C3%BC?a%5B%5D=100%25", link + "ü?a[]=100%", "encoding"),
            (link + "?utm_source=a&utm_medium=b&id=3", link + "?&&id=3", "tracking"),
            (link + "%C3%BC?id=1&fbclid=x", link + "ü?id=1&", "tracking"),
            (link + "?id=1", link + "?id=2", "open"),
            (link + "%2F", link + "/", "open"),
            (link + "?ref=a&id=3", link + "?id=3", "open"),
        ):
            self.expect_field("link", ours, theirs, verdict)

    def test_comments_links(self):
        self.expect_field("comments", "https://www.reddit.com/%C3%A9/", "https://www.reddit.com/é/", "encoding")
        self.expect_field("comments", "https://www.reddit.com/?utm_a=b", "https://www.reddit.com/?", "open")

    def test_another_guid_is_never_only_timing(self):
        guid = post("a")["guid"]
        self.siphon, self.upvote = [post("a")], [post("a", guid=guid + "?x")]
        self.run_once()
        self.upvote = self.siphon
        self.run_once()
        self.assertEqual(self.verdicts(), {("guid", "a"): "open"})

    # Failures

    def test_failures(self):
        for answer, message in (
            ((406, "The requested subreddit emacs does not exist."), "HTTP 406: The requested subreddit"),
            ((200, "<br />Warning: <rss>"), "not a feed"),
            ((200, "<html></html>"), "not a feed: no channel"),
        ):
            with self.subTest(message):
                self.setUp()
                self.siphon, self.upvote = [post("a")], answer
                self.run_once()
                self.assertEqual(self.verdicts(), {})
                self.assertIn(f"Upvote RSS: 1× from {compare_feeds.local(START)} to", compare_feeds.render(self.runs()))
                self.assertIn(message, self.runs()[0]["feeds"][0]["upvote"]["error"])

    def test_server_is_down(self):
        self.siphon_url = f"http://127.0.0.1:{free_port()}"
        (self.directory / "feeds.txt").write_text("".join(f"sub{n} 60\n" for n in range(5)))
        self.run_once()
        errors = [record["siphon"]["error"] for record in self.runs()[0]["feeds"]]
        self.assertEqual(["refused" in error for error in errors], [True] * 3 + [False] * 2)
        self.assertEqual(errors[-1], "not asked, after 3 requests without an answer")
        self.assertEqual(len(self.asked), 5, "Upvote RSS is still asked")

    def test_a_server_that_answers_with_errors_is_asked_on(self):
        self.upvote = (500, "broken")
        (self.directory / "feeds.txt").write_text("".join(f"sub{n} 60\n" for n in range(5)))
        self.run_once()
        self.assertEqual(sum(side == "upvote" for side, _ in self.asked), 5)

    def test_unknown_entity_in_a_title(self):
        broken = feed([post("a", title="Q AND A; more")]).replace("Q AND A;", "Q&A;")
        self.siphon, self.upvote = [post("a", title="Q&A; more")], (200, broken)
        self.run_once()
        self.assertEqual(self.runs()[0]["feeds"][0]["upvote"], ["a"])
        self.assertEqual(self.verdicts(), {})

    def test_empty_feeds_of_upvote_are_counted(self):
        self.siphon = [post("a")]
        self.run_once()
        self.assertIn("| r/emacs, 60% | 1 | 1 | 0 | 0 | 0 | 0 | 1 |", compare_feeds.render(self.runs()))

    def test_cut_off_line(self):
        self.run_once()
        path = self.directory / "runs.jsonl"
        path.write_text(path.read_text() + '{"time": 1')
        with contextlib.redirect_stderr(io.StringIO()):
            self.assertEqual(len(self.runs()), 1)

    def test_titles_are_written_once(self):
        self.siphon = self.upvote = [post("a")]
        self.run_once()
        self.run_once()
        self.assertEqual((self.directory / "runs.jsonl").read_text().count("Post a"), 1)


class RunningSiphon(unittest.TestCase):
    def test_command_line(self):
        directory = pathlib.Path(self.enterContext(tempfile.TemporaryDirectory()))
        reddit = free_port()
        mock_reddit = subprocess.Popen(
            [sys.executable, TESTS / "mock-reddit.py", str(reddit)], stderr=subprocess.DEVNULL
        )
        self.addCleanup(mock_reddit.wait)
        self.addCleanup(mock_reddit.terminate)
        deadline = time.time() + 20
        while time.time() < deadline:
            with contextlib.suppress(OSError), socket.create_connection(("127.0.0.1", reddit)):
                break
            time.sleep(0.05)
        siphon = self.enterContext(running_siphon(directory, f"http://127.0.0.1:{reddit}"))
        # Registers the feed and waits for its posts.
        content = urllib.request.urlopen(f"{siphon}/?subreddit=emacs&threshold=60").read()
        posts, _ = compare_feeds.parse_feed(content)
        gone, *stays = sorted(posts)
        # The last one is in the same listing, but its score of 6 is far below the cutoff.
        extra = "tsynd7r"
        self.assertNotIn(extra, posts)
        answer = feed([posts[name] for name in stays] + [post(extra)], int(time.time()))
        upvote = self.enterContext(server(lambda _: (200, answer)))
        (directory / "feeds.txt").write_text("emacs 60\n")

        def script(*arguments):
            return subprocess.run(
                [sys.executable, SCRIPT, *arguments], check=True, capture_output=True, text=True
            ).stdout

        for _ in range(2):
            script(
                *("run", "--siphon", siphon, "--upvote", upvote, "--feeds", directory / "feeds.txt"),
                *("--database", directory / "siphon.db", "--output", directory / "runs.jsonl"),
            )
        report = script("report", directory / "runs.jsonl")
        self.assertIn("| **Open** | 1 | 1 | 0 | 0 | 0 | 0 | 0 | 2 |", report)
        self.assertIn("score 6, Siphon's cutoff 16.2, in hot, averages in 2 days 27 to 27", report)
        self.assertRegex(report, rf"comments/{gone}/.*Siphon's cutoff 16.2, in hot")


if __name__ == "__main__":
    unittest.main()
