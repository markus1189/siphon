#!/usr/bin/env python3
"""Compares the feeds of Siphon with those of Upvote RSS while both are running.

    compare-feeds.py run --siphon URL --upvote URL --feeds FILE --database FILE --output FILE
    compare-feeds.py report FILE

"run" fetches every feed once from both and appends one JSON line to the output. Meant to run hourly. "report" explains
the differences over all runs, as Markdown. What it cannot prove from the data stays open.

The list of feeds has one "subreddit threshold" per line. To make it from elfeed's configuration:

    emacs --batch emacs-config.el --eval '(progn (emacs-lisp-mode)
      (while (re-search-forward "(:subreddit " nil t)
        (goto-char (match-beginning 0))
        (if (nth 4 (syntax-ppss)) (forward-line)
          (let ((feed (read (current-buffer))))
            (princ (format "%s %d\\n" (plist-get feed :subreddit) (or (plist-get feed :threshold) 60)))))))' > feeds.txt

Siphon's database is only read. Its directory belongs to root, and without it most differences stay open.
"""

import argparse
import collections
import contextlib
import datetime
import html
import http.client
import itertools
import json
import pathlib
import re
import sqlite3
import sys
import time
import unicodedata
import urllib.error
import urllib.parse
import urllib.request
import xml.etree.ElementTree
from email.utils import parsedate_to_datetime

HOUR = 60 * 60
DAY = 24 * HOUR

SIPHON_RETENTION = 7 * DAY
# Upvote RSS 1.8.1 uses an average for up to 23.6 hours (TOP_MONTHLY_POSTS_EXPIRATION in config.php), and Siphon asks
# for its own daily. So within two days there is one of Siphon's from before and one from after that of Upvote RSS.
AVERAGES_WITHIN = 2 * DAY

# Upvote RSS needs up to 34 seconds for a cold feed, more if websites are slow.
UPVOTE_TIMEOUT = 180
SIPHON_TIMEOUT = 60
# Otherwise a hanging server would make a run take hours.
GIVE_UP_AFTER = 3

OPEN = "open"
TIMING = "timing"
EXPLANATIONS = {
    "kept": "Siphon keeps a post for 7 days, Upvote RSS drops it when it leaves hot or its score falls",
    "caught-up": "Siphon found it in the top posts of the week, after a gap in its polling",
    "cache": "It qualified after Upvote RSS had built the feed, which it caches for 59 minutes",
    "averages": "The score lies between cutoffs from different times: both cache the average for a day",
    "expired": "Its 7 days in Siphon are over, and a post qualifies only once",
    "removed": "The post was removed on Reddit: Siphon does not add it",
    "no-average": "No average for the month: nothing passes in Siphon, everything in Upvote RSS",
    "punctuation": "Upvote RSS replaces typographic quotes, dashes and spaces and decodes HTML entities",
    "ampersand": "Upvote RSS loses a single & in titles",
    "spelling": "Upvote RSS spells the subreddit as in the feed's URL, Siphon as Reddit does",
    "encoding": "The same address: Siphon percent-encodes what a URL must not contain",
    "tracking": "Upvote RSS removes tracking parameters",
}
KINDS = {
    "siphon": "only in Siphon",
    "upvote": "only in Upvote RSS",
    "title": "title",
    "link": "link",
    "comments": "comments link",
    "guid": "GUID",
    "dropped": "dropped by Siphon",
}


# --- run --------------------------------------------------------------------------------------------------------------


class FetchError(Exception):
    """The second argument is True if the server did not answer at all."""


def fetch(base, subreddit, threshold, timeout):
    # As in elfeed: Upvote RSS caches a feed under the exact order of the parameters.
    url = f"{base.rstrip('/')}/?subreddit={subreddit}&threshold={threshold}&view=rss"
    opener = urllib.request.build_opener(urllib.request.ProxyHandler({}))
    try:
        with opener.open(url, timeout=timeout) as response:
            return parse_feed(response.read())
    except urllib.error.HTTPError as error:
        with error:
            body = error.read(200).decode(errors="replace").strip()
        raise FetchError(f"HTTP {error.code}: {body.splitlines()[0] if body else 'no text'}", False) from error
    except (OSError, http.client.HTTPException) as error:
        raise FetchError(str(getattr(error, "reason", None) or error) or type(error).__name__, True) from error


def parse_feed(content):
    # Upvote RSS writes a title such as "Q&A; more" as it is, which is an unknown entity in XML.
    text = re.sub(r"&(?!(?:amp|lt|gt|quot|apos|#\d+|#x[0-9a-fA-F]+);)", "&amp;", content.decode(errors="replace"))
    try:
        channel = xml.etree.ElementTree.fromstring(text).find("channel")
    except xml.etree.ElementTree.ParseError as error:
        raise FetchError(f"not a feed: {error}", False) from error
    if channel is None:
        raise FetchError("not a feed: no channel", False)
    posts = {}
    for item in channel.iterfind("item"):
        post = {name: item.findtext(name) or "" for name in ("title", "link", "comments", "guid")}
        found = re.search(r"/comments/(\w+)", post["guid"])
        posts[found[1] if found else post["guid"]] = post
    built = channel.findtext("lastBuildDate")
    return posts, int(parsedate_to_datetime(built).timestamp()) if built else None


def read_database(path, subreddit, threshold, ids):
    """What Siphon knows about these posts, and the numbers it judges them by."""
    source, rule = f"r/{subreddit}".lower(), f"threshold={threshold}"
    uri = f"file:{urllib.parse.quote(str(path))}?mode=ro"
    with contextlib.closing(sqlite3.connect(uri, uri=True, timeout=10)) as db:
        # Everything from one moment.
        db.execute("BEGIN")
        listings = {
            listing: (succeeded, average, problem)
            for listing, succeeded, average, problem in db.execute(
                "SELECT listing, succeeded, average, problem FROM sources WHERE source = ?", (source,)
            )
        }
        hot, _, hot_problem = listings.get("hot", (None, None, None))
        average_from, average, average_problem = listings.get("top-month", (None, None, None))
        posts = {}
        for post in ids:
            row = db.execute("SELECT score, last_seen, content FROM posts WHERE id = ?", (post,)).fetchone()
            if row is None:
                continue
            score, last_seen, content = row
            facts = {"score": score}
            # Both are the time of the round.
            if hot and last_seen >= hot:
                facts["hot"] = True
            if is_removed(json.loads(content)["body"]):
                facts["removed"] = True
            qualified = db.execute(
                "SELECT qualified, EXISTS (SELECT 1 FROM rounds WHERE source = q.source AND time = q.qualified"
                " AND listing = 'top-week') FROM qualified q WHERE (source, rule, post) = (?, ?, ?)",
                (source, rule, post),
            ).fetchone()
            if qualified:
                facts["qualified"] = seconds(qualified[0])
                if qualified[1]:
                    facts["week"] = True
            posts[post] = facts
    return {
        "average": average,
        "average_from": seconds(average_from),
        "hot": seconds(hot),
        "problem": hot_problem or average_problem,
        "posts": posts,
    }


def is_removed(body):
    while body["type"] == "crosspost":
        body = body["original"]
    return body["type"] == "removed"


def seconds(text):
    return text and int(datetime.datetime.fromisoformat(text).timestamp())


def compare(subreddit, threshold, siphon, upvote, database, known):
    """The record of one feed. Siphon and upvote are functions that fetch it."""
    record = {"feed": f"{subreddit} {threshold}"}
    feeds = {}
    for side, get in (("upvote", upvote), ("siphon", siphon)):
        try:
            feeds[side], built = get(subreddit, threshold)
            record[side] = sorted(feeds[side])
            if side == "upvote":
                record["built"] = built
        except FetchError as error:
            record[side] = {"error": error.args[0]}
    record["time"] = int(time.time())
    if len(feeds) < 2:
        return record

    fields = {}
    for post in feeds["siphon"].keys() & feeds["upvote"].keys():
        ours, theirs = feeds["siphon"][post], feeds["upvote"][post]
        if different := {name: [ours[name], theirs[name]] for name in ours if ours[name] != theirs[name]}:
            fields[post] = different
    if fields:
        record["fields"] = fields

    everything = feeds["upvote"] | feeds["siphon"]
    qualified = {}
    if database:
        try:
            facts = read_database(database, subreddit, threshold, everything)
            qualified = {post: known_facts.get("qualified") for post, known_facts in facts["posts"].items()}
            unequal = feeds["siphon"].keys() ^ feeds["upvote"].keys()
            facts["posts"] = {post: facts["posts"][post] for post in unequal if post in facts["posts"]}
            record["database"] = facts
        except (sqlite3.Error, KeyError, ValueError) as error:
            record["database"] = {"error": f"{type(error).__name__}: {error}"}
    # Only once per post, or a week would take many times the space.
    if new := {
        post: [content["title"], content["guid"], qualified.get(post)]
        for post, content in everything.items()
        if post not in known
    }:
        record["new"] = new
        known.update(new)
    return record


def patient(base, timeout):
    """Fetches from one server, until it has not answered several times in a row."""
    silent = 0

    def get(subreddit, threshold):
        nonlocal silent
        if silent >= GIVE_UP_AFTER:
            raise FetchError(f"not asked, after {silent} requests without an answer", True)
        try:
            feed = fetch(base, subreddit, threshold, timeout)
        except FetchError as error:
            silent = silent + 1 if error.args[1] else 0
            raise
        silent = 0
        return feed

    return get


def read_feeds(path):
    feeds = []
    for number, line in enumerate(path.read_text().splitlines(), 1):
        if not line.strip():
            continue
        if not (match := re.fullmatch(r"([\w-]+) (\d+)", line.strip(), re.ASCII)):
            sys.exit(f"{path}:{number}: expected a subreddit and a threshold, not {line!r}")
        feeds.append((match[1], int(match[2])))
    if not feeds:
        sys.exit(f"{path}: no feeds")
    return feeds


def run(options):
    known = {post for record in read_runs(options.output) for feed in record["feeds"] for post in feed.get("new", {})}
    siphon, upvote = patient(options.siphon, SIPHON_TIMEOUT), patient(options.upvote, UPVOTE_TIMEOUT)
    start = int(time.time())
    feeds = [compare(*feed, siphon, upvote, options.database, known) for feed in read_feeds(options.feeds)]
    with options.output.open("a") as output:
        output.write(json.dumps({"time": start, "feeds": feeds}, ensure_ascii=False, separators=(",", ":")) + "\n")
    failed = sum(isinstance(feed[side], dict) for feed in feeds for side in ("siphon", "upvote"))
    print(f"{len(feeds)} feeds in {time.time() - start:.0f} s, {failed} fetches failed")


def read_runs(path):
    runs = []
    if path.exists():
        for number, line in enumerate(path.read_text().splitlines(), 1):
            try:
                runs.append(json.loads(line))
            except ValueError:
                print(f"{path}:{number}: skipped, not JSON", file=sys.stderr)
    return runs


# --- why a post is only in one of the two -----------------------------------------------------------------------------
#
# Each function looks at one comparison of a feed, given all of them up to that one, and returns a key of EXPLANATIONS
# and what it is based on. The key is None if nothing explains the difference, and OPEN if it contradicts Siphon's own
# rules.


def explain_siphon_only(history, post):
    now = history[-1]
    facts = facts_about(now, post)
    since = (facts or {}).get("qualified") or next(c["time"] for c in history if post in c["siphon"])
    if now["time"] - since > SIPHON_RETENTION + 60:
        return OPEN, f"in Siphon since {local(since)}, which is more than 7 days"
    shown = [c["time"] for c in history if post in c["upvote"]]
    past = f"Upvote RSS had it until {local(shown[-1])}" if shown else "Upvote RSS never had it"
    if facts is None:
        return None, f"{past}; {why_no_facts(now)}"
    if now["built"] and since > now["built"]:
        return "cache", f"qualified {local(since)}, Upvote RSS built its feed {local(now['built'])}"
    state = describe(now, facts)
    if is_below(now, facts) or not facts.get("hot"):
        if shown:
            return "kept", f"{past}; {state}"
        # Siphon stores no scores of the past, so without this it would only be a guess that the post ever passed.
        if any(passes(c, facts_about(c, post)) for c in history):
            return "caught-up" if facts.get("week") else "kept", state
        return None, f"{state}; no run saw it pass"
    if any(facts["score"] < cutoff(now, average) for average in recent_averages(history)):
        return "averages", f"{state}, {describe_averages(history)}"
    return None, f"{past}; {state}, {describe_averages(history)}"


def explain_upvote_only(history, post):
    now = history[-1]
    facts = facts_about(now, post)
    shown = [c["time"] for c in history if post in c["siphon"]]
    since = (facts or {}).get("qualified") or (shown[0] if shown else None)
    if since and now["time"] - since >= SIPHON_RETENTION:
        return "expired", f"in Siphon since {local(since)}"
    if since:
        return None, f"qualified in Siphon {local(since)}, but it is not in the feed"
    if facts is None:
        return None, why_no_facts(now)
    database, state = now["database"], describe(now, facts)
    if facts.get("removed"):
        return "removed", state
    if database["average"] is None:
        if database["average_from"]:
            return "no-average", state
        return None, f"Siphon has no average yet; {state}"
    if is_below(now, facts) and any(facts["score"] >= cutoff(now, average) for average in recent_averages(history)):
        return "averages", f"{state}, {describe_averages(history)}"
    return None, f"{state}, {describe_averages(history)}"


def facts_about(comparison, post):
    return comparison.get("database", {}).get("posts", {}).get(post)


def why_no_facts(comparison):
    database = comparison.get("database")
    if database is None:
        return "Siphon's database was not read"
    if "error" in database:
        return f"Siphon's database could not be read: {database['error']}"
    polled = (
        f"its last poll was {local(database['hot'])}" if database["hot"] else "it has not polled this subreddit yet"
    )
    return f"Siphon does not know it, {polled}{problem_of(database)}"


def cutoff(comparison, average):
    """As in Siphon.Rule and in Upvote RSS."""
    return int(comparison["feed"].split()[1]) * average / 100


def is_below(comparison, facts):
    average = comparison["database"]["average"]
    return average is None or facts["score"] < cutoff(comparison, average)


def passes(comparison, facts):
    return facts is not None and not is_below(comparison, facts)


def recent_averages(history):
    return [
        c["database"]["average"]
        for c in history
        if history[-1]["time"] - c["time"] <= AVERAGES_WITHIN and c.get("database", {}).get("average") is not None
    ]


def describe(comparison, facts):
    database = comparison["database"]
    average = database["average"]
    limit = "no average" if average is None else f"Siphon's cutoff {cutoff(comparison, average):g}"
    place = "in hot" if facts.get("hot") else "no longer in hot"
    return f"score {facts['score']}, {limit}, {place}{problem_of(database)}"


def problem_of(database):
    return f", Siphon's last poll failed: {database['problem']}" if database.get("problem") else ""


def describe_averages(history):
    known = recent_averages(history)
    return f"averages in 2 days {min(known)} to {max(known)}" if known else "no averages"


# --- why a field differs ----------------------------------------------------------------------------------------------


def explain_field(name, ours, theirs):
    detail = f"Siphon {ours!r}, Upvote RSS {theirs!r}"
    if name == "title":
        return explain_title(ours, theirs), detail
    if name in ("link", "comments"):
        if percent_encoded(ours) == percent_encoded(theirs):
            return "encoding", detail
        if name == "link" and percent_encoded(without_tracking(ours)) == percent_encoded(theirs):
            return "tracking", detail
        return None, detail
    # Elfeed would take it for another entry.
    return OPEN, detail


def explain_title(ours, theirs):
    expected, actual = normalized(ours), without_extra_space(theirs)
    without_ampersand = without_extra_space(without_single_ampersands(expected))
    if expected == actual:
        return "punctuation"
    if without_ampersand == actual:
        return "ampersand"
    if lower_case_subreddit(actual) in (lower_case_subreddit(expected), lower_case_subreddit(without_ampersand)):
        return "spelling"
    return None


def normalized(title):
    """Post::normalize_title in Upvote RSS."""
    title = decode_entities(decode_entities(re.sub(r"[\r\n]", " ", title)))
    title = re.sub(r"[\u200b\u200c\u200d\u2060\u00ad\ufeff\x00-\x08\x0b-\x1f\x7f]", "", title)
    for characters, replacement in (("\u2018\u2019\u201a\u201b", "'"), ("\u201c\u201d\u201e\u201f\u00ab\u00bb", '"')):
        title = re.sub(f"[{characters}]", replacement, title)
    return without_extra_space(re.sub("[\u2013\u2014\u2212]", "-", title))


def decode_entities(text):
    # Unlike html.unescape, PHP wants the semicolon.
    return re.sub(r"&(?:#\d+|#[xX][0-9a-fA-F]+|[A-Za-z][A-Za-z0-9]*);", lambda entity: html.unescape(entity[0]), text)


def without_extra_space(text):
    return unicodedata.normalize("NFC", " ".join(text.split()))


def without_single_ampersands(title):
    """What PHP's DOMDocument::createElement does to them, seen with PHP 8.4 and libxml 2.13 and 2.15."""
    return re.sub(r"&(?!(?:#\d+|#x[0-9a-fA-F]+|[A-Za-z_:][\w:.-]*);)", "", title)


def lower_case_subreddit(title):
    return re.sub(r"\(/r/[\w-]+\)(?= \[NSFW\]$|$)", lambda suffix: suffix[0].lower(), title)


def without_tracking(url):
    """cleanURL in Upvote RSS, which sees & as &amp; and so leaves some of them behind."""
    url = url.replace("&", "&amp;")
    url = re.sub(r"&?utm_(.*?)=[^&]+", "", url)
    url = re.sub(r"&?(guccounter|guce_referrer|guce_referrer_sig|fbclid|gclid|gclsrc|gclaw)=[^&]+", "", url)
    return url.replace("&amp;", "&")


def percent_encoded(url):
    url = re.sub(r"%(?![0-9a-fA-F]{2})", "%25", url.strip())
    return urllib.parse.quote(url, safe="!#$%&'()*+,/:;=?@-._~")


# --- report -----------------------------------------------------------------------------------------------------------


Difference = collections.namedtuple("Difference", "feed kind post verdict detail first last count ongoing")


def judge_feed(feed, comparisons, posts):
    """All differences in the comparisons of one feed for which both fetches succeeded."""
    labels = collections.defaultdict(lambda: [None] * len(comparisons))
    for index, comparison in enumerate(comparisons):
        history = comparisons[: index + 1]
        ours, theirs = comparison["siphon"], comparison["upvote"]
        for post in ours - theirs:
            labels["siphon", post][index] = explain_siphon_only(history, post)
        for post in theirs - ours:
            labels["upvote", post][index] = explain_upvote_only(history, post)
        for post, fields in comparison.get("fields", {}).items():
            for name, values in fields.items():
                labels[name, post][index] = explain_field(name, *values)
        # Siphon drops a post only after 7 days, whether or not Upvote RSS still has it.
        for post in comparisons[index - 1]["siphon"] - ours if index else ():
            since = about(posts, post)[2] or earliest_start(history, post)
            if since and comparison["time"] - since < SIPHON_RETENTION:
                labels["dropped", post][index] = OPEN, f"in Siphon since {local(since)}, so it should still be there"
    result = []
    for (kind, post), marks in labels.items():
        found = [index for index, mark in enumerate(marks) if mark]
        first, last = (comparisons[index]["time"] for index in (found[0], found[-1]))
        result.append(Difference(feed, kind, post, *judge(marks), first, last, len(found), marks[-1] is not None))
    return result


def about(posts, post):
    """Title, GUID and when it qualified. Unknown if the run that saw it first is missing."""
    return posts.get(post, (post, f"https://redd.it/{post}", None))


def earliest_start(history, post):
    """When Siphon can have had it first. Unknown if it was there from the start."""
    first = next(index for index, c in enumerate(history) if post in c["siphon"])
    return history[first - 1]["time"] if first else None


def judge(marks):
    """The verdict for one difference, given its explanation in each comparison or None where there is no difference.

    One unexplained comparison can be bad timing, so it only counts if the next one is unexplained too, if there is no
    next one yet, or if the same happens again.
    """
    present = [mark for mark in marks if mark]
    for category, detail in present:
        if category == OPEN:
            return OPEN, detail
    if len(present) == 1 and not marks[-1]:
        return TIMING, present[0][1]
    alone = 0
    for index, mark in enumerate(marks):
        if mark and mark[0] is None:
            before, after = marks[index - 1] if index else None, marks[index + 1] if index + 1 < len(marks) else None
            alone += not before and not after
            if index + 1 == len(marks) or alone > 1 or (after and after[0] is None):
                return OPEN, next(detail for category, detail in reversed(present) if category is None)
    explained = [mark for mark in present if mark[0]]
    return explained[-1]


def report(options):
    runs = read_runs(options.runs)
    if not runs:
        sys.exit(f"{options.runs}: no runs")
    print(render(runs))


def evaluate(runs):
    """All records of each feed, those with both feeds, the posts, and the differences."""
    records, posts = collections.defaultdict(list), {}
    for record in (record for run_ in runs for record in run_["feeds"]):
        records[record["feed"]].append(record)
        for post, content in record.get("new", {}).items():
            posts.setdefault(post, content)
    compared, differences = {}, []
    for feed, all_records in records.items():
        compared[feed] = [
            record | {side: set(record[side]) for side in ("siphon", "upvote")}
            for record in all_records
            if isinstance(record["siphon"], list) and isinstance(record["upvote"], list)
        ]
        differences += judge_feed(feed, compared[feed], posts)
    differences.sort(key=lambda d: (d.feed.lower(), list(KINDS).index(d.kind), d.first, d.post))
    return records, compared, posts, differences


def render(runs):
    records, compared, posts, differences = evaluate(runs)
    unread = sum("average" not in c.get("database", {}) for comparisons in compared.values() for c in comparisons)
    scope = (
        f"{len(runs)} runs from {local(runs[0]['time'])} to {local(runs[-1]['time'])}, {len(records)} feeds, "
        f"{sum(map(len, compared.values()))} comparisons, {unread} of them without Siphon's database."
    )

    lines = [
        "# Siphon and Upvote RSS compared",
        "",
        scope,
        "",
        "## Total",
        "",
        *render_total(differences),
        "",
        "## Open",
        "",
        *(render_differences([d for d in differences if d.verdict == OPEN], posts) or ["Nothing.", ""]),
        "## Feeds",
        "",
        *render_feeds(records, compared, differences),
        "",
        "## Failed fetches",
        "",
        *(render_failures(records) or ["None."]),
        "",
        "## Explained",
        "",
        *(render_differences([d for d in differences if d.verdict not in (OPEN, TIMING)], posts) or ["Nothing.", ""]),
    ]
    return "\n".join(lines).rstrip()


def render_total(differences):
    counts = collections.Counter((d.verdict, d.kind) for d in differences)
    names = {
        OPEN: "**Open**",
        TIMING: "Timing: in one run, gone in the next",
        **{key: f"Explained: {text}" for key, text in EXPLANATIONS.items()},
    }
    yield table_row("Difference", *KINDS.values(), "Total")
    yield table_row("---", *["---:"] * (len(KINDS) + 1))
    for verdict, name in names.items():
        row = [counts[verdict, kind] for kind in KINDS]
        if any(row) or verdict in (OPEN, TIMING):
            yield table_row(name, *row, sum(row))
    yield table_row("All", *(sum(d.kind == kind for d in differences) for kind in KINDS), len(differences))


def render_differences(differences, posts):
    lines = []
    for feed, group in itertools.groupby(differences, key=lambda d: d.feed):
        lines += [f"### {feed_name(feed)}", "", *(render_difference(d, posts) for d in group), ""]
    return lines


def render_difference(d, posts):
    title, guid, _ = about(posts, d.post)
    until = "still" if d.ongoing else f"last {local(d.last)}"
    why = d.detail if d.verdict == OPEN else f"{d.verdict} ({d.detail})"
    return f"- {KINDS[d.kind]} since {local(d.first)} ({until}, {d.count}×): {link_to(title, guid)}: {escape(why)}"


def render_feeds(records, compared, differences):
    yield table_row(
        "Feed", "Compared", "Open", "Explained", "Timing", "Siphon failed", "Upvote RSS failed", "Upvote RSS empty"
    )
    yield table_row("---", *["---:"] * 7)
    for feed in sorted(records, key=str.lower):
        verdicts = [d.verdict for d in differences if d.feed == feed]
        failed = [sum(isinstance(record[side], dict) for record in records[feed]) for side in ("siphon", "upvote")]
        empty = sum(bool(c["siphon"] and not c["upvote"]) for c in compared[feed])
        opened, timing = verdicts.count(OPEN), verdicts.count(TIMING)
        yield table_row(
            feed_name(feed), len(compared[feed]), opened, len(verdicts) - opened - timing, timing, *failed, empty
        )
    yield ""
    yield (
        "“Empty” counts comparisons in which only Siphon had posts. Upvote RSS also sends an empty feed when its own "
        "request to Reddit failed."
    )


def render_failures(records):
    lines = []
    for feed in sorted(records, key=str.lower):
        for side, name in (("siphon", "Siphon"), ("upvote", "Upvote RSS")):
            if failed := [record for record in records[feed] if isinstance(record[side], dict)]:
                lines.append(
                    f"- {feed_name(feed)}, {name}: {len(failed)}× from {local(failed[0]['time'])} "
                    f"to {local(failed[-1]['time'])}, last: {escape(failed[-1][side]['error'])}"
                )
    return lines


def table_row(*cells):
    return "| " + " | ".join(map(str, cells)) + " |"


def feed_name(feed):
    return "r/{}, {}%".format(*feed.split())


def link_to(title, guid):
    return f"[{escape(title.strip())}](<{guid}>)"


def escape(text):
    return re.sub(r"([\\\[\]<>*_`|])", r"\\\1", " ".join(text.split()))


def local(moment):
    return time.strftime("%Y-%m-%d %H:%M", time.localtime(moment))


def main():
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    commands = parser.add_subparsers(required=True)
    command = commands.add_parser("run", help="fetch every feed once from both")
    command.add_argument("--siphon", required=True, metavar="URL")
    command.add_argument("--upvote", required=True, metavar="URL")
    command.add_argument("--feeds", required=True, metavar="FILE", type=pathlib.Path)
    command.add_argument("--database", metavar="FILE", type=pathlib.Path, help="siphon.db")
    command.add_argument("--output", required=True, metavar="FILE", type=pathlib.Path)
    command.set_defaults(action=run)
    command = commands.add_parser("report", help="explain the differences")
    command.add_argument("runs", metavar="FILE", type=pathlib.Path)
    command.set_defaults(action=report)
    options = parser.parse_args()
    options.action(options)


if __name__ == "__main__":
    main()
