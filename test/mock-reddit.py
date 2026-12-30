"""A Reddit for the built executable, with the saved listings: every subreddit
is r/haskell, except that r/missing does not exist.

Usage: mock-reddit.py PORT. Logs each request. The cabal tests use
Siphon.MockReddit, which can do more but is not a program of its own.
"""

import json
import pathlib
import sys
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer

FIXTURES = pathlib.Path(__file__).parent / "fixtures"
LISTINGS = {"hot": "hot", "top": "top-month"}


class Reddit(BaseHTTPRequestHandler):
    def do_POST(self):
        self.rfile.read(int(self.headers.get("content-length", 0)))
        self.reply_with("token")

    def do_GET(self):
        _, _, subreddit, listing = self.path.split("?")[0].split("/")
        if subreddit == "missing":
            self.reply_with("error-missing")
        else:
            body = (FIXTURES / f"{LISTINGS[listing]}.json").read_bytes()
            self.reply(200, {"content-type": "application/json; charset=UTF-8"}, body)

    def reply_with(self, name):
        saved = json.loads((FIXTURES / f"{name}.json").read_text())
        self.reply(saved["status"], saved["headers"], saved["body"].encode())

    def reply(self, status, headers, body):
        self.send_response(status)
        for name, value in headers.items():
            self.send_header(name, value)
        self.send_header("content-length", str(len(body)))
        self.end_headers()
        self.wfile.write(body)


ThreadingHTTPServer(("127.0.0.1", int(sys.argv[1])), Reddit).serve_forever()
