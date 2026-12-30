Reddit API responses from 2026-12-30, fetched with `raw_json=1`.

People's names, texts, IDs and links are masked and times are shifted; keys,
value types, scores and subreddit names are real. `error-*.json` hold status,
selected headers and body.

Hand-written, the first two from `posts/text.json`, the third from
`posts/article.json`:

- `posts/removed.json`: a text post removed by a moderator. What Reddit really
  sends for one is unverified, above all that `removed_by_category` is set.
- `posts/broken.json`: `created_utc` is null.
- `posts/odd-characters.json`: characters that XML, HTML or URIs treat specially
  in the permalink, title, URL and text.

Hand-written without a sample, so status, headers and body are unverified:

- `token.json`: the login succeeded.
- `error-login-rejected.json`: the login failed.
- `error-expired-token.json`: a listing requested with an expired token.
  `error-unauthorized.json` is what Reddit answered to a made-up one.
- `error-rate-limited.json`: a 429.
