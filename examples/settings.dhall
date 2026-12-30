-- Settings of siphon, read once at the start: siphon settings.dhall
--
-- Imports are switched off. Reddit's login does not belong here but in the
-- environment: REDDIT_CLIENT_ID, REDDIT_CLIENT_SECRET and REDDIT_USER.
{ -- Required. Siphon creates the file, but not its directory.
  databasePath = "/var/lib/siphon/siphon.db"

-- The rest may be left out. These are the defaults.

, -- On 127.0.0.1 only.
  port = 9999
, -- Where Reddit hands out tokens and where it lists posts. Only tests need
  -- anything else.
  tokenUrl = "https://www.reddit.com"
, listingUrl = "https://oauth.reddit.com"
}
