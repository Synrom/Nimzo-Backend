# CRUD Backend for Nimzo

It's a normal REST-API that connects to a postgresql database.
It also implements a Watermelon compatible endpoint.

The whole backend is written in Haskell using Servant.

## Leaderboard migration

Before deploying the ranking changes, apply `initdb/30_leaderboard_exclusions.sql`
to the application database with `psql -v ON_ERROR_STOP=1 -f`. The migration
excludes `Stockfish v17.1` and recalculates existing ranks. Fresh Docker databases
apply it automatically.

## Deck search migration

Before deploying the search relevance changes, apply
`initdb/27_deck_search_relevance.sql` with `psql -v ON_ERROR_STOP=1 -f`
against the application database in autocommit mode (no `--single-transaction`).
It builds two public-deck GIN expression indexes concurrently, without rewriting
the decks table. Fresh Docker databases apply it automatically.

Both search endpoints rank normalized exact titles, title prefixes, whole
phrases in titles, other title matches, then matches requiring descriptions.
Normalization ignores case, punctuation and repeated whitespace. Prefix matching
is retained for every query word. English stemming remains available in full
search; words discarded by English must also match literally in the title or
description. Downloads, rating and deck ID break relevance ties. Instant search
returns at most ten title matches; full search includes description matches.

## Endgame deck previews

Before deploying the search code that returns `previewFen`, apply
`initdb/36_deck_starting_fen.sql` with `psql -v ON_ERROR_STOP=1 -f`. It stores
the starting position of a deck's first custom-position card on the deck and
stops such cards from contributing to `previewMoves`, which clients replay from
the initial position. Upload endgame decks only after this is live: released app
versions throw on an illegal preview move. Fresh Docker databases apply it
automatically.

## Streak notification worker

Apply `initdb/23_streak_live_activity_notifications.sql` and
`initdb/24_locally_scheduled_live_activities.sql` in order, then run the API
and the durable notification worker as separate processes:

```sh
cabal run App
cabal run StreakNotificationWorker
```

The worker requires `APNS_TEAM_ID`, `APNS_KEY_ID`,
`APNS_PRIVATE_KEY_PATH`, and `APNS_BUNDLE_ID`. Set
`APNS_DEFAULT_ENVIRONMENT` to `sandbox` or `production`; each stored
ActivityKit token's own environment remains authoritative for delivery.

## Notification click rates

Apply `initdb/34_notification_deliveries.sql` before releasing an app version
that reports notifications. The app then sends its planned, shown and clicked
reminders to `PUT /notifications/deliveries`. Read the results with:

```sql
SELECT * FROM notification_click_rates ORDER BY shown DESC;
```

`shown` counts reminders whose time has passed, including those of people who
never reopened the app. It is an estimate, because neither iOS nor Android
tells the app that a reminder was seen: a reminder still counts when the phone
was off or the app had been deleted. `notification_deliveries` holds the single
reminders. On iOS its `installation_id` matches `ios_notification_installations`.

## SQL test coverage

Run the test suite with HPC and require every SQL statement line in `src/` to
be executed:

```sh
./scripts/check_sql_coverage.py
```

The command exits non-zero and prints each uncovered source location, making
it suitable for CI. Pass `--skip-tests` to inspect the newest existing HPC
report without rerunning the suite.

## RevenueCat webhook

Apply `initdb/28_onboarding_telemetry.sql` before releasing new clients. It backs
the secret-authenticated `/onboarding/revenuecat` webhook, which ingests
sanitized RevenueCat billing events.
