# Onboarding interaction history, schema 1

Apply `initdb/31_onboarding_interactions.sql` to the application database before deploying the backend and releasing the mobile app. The anonymous mobile endpoint is `POST /onboarding/interactions` (under the existing API base URL). It accepts up to 24 events in one transaction. Duplicate delivery of the same (onboarding_session_id, seq) is harmless. The existing peer limiter applies a 256 KiB body ceiling and 240 requests per minute per connecting peer. Check proxy configuration at rollout because devices behind one proxy can share this allowance. Restrict direct table access to staff who need individual histories and set a retention period before collecting production data.

## Read one session

Bind a sticky mobile onboarding session ID to $1. It can span app launches and guest-to-account navigation. Reinstalls or separate devices can generate additional IDs for one person. Join experiment assignments by session ID and experiment key when analysing variants.

```sql
SELECT seq, to_timestamp(occurred_ms / 1000.0) AS device_time,
       platform, app_version, build, screen, visit, kind, detail
FROM onboarding_interactions
WHERE onboarding_session_id = $1 AND schema_version = 1
ORDER BY seq;
```

Use seq for ordering. Device wall clocks can change and offline batches arrive late. The sequence counter is persisted on the installation. A jump within a session may indicate lost data or intervening events for another session. A missing first or last event can be undetectable. Show “last observed” at the tail. For elapsed foreground time, pause across background/foreground or navigator exit and treat an unobserved relaunch interval as unknown.

| Event | Timeline rendering |
|---|---|
| flow_start, flow_resume | First focus of a mounted onboarding stack, classified by whether the app restored a saved route. Deduplicate starts by session ID. |
| screen | Focus of a route instance. Group by session and visit. A repeated visit ID means refocus. detail.fromVisit identifies the previously focused instance when available. Resolve its screen within the same session. A fresh navigator starts without a source. |
| touch_end | A touch release observed by the onboarding root. Some non-input screens include rounded window-relative x and y from 0 to 100. A release can be a scroll or accompany a semantic action. Never count it as a second button tap. |
| button, choice | detail.control identifies the shared control where available. Generic button/option means the screen did not supply an identifier. Option indices are version-specific. For deck choices index is the remote deck ID. |
| scroll_end, coach_shown, coach_dismiss | Deck-list momentum end stores vertical offset in index (layout points). Paywall review carousel stores its carousel index and may advance automatically. Focused sliding coach overlays emit a shown event with a control ID. Coach dismissal records a press on a dismissible overlay. |
| learn_line_shown | Study screen focused, card and deck available, Learn Line rendered. An overlay may obscure it. |
| screen on OnboardingViewLine | First focus gives the zero-based entry position and length in half-moves. moves is the ordered SAN line when it fits the 2048-character bound and uses supported SAN characters. fen is the starting position (standard initial position when omitted). color is orientation. Later focus events repeat the entry parameters. Keep the last observed board position on refocus. |
| line_step | next or prev attempt and resulting position, including attempts at a boundary. Reconstruct the board by applying that many half-moves to the initial FEN. Compare consecutive positions to detect actual movement. |
| engine_tap, screen on PositionAnalysis | Engine intent includes source visit and position. Destination focus confirms the screen opened and includes opening FEN/orientation. |
| move, move_rejected, board_position | UCI move where supplied, native source or rejection reason, and changed interactive board positions with FEN and history length. Use confirmed board positions for playback, including rollbacks. A legal chess move can still be wrong for the study exercise. |
| download, permission, purchase, complete | Display the recorded outcome. Download includes remote deck ID. Complete marks entry to the paywall access-granted flow. A navigator exit alone can also happen during authentication or remount. |
| background, foreground, exit | App activity transitions and end of the mounted onboarding navigator. Force quit can produce no closing event. |

The history supports a semantic player using recorded outcomes. Keep playback read-only. Match build and platform when interpreting controls or option order. Native OS dialogs, keyboard text, purchase sheets, animation frames, continuous drag paths and live engine evaluations are outside coverage. A touch on an unlabelled control may have no identifiable outcome. Do not infer the contents of a form or search. For a missing position, content snapshot, or event interval, show an unknown state until the next observation.

## Report 1 — Learn Line reach and uptake

For a release cohort, first select session IDs by their **first recorded screen** date and build, then include all their subsequent events through a stated observation cutoff. This avoids dropping late opens across midnight. For a new-start cohort require flow_start, and count sessions observed only via flow_resume separately. This isolates sessions already onboarding at rollout.

The following flags give distinct observed session counts. Calculate opens / observed sessions and opens among exposed sessions / exposed sessions. Also show shown → tapped → opened in order for the strict funnel; use the first qualifying later sequence at each stage. Report missing preceding stages separately. Duplicate exposures and returns to a viewer count once per session.

```sql
WITH flags AS (
  SELECT onboarding_session_id,
    bool_or(kind = 'flow_start') AS started,
    bool_or(kind = 'screen') AS observed,
    bool_or(kind = 'learn_line_shown') AS shown,
    bool_or(kind = 'button' AND detail->>'control' = 'onboarding-downloaded-deck-view-line') AS tapped,
    bool_or(kind = 'screen' AND screen = 'OnboardingViewLine') AS opened
  FROM onboarding_interactions WHERE schema_version = 1
  GROUP BY onboarding_session_id
)
SELECT count(*) FILTER (WHERE observed) AS sessions,
       count(*) FILTER (WHERE shown) AS exposed,
       count(*) FILTER (WHERE tapped) AS tapped,
       count(*) FILTER (WHERE opened) AS opened,
       count(*) FILTER (WHERE shown AND opened) AS exposed_and_opened
FROM flags WHERE started;
```

## Report 2 — How much of the line did they see?

Take the first ViewLine screen row per (session, visit), then the earliest such visit per session for the headline. Use all visits for a repeat-use breakdown. For each visit build the observed position set from the entry position plus every line_step on that visit. Ignore repeated screen rows when returning from the engine. Let S = entry position, L = length, and P = observed position set.

1. Report empty lines (L = 0) and opened-at-end (S = L) separately.
2. For S < L, classify visits as reached the end (L in P), explored without reaching the end (P contains a position other than S), or no movement observed. Retain the furthest position and last observed position separately.
3. For literal full-line coverage, count distinct positions between 0 and L, inclusive. All L + 1 must be observed. Starting in the middle and advancing to the end qualifies for “reached end” even when earlier positions were never visited.
4. Calculate rates over the stated eligible visits. Mark gaps as incomplete observation and avoid labelling an unfinished, last-observed visit as a deliberate abandonment.

This query returns the first observed visit per session and its classification. Apply the same cohort filter as report 1 before aggregating.

```sql
WITH first_open AS (
  SELECT DISTINCT ON (onboarding_session_id)
         onboarding_session_id, visit, seq,
         (detail->>'position')::int AS entry, (detail->>'length')::int AS len
  FROM onboarding_interactions
  WHERE schema_version = 1 AND kind = 'screen' AND screen = 'OnboardingViewLine'
  ORDER BY onboarding_session_id, seq
)
SELECT f.*, p.highest, p.last_seen, p.covered = f.len + 1 AS saw_all_positions,
       CASE WHEN f.len = 0 THEN 'empty'
            WHEN f.entry = f.len THEN 'entered at end'
            WHEN p.highest = f.len THEN 'advanced to end'
            WHEN p.covered > 1 THEN 'explored'
            ELSE 'no movement observed' END AS outcome
FROM first_open f
CROSS JOIN LATERAL (
  SELECT max(pos) AS highest, count(DISTINCT pos) AS covered,
         (array_agg(pos ORDER BY seq DESC))[1] AS last_seen
  FROM (
    SELECT f.seq, f.entry AS pos
    UNION ALL
    SELECT e.seq, (e.detail->>'position')::int
    FROM onboarding_interactions e
    WHERE e.onboarding_session_id = f.onboarding_session_id AND e.visit = f.visit
      AND e.seq > f.seq AND e.kind = 'line_step' AND e.schema_version = 1
  ) steps
) p;
```

## Report 3 — Engine opens and source

Select the first screen row per (session, visit) where screen = 'PositionAnalysis'. Each row confirms one engine visit. Count distinct sessions for overall adoption. Resolve detail.fromVisit against screen rows for that same session; a missing source belongs in an unknown bucket. Split confirmed opens into OnboardingViewLine and OnboardingDownloadedDeckStudy. For ViewLine-to-engine conversion, divide distinct ViewLine visits that sourced an engine visit by distinct ViewLine visits. For a user-level conversion, deduplicate both sides by session. For launch position, use the last engine_tap on that source visit before the engine focus sequence. Keep taps without a destination as a separate diagnostic.

```sql
WITH visits AS (
  SELECT DISTINCT ON (onboarding_session_id, visit)
         onboarding_session_id, visit, screen, detail->>'fromVisit' AS source_visit
  FROM onboarding_interactions
  WHERE kind = 'screen' AND schema_version = 1
  ORDER BY onboarding_session_id, visit, seq
)
SELECT coalesce(source.screen, 'unknown') AS source_screen,
       count(*) AS engine_visits,
       count(DISTINCT engine.onboarding_session_id) AS sessions
FROM visits engine LEFT JOIN visits source
  ON source.onboarding_session_id = engine.onboarding_session_id
 AND source.visit = engine.source_visit
WHERE engine.screen = 'PositionAnalysis'
GROUP BY source.screen;
```

## Delivery and extension

The client collects in memory for up to 1.2 seconds or 24 events before queuing a storage write. Background and navigator exit request a write immediately. A bounded local outbox retains the newest 360 events up to roughly 180 kB of serialized ASCII event data. Uploads run asynchronously with one request in flight, an eight-second timeout, and exponential retry up to five minutes. A later app launch can drain the queue after onboarding. Permanent invalid rows are isolated and skipped. A process kill before persistence, an unresolved session ID, storage failure, prolonged offline use, or a device that never reconnects can leave gaps.

For a new control, emit a stable action ID or numerical option index. For a new asynchronous action, capture its originating visit before awaiting. Add new event kinds and bounded fields to both the frontend recorder and backend parser, and document their units and semantics here. Keep route params, user-entered strings, credentials, store receipts and user-identifying labels out of the envelope. Avoid per-frame or continuous-scroll instrumentation.
