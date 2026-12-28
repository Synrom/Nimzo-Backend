# Learn and access rollout

The API lives alongside the existing routes. Older apps retain the existing onboarding, experiment, public catalog, sync and subscription APIs. The new client falls back to the classic experience when the API is absent at first launch. The new starter binding restricts a single installation to one public deck via the new endpoint. It is not an authorization boundary around the old public catalog.

## Deployment

1. Back up and check the existing schema against master. In particular verify that migrations through 33 and 36 have been applied (36 adds starting FEN). The deployed feature/library-feed branch may predate 36. Migrations are applied by filename on existing databases, not automatically by restarting the app.
2. Apply 37, 38, 39 and 40 in order with the deployment role in the standard public schema. Use psql autocommit for 37. It creates an index concurrently. Check index validity after an interrupted build. For a clean bootstrap, 27 also uses concurrent indexes and now schema-qualifies the nested normalization call on recent PostgreSQL versions.

```sh
for file in initdb/37_deck_paging.sql initdb/38_learning.sql initdb/39_learning_reports.sql initdb/40_account_learning.sql; do
  psql "$DB_URL" -X -v ON_ERROR_STOP=1 -f "$file" || exit 1
done
```

3. Deploy the backend before distributing v2. Keep the existing RevenueCat webhook. No additional secret is required. Ensure the API proxy passes POST /learning/bootstrap, /learning/events, /learning/starter and authenticated /learning/complete/:lesson. Forward X-Learning-Install on registration and social sign-in. Confirm the first live webhook has a usable install or onboarding session attribute.
4. On a disposable test database run `psql "$TEST_DATABASE_URL" -X -f scripts/learning_smoke.sql`. The test temporarily changes configuration in a transaction that rolls back. Use the frontend debug selector for device tests. Never mark real customers as test users.

Existing deployments through 39 only need `initdb/40_account_learning.sql`. Apply it before deploying the API. The new column starts empty so all pre-rollout users receive A. Only new accounts can attach an enrolled assignment. Password and social logins restore the saved assignment. Each completed paid lesson submits one receipt with the number of distinct decisions played (one to six). Receipts and XP updates commit together. Branch mastery remains local.

## Assignment

New eligible installs enter at 10% by default. Remaining installs stay on A outside the experiment. The 10% enrolled are split equally between A classic + gate, B classic + starter, C incremental + gate and D incremental + starter. Debug installations request test assignments and are excluded from learning_results. The server remembers the first assignment per install, including test assignments. Start a fresh install for each device test. Do not reuse a real installation for QA.

Inspect configuration and counts before ramping. The next commands are separate operational choices. Only apply one when appropriate.

```sql
SELECT * FROM learning_config;
SELECT enrolled, test, platform, variant, count(*) FROM learning_installs GROUP BY 1,2,3,4;
-- Ramp new installs to 50%, then later 100%. Set 0 to stop enrollment only.
UPDATE learning_config SET enrollment_percent=50, revision=revision+1;
-- Optional endgame pilot in starter home.
UPDATE learning_config SET endgames=true, revision=revision+1;
-- Optional override. NULL restores assigned behavior. Changes contaminate active comparisons.
UPDATE learning_config SET incremental_override=false, free_override=NULL, revision=revision+1;
-- Emergency fallback. Existing local starter rights survive.
UPDATE learning_config SET rollback=true, enrollment_percent=0, revision=revision+1;
-- Resume defaults after review.
UPDATE learning_config SET rollback=false, enrollment_percent=10, incremental_override=NULL,
 free_override=NULL, endgames=false, revision=revision+1;
```

For custom weights update all four rows in experiment_variants where experiment_key='learn_access_v1' in one transaction and increment learning_config.revision. Keep each weight nonnegative and the sum positive. Min builds and starts_at only control new entrants. Cohort revision is the assignment revision. Record rollout changes separately. Restrict reporting views to operators. Device events are untrusted and must never grant purchase access.

## Measurement

Run these psql exports from a private directory. No account identifiers are exported.

```sql
\copy (SELECT * FROM learning_daily ORDER BY cohort,platform,variant) TO 'learning_daily.csv' CSV HEADER
\copy (SELECT platform,variant,channel,count(*) AS assigned,count(*) FILTER(WHERE now()-opened>=interval '168 hours') AS mature_week,count(*) FILTER(WHERE now()-opened>=interval '168 hours' AND repeat_study) AS repeat_week,count(*) FILTER(WHERE now()-opened>=interval '336 hours') AS mature_payment,count(*) FILTER(WHERE now()-opened>=interval '336 hours' AND charged) AS paid_by_day14 FROM learning_results GROUP BY 1,2,3) TO 'learning_channels.csv' CSV HEADER
SELECT store,kind,count(*) FROM learning_receipts WHERE owner IS NULL AND event_at >= (SELECT starts_at FROM learning_config) GROUP BY 1,2;
```

Sum counts before dividing. Compare C+D vs A+B for lessons and B+D vs A+C for access, checking each cell and platform. Use repeat_week / mature_week and paid_by_day14 / mature_payment. Attempt means a submitted user move, not screen time. D35 proceeds are estimates in USD and remain blank when required fee fields are unavailable. Compare with store payouts. Receipts without a match can include older clients. Keep an export of configuration changes and check conflicting_arm, missing builds and unknown source. Exclude days affected by outages or overrides from clean exposure analyses and report the full assigned cohort alongside them.

## Eligibility and operations

The v2 client offers an optional analytics switch, initially off in production. The 10% ramp applies to consenting new installs. Declining uses classic onboarding. Opting out later stops queued learning uploads and keeps the cached lesson and starter available. Only installations with a successful bootstrap enter the assigned denominator. Do not mix these conversion rates with store download rates. First open in the report is the enrollment visit, which can occur after the first launch screen. Source is the selected channel. Per-reel links and cross-device learner identity are outside this release.

Use a documented retention period for raw events. A suggested starting point is 90 days, long enough to check D35 outcomes. Run cohort exports before deletion. The views recalculate on read, so old retention metrics lose their underlying evidence when events expire. No production cleanup task is enabled by this branch. Restrict database access and review existing onboarding and RevenueCat data retention separately.

The additional scripts/learning_deck_check.sql fixture tests 10,000 cards, including an out-of-sample feature, restricted access, binding and rollback. It prints the query plan for the candidate lookup. Only run on a disposable migrated database.
