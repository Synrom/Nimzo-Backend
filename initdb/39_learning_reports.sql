-- Private reporting views only, no public API. Production purchases are linked to
-- the original install, even when renewal payloads contain a different session.
BEGIN;
CREATE OR REPLACE VIEW learning_receipts AS
WITH charges AS (
  SELECT event_id, payload->>'store' AS store,
         coalesce(payload->>'original_transaction_id', payload->>'transaction_id', event_id) AS chain,
         payload->>'type' AS kind,
         CASE WHEN payload->>'type' IN ('INITIAL_PURCHASE','NON_RENEWING_PURCHASE','RENEWAL')
              THEN to_timestamp((payload->>'purchased_at_ms')::double precision/1000)
              ELSE to_timestamp((payload->>'event_timestamp_ms')::double precision/1000) END AS event_at,
         payload->>'install_id' AS install_id, payload->>'onboarding_session_id' AS sid,
         (payload->>'price')::numeric AS usd,
         coalesce((payload->>'takehome_percentage')::numeric,
                  1 - (payload->>'commission_percentage')::numeric - (payload->>'tax_percentage')::numeric) AS fraction
  FROM onboarding_revenuecat_events
  WHERE payload->>'environment'='PRODUCTION'
    AND payload->>'type' IN ('INITIAL_PURCHASE','NON_RENEWING_PURCHASE','RENEWAL','CANCELLATION','REFUND','REFUND_REVERSED')
), starts AS (
  SELECT DISTINCT ON (store,chain) store,chain,install_id,sid,event_at
  FROM charges WHERE kind IN ('INITIAL_PURCHASE','NON_RENEWING_PURCHASE')
  ORDER BY store,chain,event_at,event_id
), owners AS (
  SELECT s.store,s.chain,coalesce(direct.install_id,session_match.install_id) AS owner
  FROM starts s LEFT JOIN learning_installs direct ON direct.install_id=s.install_id
  LEFT JOIN LATERAL (
      SELECT min(install_id) AS install_id FROM learning_installs WHERE session_id=s.sid
      HAVING count(*)=1
  ) session_match ON s.install_id IS NULL
)
SELECT c.event_id,c.store,c.chain,c.kind,o.owner,c.event_at,
       CASE WHEN c.kind='CANCELLATION' THEN least(0,c.usd)
            WHEN c.kind='REFUND' THEN -abs(c.usd)
            WHEN c.kind='REFUND_REVERSED' THEN abs(c.usd)
            ELSE c.usd END AS signed_usd,
       CASE WHEN c.fraction BETWEEN 0 AND 1 THEN c.fraction END AS net_fraction
FROM charges c LEFT JOIN owners o USING(store,chain);

CREATE OR REPLACE VIEW learning_results AS
WITH enrolled AS (
  SELECT i.*, coalesce(min(e.occurred_at) FILTER (
          WHERE e.name='first_open' AND e.occurred_at BETWEEN i.assigned_at-interval '1 day'
            AND i.assigned_at+interval '5 minutes'),i.assigned_at) AS opened
  FROM learning_installs i LEFT JOIN learning_events e ON i.install_id=e.install_id AND e.name='first_open'
  WHERE i.enrolled AND NOT i.test GROUP BY i.install_id
), activity AS (
  SELECT i.install_id,
    (array_agg(e.detail->>'channel' ORDER BY e.occurred_at DESC)
      FILTER(WHERE e.name='source' AND e.detail->>'channel' IS NOT NULL))[1] AS channel,
    count(*) FILTER (WHERE e.name='exposure')>0 AS exposed,
    count(*) FILTER (WHERE e.variant<>i.variant)>0 AS conflicting_arm,
    count(*) FILTER (WHERE e.name='lesson_complete' AND e.occurred_at<i.opened+interval '24 hours')>0 AS completed,
    count(*) FILTER (WHERE e.name='paywall_view')>0 AS paywall,
    count(*) FILTER (WHERE e.name='checkout_open')>0 AS checkout,
    count(*) FILTER (WHERE e.name='attempt' AND e.occurred_at<i.opened+interval '24 hours')>0 AS played,
    count(*) FILTER (WHERE e.name='attempt' AND e.occurred_at>=i.opened+interval '24 hours'
                  AND e.occurred_at<i.opened+interval '168 hours')>0 AS played_again,
    count(*) FILTER (WHERE e.name='attempt' AND e.occurred_at>=i.opened+interval '24 hours'
                  AND e.occurred_at<i.opened+interval '168 hours'
                  AND e.detail->>'correct'='true' AND e.detail->>'assisted'='false')>0 AS unaided,
    count(*) FILTER (WHERE e.name='attempt' AND floor(extract(epoch FROM e.occurred_at-i.opened)/86400)=1)>0 AS d1,
    count(*) FILTER (WHERE e.name='attempt' AND floor(extract(epoch FROM e.occurred_at-i.opened)/86400)=7)>0 AS d7,
    count(*) FILTER (WHERE e.name='attempt' AND floor(extract(epoch FROM e.occurred_at-i.opened)/86400)=14)>0 AS d14
  FROM enrolled i LEFT JOIN learning_events e ON i.install_id=e.install_id AND e.occurred_at BETWEEN i.opened AND now()
  GROUP BY i.install_id
), billing AS (
  SELECT i.install_id,
    count(*) FILTER (WHERE r.kind IN ('INITIAL_PURCHASE','NON_RENEWING_PURCHASE'))>0 AS started,
    count(*) FILTER (WHERE r.kind IN ('INITIAL_PURCHASE','NON_RENEWING_PURCHASE','RENEWAL')
                       AND r.signed_usd>0 AND r.event_at<i.opened+interval '336 hours')>0 AS charged,
    count(*) FILTER (WHERE r.kind='CANCELLATION') AS cancellations,
    count(*) FILTER (WHERE r.signed_usd<0) AS refunds,
    count(*) FILTER (WHERE r.kind='RENEWAL' AND r.signed_usd>0) AS positive_renewal_events,
    sum(r.signed_usd) FILTER (WHERE r.event_at<i.opened+interval '840 hours') AS gross_d35,
    sum(r.signed_usd*r.net_fraction) FILTER (WHERE r.event_at<i.opened+interval '840 hours') AS net_d35,
    count(*) FILTER (WHERE r.event_at<i.opened+interval '840 hours'
      AND (r.signed_usd IS NULL OR (r.signed_usd<>0 AND r.net_fraction IS NULL))) AS missing_amounts
  FROM enrolled i LEFT JOIN learning_receipts r ON i.install_id=r.owner AND r.event_at BETWEEN i.opened AND now()
  GROUP BY i.install_id
)
SELECT i.install_id, i.assigned_at, i.opened, i.platform, i.build, i.variant, i.revision,
       coalesce(a.channel,'unknown') AS channel, a.exposed,a.conflicting_arm,a.completed,a.paywall,a.checkout,
       a.played, a.played AND a.played_again AS repeat_study, a.unaided,a.d1,a.d7,a.d14,
       b.started,b.charged,b.refunds,b.cancellations,b.positive_renewal_events,
       coalesce(b.gross_d35,0) AS gross_d35, coalesce(b.net_d35,0) AS net_d35,b.missing_amounts
FROM enrolled i JOIN activity a USING(install_id) JOIN billing b USING(install_id);

CREATE OR REPLACE VIEW learning_daily AS
SELECT (opened AT TIME ZONE 'UTC')::date AS cohort,platform,build,variant,revision,
       count(*) AS assigned,count(*) FILTER (WHERE exposed) AS exposed,
       count(*) FILTER (WHERE conflicting_arm) AS conflicting_arm,
       count(*) FILTER (WHERE played) AS played,count(*) FILTER (WHERE completed) AS completed,
       count(*) FILTER (WHERE paywall) AS paywall,count(*) FILTER (WHERE checkout) AS checkout,
       count(*) FILTER (WHERE started) AS started,
       count(*) FILTER (WHERE age_h>=48) AS mature_d1,
       count(*) FILTER (WHERE age_h>=48 AND d1) AS d1,
       count(*) FILTER (WHERE age_h>=168) AS mature_week,
       count(*) FILTER (WHERE age_h>=168 AND repeat_study) AS repeat_week,
       count(*) FILTER (WHERE age_h>=168 AND unaided) AS unaided_week,
       count(*) FILTER (WHERE age_h>=192) AS mature_d7,
       count(*) FILTER (WHERE age_h>=192 AND d7) AS d7,
       count(*) FILTER (WHERE age_h>=336) AS mature_payment,
       count(*) FILTER (WHERE age_h>=336 AND charged) AS paid_by_day14,
       count(*) FILTER (WHERE age_h>=360) AS mature_d14,
       count(*) FILTER (WHERE age_h>=360 AND d14) AS d14,
       sum(refunds) AS refunds,sum(cancellations) AS cancellations,
       sum(positive_renewal_events) AS positive_renewal_events,
       count(*) FILTER (WHERE age_h>=840) AS mature_d35,
       sum(gross_d35) FILTER (WHERE age_h>=840) AS gross_after_refunds_usd_d35,
       CASE WHEN sum(missing_amounts) FILTER (WHERE age_h>=840)=0
            THEN sum(net_d35) FILTER (WHERE age_h>=840) END AS estimated_proceeds_usd_d35
FROM (SELECT *,extract(epoch FROM now()-opened)/3600 AS age_h FROM learning_results) r
GROUP BY 1,2,3,4,5;
COMMIT;
