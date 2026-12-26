-- Run only on a disposable test DB after migrations. All rows roll back.
\set ON_ERROR_STOP on
BEGIN;
UPDATE learning_config SET enrollment_percent=100, rollback=false, starts_at=now(),
    min_ios=0, min_android=0, free_override=NULL, incremental_override=NULL;
DO $$
DECLARE
  arm text;
  v jsonb;
  rec record;
BEGIN
  FOREACH arm IN ARRAY ARRAY['A','B','C','D'] LOOP
    v := learning_bootstrap('smoke-'||arm,'qa','ios','30',true,true,arm);
    ASSERT v->>'variant'=arm;
    ASSERT (v->>'incremental')::boolean=(arm IN ('C','D'));
    ASSERT (v->>'free_starter')::boolean=(arm IN ('B','D'));
    ASSERT NOT EXISTS(SELECT 1 FROM learning_results WHERE install_id='smoke-'||arm);
    ASSERT learning_bootstrap('smoke-'||arm,'other','ios','31',true,true,'B')->>'variant'=arm;
  END LOOP;
  ASSERT NOT (learning_bootstrap('smoke-old','existing','android','26',false,false,NULL)->>'active')::boolean;
  v := learning_bootstrap('smoke-real','fresh','android','26',true,false,NULL);
  ASSERT (v->>'active')::boolean;
  UPDATE learning_installs SET assigned_at=now()-interval '40 days' WHERE install_id='smoke-real';
  INSERT INTO learning_events(install_id,event_id,session_id,platform,build,variant,name,occurred_at,detail)
    SELECT 'smoke-real','event-'||n,'fresh','android','26',v->>'variant','attempt',
      now()-interval '40 days'+n*interval '1 hour','{"correct":true,"assisted":false}'::jsonb
    FROM unnest(ARRAY[1,25]) n;
  INSERT INTO onboarding_revenuecat_events(event_id,payload)
    SELECT 'smoke-'||k, jsonb_build_object('id','smoke-'||k,'type',k,'store','PLAY_STORE',
      'original_transaction_id','smoke-transaction','install_id','smoke-real','price',amount,
      'environment','PRODUCTION','takehome_percentage',0.85,
      'purchased_at_ms',extract(epoch FROM now()-n*interval '1 day')*1000)
    FROM (VALUES('INITIAL_PURCHASE',0,39),('RENEWAL',10,36)) t(k,amount,n);
  SELECT * INTO STRICT rec FROM learning_results WHERE install_id='smoke-real';
  ASSERT rec.repeat_study AND rec.d1 AND rec.started AND rec.charged AND rec.net_d35=8.5;
  -- An old restored purchase and a sandbox start are never new paid installs.
  PERFORM learning_bootstrap('smoke-restore','restore','ios','30',true,false,NULL);
  UPDATE learning_installs SET assigned_at=now()-interval '40 days' WHERE install_id='smoke-restore';
  INSERT INTO onboarding_revenuecat_events(event_id,payload)
    SELECT 'qa-'||k, jsonb_build_object('store','APP_STORE','type','INITIAL_PURCHASE',
      'original_transaction_id',k,'install_id','smoke-restore','price',7,
      'environment',env,'purchased_at_ms',extract(epoch FROM now()-n*interval '1 day')*1000)
    FROM (VALUES ('old', 'PRODUCTION', 50),('sandbox', 'SANDBOX', 38)) t(k,env,n);
  SELECT * INTO STRICT rec FROM learning_results WHERE install_id='smoke-restore';
  ASSERT NOT rec.charged AND NOT rec.started;

  -- Follow the original transaction even after a change of install.
  INSERT INTO onboarding_revenuecat_events(event_id,payload)
    SELECT 'qa-'||k, jsonb_build_object('store','PLAY_STORE','type',k,
      'original_transaction_id','smoke-transaction','install_id','smoke-restore',
      'price',amount,'environment','PRODUCTION','takehome_percentage',0.85,
      'event_timestamp_ms',extract(epoch FROM now()-n*interval '1 day')*1000)
    FROM (VALUES ('CANCELLATION',0,35), ('REFUND',10,34)) t(k,amount,n);
  SELECT * INTO STRICT rec FROM learning_results WHERE install_id='smoke-real';
  ASSERT rec.charged AND rec.cancellations=1 AND rec.refunds=1 AND rec.net_d35=0;
  SELECT * INTO STRICT rec FROM learning_results WHERE install_id='smoke-restore';
  ASSERT rec.refunds=0 AND rec.cancellations=0;
  UPDATE learning_config SET rollback=true;
  v := learning_bootstrap('smoke-D','new','ios','30',true,true,'D');
  ASSERT NOT (v->>'active')::boolean AND NOT (v->>'incremental')::boolean;
END $$;
ROLLBACK;
