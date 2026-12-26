-- Use a disposable database only. Reproduce an exact lookup outside the
-- candidate sample on a large public opening. The fixture is rolled back.
\set ON_ERROR_STOP on
BEGIN;
INSERT INTO users(username,password,salt,email) VALUES('qa-starter','x','x','starter@example.invalid');
INSERT INTO user_deck_views(id,user_id,name,is_public,num_cards_total)
VALUES('starter-d','qa-starter','Test deck',true,0);
INSERT INTO user_card_views(id,user_id,user_deck_id,next_request,moves,title,color,likelihood)
SELECT 'qa-card-'||k,'qa-starter','starter-d',0, 'e4 e5 '||k,'Title','w',k*0.00001
FROM generate_series(1,10000) k;
INSERT INTO decks(id,name,user_deck_id,is_public,author,featured_card_id)
VALUES(99999,'Test','starter-d',true,'qa-starter','qa-card-9999');
ANALYZE user_card_views;
EXPLAIN (ANALYZE, BUFFERS)
SELECT id,moves FROM user_card_views WHERE user_deck_id='starter-d' ORDER BY id LIMIT 16;
DO $$
DECLARE
  pair jsonb;
BEGIN
  UPDATE learning_config SET rollback=false, free_override=NULL;
  PERFORM learning_bootstrap('qa-deck','sid','ios','23',true,true,'D');
  pair := learning_starter('qa-deck',99999);
  ASSERT jsonb_array_length(pair->'cards')=2;
  ASSERT pair->'cards'->0->>'moves'='e4 e5 9999';
  ASSERT learning_starter('qa-deck',123456)=pair;
  PERFORM learning_bootstrap('qa-locked','sid','ios','23',true,true,'C');
  ASSERT learning_starter('qa-locked',99999) IS NULL;
  UPDATE learning_config SET rollback=true;
  ASSERT learning_starter('qa-deck',NULL)=pair;
END $$;
ROLLBACK;
