-- Apply in autocommit mode (psql -f), not in a transaction. Matches legacy
-- keyset paging and keeps the new starter request independent of deck size.
CREATE INDEX CONCURRENTLY IF NOT EXISTS user_card_views_deck_page_idx
    ON user_card_views (user_deck_id, id);
