-- Feedback typed on the app's settings screen has no star rating. The existing
-- CHECK still limits given ratings to 1-5, because it passes for NULL.
ALTER TABLE feedback ALTER COLUMN stars DROP NOT NULL;
