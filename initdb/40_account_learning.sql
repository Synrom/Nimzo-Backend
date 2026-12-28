BEGIN;

-- Only account creation attaches an assignment. Existing accounts stay in A.
ALTER TABLE users ADD COLUMN IF NOT EXISTS learning_install_id varchar(128)
    REFERENCES learning_installs(install_id) ON DELETE SET NULL;

-- A lost HTTP response or a replay of an offline completion must not award XP twice.
CREATE TABLE IF NOT EXISTS lesson_completions (
    username varchar(250) NOT NULL REFERENCES users(username) ON DELETE CASCADE,
    lesson_id varchar(128) NOT NULL,
    completed_at timestamptz NOT NULL DEFAULT now(),
    PRIMARY KEY (username, lesson_id)
);

COMMIT;
