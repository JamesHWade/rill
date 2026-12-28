-- When a Reader last said to keep a Feed that Rill suggested archiving.
ALTER TABLE subscriptions ADD COLUMN kept_at timestamptz;
