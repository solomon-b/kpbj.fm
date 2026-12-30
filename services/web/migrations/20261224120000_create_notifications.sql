CREATE TABLE notifications (
  id         BIGSERIAL PRIMARY KEY,
  kind       TEXT NOT NULL,
  payload    JSONB NOT NULL,
  created_at TIMESTAMPTZ NOT NULL DEFAULT now()
);

CREATE TABLE notification_recipients (
  notification_id BIGINT NOT NULL REFERENCES notifications (id) ON DELETE CASCADE,
  user_id         BIGINT NOT NULL REFERENCES users (id) ON DELETE CASCADE,
  closed_at       TIMESTAMPTZ,
  read_at         TIMESTAMPTZ,
  PRIMARY KEY (user_id, notification_id),
  CHECK (read_at IS NULL OR closed_at IS NOT NULL)
);

CREATE INDEX notification_recipients_unread_idx
  ON notification_recipients (user_id)
  WHERE read_at IS NULL;

CREATE INDEX notification_recipients_unclosed_idx
  ON notification_recipients (user_id)
  WHERE closed_at IS NULL;

COMMENT ON TABLE notifications IS
  'One row for each event. The kind is defined in code. The payload holds the data that the renderer needs.';

COMMENT ON TABLE notification_recipients IS
  'One row for each user who gets an event. The row holds the state of the event for that user.';

COMMENT ON COLUMN notification_recipients.closed_at IS
  'The time when the user closed the floating card. NULL while the card is open.';

COMMENT ON COLUMN notification_recipients.read_at IS
  'The time when the user read the event. NULL while the event is unread. A read event is also closed.';
