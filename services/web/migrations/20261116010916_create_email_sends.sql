CREATE TABLE email_sends (
  id          BIGSERIAL PRIMARY KEY,
  label       TEXT NOT NULL,
  recipient   TEXT NOT NULL,
  subject     TEXT NOT NULL,
  status      TEXT NOT NULL CHECK (status IN ('sent', 'failed', 'timeout', 'skipped')),
  error       TEXT,
  finished_at TIMESTAMPTZ NOT NULL DEFAULT now()
);

CREATE INDEX email_sends_finished_at_idx ON email_sends (finished_at DESC);

COMMENT ON TABLE email_sends IS
  'One row for each email send attempt. The table is append-only. It holds no email body.';
