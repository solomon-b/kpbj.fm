-- Email Sends
-- One row for each email send attempt. The rows cover each label and each status.

INSERT INTO email_sends (label, recipient, subject, status, error, finished_at)
VALUES
  ('verification', 'new.listener@example.com', 'Verify your KPBJ email address', 'sent', NULL, now() - INTERVAL '1 hour'),
  ('password-reset', 'host@example.com', 'Reset your KPBJ password', 'skipped', NULL, now() - INTERVAL '3 hours'),
  ('episode-reminder', 'host@example.com', 'Your next KPBJ episode is due', 'sent', NULL, now() - INTERVAL '5 hours'),
  ('order-confirmation', 'buyer@example.com', 'Your KPBJ order is confirmed', 'sent', NULL, now() - INTERVAL '20 hours'),
  ('new-order-notification', 'staff@example.com', 'New KPBJ store order', 'failed', 'ConnectionFailure: Network.Socket.connect: <socket: 12>: does not exist (Connection refused)', now() - INTERVAL '1 day 2 hours'),
  ('host-invitation', 'invited.host@example.com', 'You are invited to host on KPBJ', 'timeout', NULL, now() - INTERVAL '2 days'),
  ('host-assignment', 'host@example.com', 'You are now a host of Sun Valley Sessions', 'sent', NULL, now() - INTERVAL '3 days'),
  ('shipping-confirmation', 'buyer@example.com', 'Your KPBJ order has shipped', 'failed', E'SMTPException: 550 5.1.1 The email account that you tried to reach does not exist.\nPlease check the recipient address and try again.', now() - INTERVAL '4 days'),
  ('verification', 'older.listener@example.com', 'Verify your KPBJ email address', 'sent', NULL, now() - INTERVAL '6 days'),
  ('password-reset', 'staff@example.com', 'Reset your KPBJ password', 'sent', NULL, now() - INTERVAL '8 days'),
  ('episode-reminder', 'host@example.com', 'Your next KPBJ episode is due', 'timeout', NULL, now() - INTERVAL '9 days'),
  ('host-invitation', 'another.host@example.com', 'You are invited to host on KPBJ', 'skipped', NULL, now() - INTERVAL '10 days');
