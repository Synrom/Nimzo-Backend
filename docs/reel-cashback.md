# Reel cashback

Users who post a reel about Nimzo can claim part of one subscription payment
back: 50% from 2,000 views, 100% from 20,000 views. Payouts are sent by hand
over PayPal, because Apple does not let developers refund App Store purchases.

- `GET /reel-cashback` lists the signed-in user's claims.
- `POST /reel-cashback` takes `reel_url`, `views` and `paypal_email`. It stores
  a `pending` claim and emails the Nimzo mailbox (`MAIL`).

The view count is what the user typed, so check it on the reel before paying.
A user can hold one 50% and one 100% claim. If the 50% claim was already paid,
pay only the difference for the 100% claim; the email says so.

## Settling a claim

```sql
SELECT * FROM reel_cashback_claims WHERE status = 'pending' ORDER BY id;
UPDATE reel_cashback_claims SET status = 'paid' WHERE id = 1;
UPDATE reel_cashback_claims SET status = 'rejected' WHERE id = 1;
```

A rejected claim no longer blocks the user, so they can submit again.
