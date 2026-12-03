# Changelog

All notable changes to this project will be documented in this file.

## Unreleased

### 💥 Breaking changes

- Plauna runs on MariaDB only. SQLite support, the web migration from SQLite to MariaDB with its
  maintenance mode, and the database page's card for the old SQLite file are removed. The connection
  comes from `db-config.edn`, and `PLAUNA_DB_*` environment variables now always take precedence over
  it; `PLAUNA_DB_TYPE` is no longer needed, and a configuration that still asks for SQLite stops the
  start with that message. Two migrations run at the next start: V28 drops two indexes that only
  repeated a primary key or a unique index, V29 rewrites participant types stored the upstream way
  (`:sender`) without the colon. The test suite runs against a throwaway MariaDB server
  (`scripts/test-with-mariadb.sh`), in the Docker build as well.
- Model files in the old format (`train-<language>.bin`, category names as labels) and the one-time
  migrations of the upstream preferences are no longer read.

### ✨ Features

- A category can move its e-mails to a holding folder (by default `Temporary`) a chosen number of days
  after they got the category ("Days until the holding folder"). Its days until the trash then count
  from that move, and only the holding folder is cleaned up - for example 3 days in the category's
  folder, then 30 days in `Temporary`, then the trash. Plauna creates a missing holding folder, keeps
  unflagged e-mails of a flagged category, and leaves an e-mail alone that you moved out of the holding
  folder. Each e-mail remembers the holding folder it was moved to, so changing the setting later does
  not strand it; a run stopped mid-move is completed by the next one. A holding folder that is a
  watched folder (such as `INBOX`), looks like the trash, is another category's folder (compared
  without regard to case) or has an unusable name is refused, and so is a connection that would watch
  a holding folder. Saving an e-mail in the holding folder on its page without changing its category
  leaves it there and says so. A batch or folder move no longer pulls an e-mail out of the holding
  folder or the trash that the clean-up moved while the batch ran. Folders Plauna creates are now
  subscribed, so mail programs that list only subscribed folders show them. New columns
  `categories.archive_days`, `categories.archive_folder`, `metadata.archived_at` and
  `metadata.archived_folder` (migration V28 for SQLite, V27 for MariaDB).

### 🔄 Changes

- The e-mail list's date range uses the browser's own date fields ("From" and "Until") instead of the
  flatpickr calendar, which is no longer shipped.
- A dropped IMAP connection is repaired by the periodic health check (every 60 seconds by default),
  which also catches up on the mail missed meanwhile; the extra listener that reconnected a few
  seconds after a drop is removed.
- Toasts appear on every page, also on those that showed none before (login settings, new account,
  statistics, database).

### 🐛 Bug Fixes

- The accounts list no longer passes the stored IMAP passwords into its page template (they were never
  shown, the account page already left them out).
- The result of "Move expired e-mails to the trash now" and the question before a pull-to-refresh
  discards unsaved changes are translated; they were always English.
- The web app manifest names the app and its 512 px icon exists, so installing Plauna on a phone shows
  its name and a sharp icon.
- With at least one OAuth provider, the provider table of an account page left a `<form>` open inside
  the table, so the browser dropped the next form on the page: "Save" of the second provider did
  nothing, and the first "Retry"/"Move" button below the card submitted the wrong form. The forms now
  sit outside the table.
- A text part with a Content-Transfer-Encoding the mail library does not know (`8-bit`, `utf-8`) made
  the whole message unreadable over IMAP, for good; its raw bytes are now read as its text.
- One e-mail with broken RTF (or any other content that cannot be analysed) no longer fails every
  training and scoring run that reaches it; it counts as an e-mail without text features. An e-mail
  deleted while its page was being analysed no longer fails the run either.
- The category folder scan no longer takes back a category cleared or changed in Plauna (without
  moving the e-mail) shortly after Plauna filed the e-mail, and it no longer learns from the trash
  when a category files its e-mails there.
- "Deselect all, then check the wanted values" in a truncated Subject/From/To checklist now always
  shows exactly the checked values, also when more than half are checked or the column was filtered
  already.
- Going back to the e-mail list from another page reloads it instead of restoring hidden filter fields
  that a view button or checklist had changed before leaving.
- Choosing a category that was deleted in another tab is refused before anything moves (it used to
  move the e-mail toward a folder named after no category and then fail with "500"), and the e-mail
  page saves only a real language code, trimmed.
- A category change on the e-mail page and the clearing of the old category's holding-folder or trash
  mark are saved in one transaction.
- Recategorizing an e-mail whose source and target folder are the same no longer records it on another
  account when its own account is offline; that account must really hold it.
- The clean-up's last check before moving an e-mail uses the category's current days, so correcting
  "Days until the trash" during a run stops it for the e-mails still ahead.
- An e-mail without Message-ID got a different stand-in id over IMAP (from its Sender header) than
  from an mbox (its From address) and could be stored twice; IMAP now uses From as well, and an e-mail
  stored under the old id keeps it.
- The e-mail list sorts by Message-ID after the date, so e-mails with the same date can no longer
  appear on two pages (or none) on MariaDB.
- Statistics count the e-mails per year in Plauna's time zone; SQLite counted in UTC and MariaDB in its
  session's zone.
- The SQLite → MariaDB copy repairs rows that point at deleted categories, accounts or providers
  (left over from before SQLite enforced these references) instead of failing on them, fits old body
  rows to MariaDB's columns, and keeps every insert statement below the packet limit.
- SQLite schema migrations run without foreign keys, so a table rebuild can no longer delete or fail
  on the rows that point at the rebuilt table.
- Importing an mbox no longer re-categorizes e-mails Plauna has stored already: a second import of the
  same file used to overwrite every stored category, manual ones included, with the model's guess and
  duplicated the attachment rows.
- Only one mbox import or language re-detection runs at a time. Two of them shared the event bus's
  limiter tokens and could flood and deadlock it until a restart.
- A new message that arrives over IDLE but cannot be saved or categorized (a locked database, a failing
  analyzer) is now listed under "Messages That Could Not Be Read" like a read failure, instead of only
  being logged.
- Recategorizing an e-mail in the web UI creates a missing destination folder, as filing incoming mail
  already did, and a failure on one account no longer stops the other accounts from being tried.
- Saving the MariaDB settings in the UI kept only the connection fields and dropped `:ssl-mode` and
  `:startup-timeout-seconds` from `db-config.edn`; "Test" now uses the configured SSL mode too.
- `PLAUNA_DB_TYPE=MariaDB` (or a string `:type` in `db-config.edn`) silently started on SQLite; the type
  is now read case-insensitively. With MariaDB active, a write after its pool was closed no longer
  falls back to the old SQLite file.
- Saving the Preferences page restarted the training scheduler every time - interrupting a running
  training and possibly starting a catch-up run - although only the training time or time zone matter.
- Concurrent OAuth token refreshes of one account (health check, scans, bulk reads) are serialized and
  a fresh token is reused for a minute: a provider that rotates refresh tokens could otherwise reject
  one of them and Plauna deleted the token, forcing a manual login.
- A redirect target with a tab or line break (`/\t/evil.example`) is refused; browsers strip those
  characters and would have followed it off-site.
- Category names that differ only in case ("Work" and "work") are refused: they share one IMAP folder,
  and MariaDB answered the second with an error page.
- Training reads the e-mails in a stable order, so paging cannot skip or repeat e-mails.
- A database error while resolving a predicted category no longer loses an e-mail being imported.
- The connection delete dialog was titled "Delete Category".
- The dialog for an e-mail missing on the mail server was the only German text in the English UI
  ("E-Mail konnte nicht gefunden werden …", "Ja"/"Nein"); it is English now.
- The language re-detection wrote back the whole metadata row it had read earlier, so a category
  changed meanwhile was reverted. It now writes only the language. It also got a button under
  "Admin" → "Languages"; before, it was only reachable as a bare POST.
- Text parts without a character set (or declaring US-ASCII) lost their umlauts, over IMAP and in mbox
  imports. They are now read as UTF-8 when valid, else as Windows-1252; sloppy declarations such as
  `charset="\UTF-8"` are understood too.
- E-mails read over IMAP stored the envelope's `Sender` as sender - often a mailing service's bounce
  address - while the mbox import stored `From`. Both paths now store the sender as before (`Sender`,
  else `From`) and additionally every `From` address (participant type `from`). The model gets
  `from-address:`/`from-domain:` features on top of the sender features, so e-mails stored earlier
  keep matching what the model learned and only lack the new features.
- A deleted category's label could win a prediction and leave the e-mail uncategorized while an
  existing category was above the threshold too. Only existing categories compete now.
- When the server lacks MOVE, a copy that succeeded was reported as failed if removing the original
  failed afterwards, and the next attempt copied the e-mail again. A completed copy now counts as moved.
- A message arriving while a connection is (re)established could be processed by IDLE and the back-fill
  at once; the second one is now skipped.
- Two connects of the same account (startup retry, Connect button, OAuth callback) are serialized, so
  they cannot cancel each other's health check and folder scan.
- The clean-up and flag summaries reported every e-mail of an account as failed when only closing a
  folder or the connection failed after the work was done; they now keep the real counts.
- Leaving an e-mail in place reported success even when it is not stored, so nothing was recorded.
- On the e-mail details page, a recategorization whose e-mail is missing on the mail server silently
  changed only Plauna's category. It now changes nothing and says how to update only Plauna, like the
  list's dialog.
- Saving a metadata form without a confidence field answered with an error page; a blank MariaDB port
  in the database form answered "400" instead of using 3306.
- MariaDB rejected a body part whose `Content-Type` is unusually long or contains non-ASCII
  characters, and with it the whole e-mail. The values are now trimmed to fit.
- Body search: on MariaDB a short word or phrase with punctuation (`"Nr. 5"`, `e-mail`) was searched
  without its punctuation and found nothing; on SQLite a quoted search looked for the quote characters.
- An internal event option was lost when the triggering event had no options (`conj` onto `nil`).
- Retention counted from the `Date` header for every e-mail that got its category when it was first
  saved - so an old e-mail dragged into a category folder (or found by parsing an old folder) went to
  the trash on the next run. `categorized_at` is now set on the first save with a category, and a
  re-save with the same category keeps it.
- Training split words only at ASCII spaces while OpenNLP splits the training file at every Unicode
  space, so a no-break space gave training and prediction different features. Both split alike now;
  the cached training features are recomputed once (version 2).
- Re-fetching an e-mail added its correctly decoded text as a second part instead of replacing the
  wrongly decoded one, which kept being read first. Stale text parts are now replaced, in one
  transaction.
- A crafted `?batch=` value (`../../admin/...`) turned the "Move batch" button into a same-origin POST
  to any route. The button only appears for an existing batch, and the id is URL-encoded.
- E-mail links used standard Base64, whose `/` broke the `/emails/:id` route for some Message-IDs
  (every one with `?` at certain positions, many encoded non-ASCII ids). Links are URL-safe now; old
  links still work.
- A batch move resolved folder names on the IDLE monitor's connection, two server requests per e-mail;
  it uses its own connection and resolves each category once. E-mails already in their category folder
  are reported as such instead of as moved, and a deleted source folder counts as not found.
- A stored e-mail that the user moves back into the monitored folder gets its new location recorded,
  so a later recategorization finds it - only when the recorded folder no longer holds it, so a second
  copy (a list mail also received in Cc, the same mail on two accounts) never takes over the record.
- A category folder scan that failed after its first chunk never set the flags of the e-mails it had
  already learned (they then stayed protected from the trash for good).
- A recategorization no longer creates the category folder on accounts that do not hold the e-mail.
- Deleting or disconnecting a connection while it was still logging in left an invisible monitor
  running; both now wait for the connect.
- Saves made through page scripts ignored error responses and looked successful; they now show the
  server's message. The OAuth provider's "Update" on the new-connection page led to a 404.
- Changing the category of an e-mail deleted from Plauna meanwhile answered with a 500.
- "Stop REPL" without a running REPL answered with a 500; the REPL form's closing tag was misplaced.
- Shutdown waited up to 30 s for a clean-up run, longer than `docker stop` allows, so the rest of the
  teardown never ran; it waits 5 s now. A broken training time in `settings.json` no longer keeps the
  clean-up scheduler from starting.
- The same e-mail twice in one mbox batch added its attachment rows twice.
- The list, the details page and the From filter show the From address where it is stored (else the
  sender); the details page adds "Sent by" when the Sender header differs.
- The connection page counts e-mails that were in their category folder already; the badge no longer
  reads "moved 0 / 5" for a batch that was moved before. A failure to set the flags of a category folder
  scan is reported as a failed scan. A deleted source folder is tried once per batch move.
- Body rows are inserted in packet-sized statements on every path (single save, re-fetch, batch); a cut
  part no longer splits an emoji, and re-fetching a cut part does not rewrite it every time.
- Address features drop every kind of space, so training and prediction agree for odd addresses too.
- A text part larger than MariaDB's `max_allowed_packet` cost the whole e-mail; text is kept up to
  3 M characters per part, and body rows are inserted in packet-sized statements.
- Setting a category and its retention start are one statement now.
- Cancelling a training run (by saving new training times) left its per-language trainers reporting
  into the next run's progress.
- A search by Message-ID treated every hit of the IMAP SEARCH as the e-mail, but servers match
  case-insensitively and by substring: moving, flagging or trashing `<abc@x>` also hit `<ABC@x>` and
  `<xabc@x>`. Every hit is now checked against its exact Message-ID header.
- The clean-up trashed every copy of an e-mail as soon as one copy was still flagged; the copy the user
  unflagged now stays, and the e-mail counts as protected.
- An unreadable `db-config.edn` or an unknown database type (`:mariad`) started Plauna on SQLite. Both
  now stop it with the reason; the file is saved through a temporary file and an atomic move.
- The SQLite → MariaDB copy ran while IMAP, folder parses, moves, training and clean-up kept writing to
  SQLite, so the copy could be inconsistent and later changes went missing. It now starts only while
  nothing writes; right before copying Plauna closes every page but the database page, the login and
  static files, stops the connection retries, schedules and IMAP monitors, makes running parses and
  moves stop and waits for them, and then sends a barrier through the event bus that the database loop
  answers only after everything queued before it is saved (or cancels the copy after two minutes). A
  save that failed - also a single e-mail of a batch that was otherwise saved on retry - is reported
  by the barrier and stops the copy, naming the Message-IDs; a second attempt copies without them. It
  stays paused until the restart. A refused attempt pauses nothing and no longer keeps imports
  blocked.
- Retrying a failed message by UID could process another message after the folder was recreated.
  Failures record the folder's UIDVALIDITY (V25); a retry whose UIDVALIDITY or Message-ID differs drops
  the entry without touching the message.
- A model label was resolved as a category id first and as a name second, so a legacy model's label
  "7" could hit the category with id 7, and a deleted category's id a category named like it. A model
  is now known to have id labels from its manifest (`plauna-label-format`, written by every training)
  or from its file name `train-<language>-<algorithm>.bin` (used only since labels are ids), and is
  then resolved by id only. In an old `train-<language>.bin` a number is never guessed: it stays
  unresolved until the next training; only labels that are no number resolve, as names.
- Training left its input file open on every run; the streams are closed now, also on errors.
- A new language was not offered for training when as many old language preferences were stored as
  languages occur now; missing languages are added by set difference.
- The connection page reloaded itself while a background job ran even after a form had been changed,
  throwing the input away; it now only shows a notice then.
- After the switch to summer time the nightly training was planned an hour late (03:00 instead of
  02:00) on the following days; the time is now joined with each calendar day on its own.
- On MariaDB, an e-mail whose Message-ID contains non-ASCII characters could not be saved: the id
  columns are ASCII. Such ids are now stored as `=?UTF-8?B?…?=` and decoded again for IMAP searches and
  the details page; copying a SQLite database to MariaDB converts them as well. ASCII ids are unchanged.

- Plauna no longer expunges IMAP folders. Closing the monitored folder on disconnect and closing the
  source and target folders of every recategorization used `Folder.close()`, which is `close(true)`:
  every message a mail client had flagged for deletion but not yet expunged was permanently removed
  by Plauna. Folders are now closed without expunging.
- One unreadable new message no longer stops the other new messages of the same IMAP event from being
  processed or leaves the monitored folder without IDLE until the next health check. The message is
  recorded under "Messages That Could Not Be Read" and IDLE is re-armed in any case.
- An IMAP move that fails after the e-mail was saved (a missing target folder, a dropped connection)
  is no longer counted as a read failure: the e-mail keeps its category, is recorded in its current
  folder and belongs to its parse batch. A missing target folder is created on the fly.
- Recategorizing an e-mail from the list on a server without the IMAP MOVE extension failed; it now
  falls back to copy and delete like the incoming-mail path. Servers without UIDPLUS leave the copied
  original flagged as deleted instead of failing the move.
- Unchecking a single sender or recipient in the "From"/"To" checklist hid every e-mail that had no
  participant of that type at all (for example e-mails where you were only in Cc). Excluding now
  hides exactly the e-mails involving the unchecked entries, as the subject filter already did.
- The e-mail list answered with an error page for a malformed date filter or a category filter made
  only of unknown values (which rendered an empty `IN ()`, a syntax error on MariaDB). Unparseable
  dates are ignored and unknown categories match nothing.
- Saving an OAuth provider from the connection page always ended in a "500" (the update itself had
  succeeded); the request now answers 204, and only the known provider columns reach the database.
- Unknown URLs, garbled e-mail ids, an unknown connection operation, "disconnect" on an unregistered
  connection and starting a folder parse on an inactive or missing connection produced error pages;
  they now answer with 404/400 or an alert message. A parse whose folder could not be opened is shown
  as aborted instead of finished with zero counts, and a run whose final counts cannot be stored no
  longer stays "running" forever. The "Start REPL" form redirected to a non-existent page.
- "Categorize Fresh Data" failed with a SQL error when no training language was activated, and always
  processed 20 e-mails regardless of the requested count.
- The SQLite → MariaDB migration skipped the parse runs, parse batch membership, read failures and
  cached training features (every table added since the migration was written). It also loaded each
  table completely into memory and inserted one row per statement; it now streams rows and inserts in
  chunks, falling back to single rows only for a rejected chunk.
- Re-running the language detection for e-mails without a language queued the same e-mails over and
  over (the not-yet-written results were re-read from page one) and duplicated every attachment row of
  those e-mails; it now queues each e-mail once, in the background, and rewrites only the metadata.
- Importing an mbox blocked for good once 300 fragments had been dropped by the parser, because the
  back-pressure tokens of dropped messages were never released. mbox files were also decoded as UTF-8
  before parsing, which mangled 8-bit Latin-1/Windows-1252 bodies; the bytes are now passed through
  unchanged. An upload without a file gave an error page; the import runs in the background and
  reports when the file has been read.
- A language detector failure or a categorizer failure dropped the e-mail from the import entirely;
  such e-mails are now saved without the failed piece of metadata.
- A batch of up to 500 e-mails was lost when MariaDB rejected a single row (a column limit, or the whole
  multi-row INSERT exceeding `max_allowed_packet`); body inserts are now chunked and a rejected batch
  is retried e-mail by e-mail. A crashed database event loop no longer leaves stale subscriptions that
  would stall every producer.
- Training and model file names were parsed as a fixed three-letter language code; language tags of
  other lengths (such as `zh-cn`) now round-trip. A statistics chart no longer shows "Not detected"
  twice when both NULL and "n/a" languages exist.
- A refresh-token lookup for an OAuth connection without a stored token no longer posts a nil token
  and reports a "transient error" at every health check. `get-connection` returns nil for an unknown
  id instead of a record of nils.
- Messages without a Message-ID header could not be stored ("Column 'message_id' cannot be null").
  They now get a stable substitute id derived from date, sender and subject, identical for IMAP and
  mbox, so they are saved once and recognised as stored afterwards.

- A language whose categorized e-mails all belong to one category no longer aborts the whole training
  run with "Training data must contain more than one outcome". The language is skipped and named in
  the result, the other languages are trained, and a failing language is reported the same way.
- Read e-mails whose IMAP ENVELOPE the server delivers in a form the mail library cannot parse
  (typically malformed address headers, reported as "Failed to load IMAP envelope"). Such messages
  failed on every backfill and folder parse; Plauna now rebuilds Message-ID, subject, date and
  participants from the raw header block instead, parsing addresses leniently.

### ⚡ Performance

- The categorization model is deserialized once per model file and cached (reloaded when the file
  changes) instead of being read from disk for every single e-mail.
- Attachments are no longer downloaded from the IMAP server only to be discarded: only text parts
  are fetched, and the transfer encoding is read from the BODYSTRUCTURE instead of one extra header
  fetch per part.
- The body search on SQLite scans the bodies table once per page load and inlines the matching ids
  into the list, count and checklist statements instead of repeating the LIKE scan six times.
- The HTML body is cleaned once for language detection and feature extraction; activated languages
  and categories are cached briefly instead of being queried per e-mail; MariaDB metadata upserts
  are written in multi-row statements; training lines are built with a StringBuilder.
- The "connection not active" banner no longer sends an IMAP NOOP per connection on every page
  render (the state is cached for five seconds), and the start page no longer aggregates the whole
  mailbox by year just to decide where to redirect.
- SQLite gets an index on `headers(subject)` for the Subject checklist.

### 🛡️ Hardening

- Plauna may no longer be shown in a frame of another page (`X-Frame-Options: DENY`,
  `Content-Security-Policy: frame-ancestors 'none'`), against clickjacking.
- The login pause belongs to the client address that made the wrong guesses (IPv6 by its /64), so a
  guessing script can no longer keep the administrator out. All clients together keep a ceiling of
  one checked attempt every five seconds after 20 failures, except browsers that logged in before
  (signed `plauna-device` cookie). Behind the mTLS proxy, `X-Real-IP` names the client, but only on
  requests carrying the proxy secret.
- Logging out is a POST and ends the session on the server: a copy of the cookie is refused afterwards.
  A session without its login time is no longer accepted.
- A connection set to OAuth without a provider no longer writes its stored password into the log.
- `settings.json` (session key, proxy secret) is readable by its owner only.
- The Forgejo workflow pins `actions/checkout` to a commit.
- Every state-changing request a browser sends from another site (`Sec-Fetch-Site`; in older browsers
  `Origin`, else `Referer`) is refused, not only those authenticated by a client certificate: SameSite
  treats every service under the same domain as the same site.
- The session cookie is `Secure` when the request came over HTTPS (directly or per
  `X-Forwarded-Proto`). The README's NGINX example now sets `X-Forwarded-Proto` and `X-Forwarded-Host`.
- The login brake counts an attempt before checking it, so parallel attempts cannot all slip through
  when a pause ends.
- The redirect back to the previous page uses only the `Referer`'s path; a proxy that rewrites `Host`
  or the port no longer breaks it, and another site's `Referer` still cannot lead off-site.
- A page script whose session expired gets `401` and opens the login page, instead of receiving the
  login page as its answer.
- New category names must not contain a dot, which Maildir++ servers use as folder separator.
- A new `PLAUNA_PASSWORD` ends existing sessions at the next start, and removing a certificate from the
  mTLS allowlist ends the sessions it opened.
- The forms that check the current password (password, login name, mTLS) use the login brake.
- A form that keeps a stored secret when its field is blank (IMAP, MariaDB, OAuth client) refuses a
  changed server, port, user, encryption setting or token URL until the secret is entered again, so a
  stolen session cannot send it elsewhere; without a stored secret nothing is asked. Changing where an
  OAuth connection's tokens would go (its server, user, encryption or provider, or the provider's
  token/authorization URL or client ID) deletes the stored tokens instead, so they never reach the new
  target; the next connect asks for a new OAuth login.
- Removing a certificate from `PLAUNA_MTLS_TRUSTED_CERT_SHA256` or `settings.json` ends its sessions at
  the next start (Plauna remembers the last active allowlist).
- The mTLS form checks the password before anything else, so another mistake in the form no longer
  counts as a wrong password.
- Page scripts mark their requests (`X-Plauna-Fetch`), so an expired session answers them with 401 over
  plain HTTP too.
- The SQLite → MariaDB copy only runs into a MariaDB database without e-mails; a second run would have
  brought back everything deleted since the switch.
- New index on `metadata(connection_id, folder)` (V24) for the connection page and the folder scans.
- Requests without a login may not send uploads (multipart, 415) or bodies over 64 KB (413): the login
  page, static files and the OAuth callback are public, and the parameter middleware behind them read
  any body - an upload was even spooled to disk.
- Language codes are checked before they become part of training and model file names; a manual
  language that is not a code is refused.
- The session generation is increased in one locked read-change-write.
- On MariaDB, Plauna warns at startup when the text columns do not use `utf8mb4`.
- Removed the unreachable `/training/new` route and its unused page.

- All dependencies brought up to date, among them Clojure 1.12.6, core.async 1.9.865, telemere 1.4.0,
  next.jdbc 1.4.72, HoneySQL 2.8.85, sqlite-jdbc 3.53.4.0, Flyway 13.11.1, ring 1.15.6 and selmer
  1.13.5. The MariaDB driver moves to 4.0.0 and HikariCP to 7.1.0. Driver 4 switches TLS on by default
  and requires a CA-verified certificate, which fails against a MariaDB without TLS (anything before
  11.4 unless configured); Plauna therefore keeps connecting unencrypted unless `PLAUNA_DB_SSL_MODE`
  (or `:ssl-mode` in `db-config.edn`) asks for TLS.
- Frontend packages updated: Tailwind CSS 4.3.3, daisyUI 5.7.50, Vega 6.4.0, Vega-Lite 6.5.0 and
  Vega-Embed 7.3.0. Pages keep their look: selects stay classic (daisyUI 5.1+ would otherwise size
  them to the selected option in Chromium browsers), the connection and OAuth provider tables keep
  their desktop cell padding, and the e-mail list's pagination buttons keep their rounded corners.
- This includes the updates upstream made for known vulnerabilities: OpenNLP (critical CVEs), the Jetty
  server (pinned to 12.1.14), jsoup, jackson-core and Flyway 13 (with flyway-mysql). Existing SQLite and
  MariaDB databases migrated by Flyway 11 are taken over unchanged.
- IMAP connections get a connect timeout (15 s) and a longer read timeout (30 s instead of 5 s, so a
  slow body fetch no longer counts as a dead connection). STARTTLS is required when selected instead
  of silently falling back to plaintext.
- Wrong login guesses impose a growing pause (attempts inside it are refused with 429 without a
  password check), the login page no longer pre-fills the login name, a wrong login name costs the
  same time as a wrong password, and sessions end when the
  password or login name changes or 30 days after the login. A certificate-authenticated request
  from another site (cross-site request forgery via mTLS) is refused. Request bodies and uploads are
  only parsed after authentication. Redirect targets of the form `/\host` are rejected.
- Category names are validated (no separators, wildcards or control characters).
- Connections that could not be established at startup are retried with a doubling pause (2, 4,
  8 ... minutes, at most an hour); a failing connection no longer prevents the web server from
  starting. A dead IDLE manager is replaced, the
  health check back-fills mail after re-opening a closed folder, tearing down a connection continues
  past a failing step, and a "connect" while a connection is already live closes the old one first.
- Automatic training survives a failure to compute its next run time; a damaged `settings.json` is
  reported with its path instead of a bare parser error.

### ✨ Features

- Pull to refresh in the installed web app: pulling down at the top of a page reloads it. A web app
  added to the home screen has no reload button, and on iOS no native gesture, so a page could not be
  updated without leaving it. In a normal browser tab the browser's own gesture stays in charge.
- "Parse E-mails from Folders" can give the assigned category to e-mails Plauna has stored already
  ("Also assign the category to e-mails Plauna has stored already"). They were always skipped, so a new
  category could not learn from e-mails sorted out by hand before - e.g. old ones in the trash. Such an
  e-mail gets the category like a manual change, its folder is recorded, and it stays in place unless
  "Move" is ticked; flags are set only in the category's own folder.
- Apple Mail flags per category: Plauna marks the e-mails it files in a category with a flag of the
  chosen color (`\Flagged` plus the keywords `$MailFlagBit0`-`2`, as Apple Mail stores it; other
  clients show a plain flag). The flag follows every category change - in the web UI, by the trained
  model, or by moving an e-mail into a category folder in a mail client - and goes away when the
  category is cleared or deleted or loses its color. "Flag existing e-mails" flags what was filed
  before. New column `categories.flag_color`.
- Automatic clean-up per category: a category can move its e-mails to the account's trash folder a
  number of days after they got the category (`categories.retention_days`, counted from
  `metadata.categorized_at`, or the e-mail's date for e-mails categorized on arrival), so an old e-mail
  filed into the category later still stays the full time. Only e-mails in the folder Plauna
  files the category into are affected, never an archive or the sent folder. The run starts ten
  minutes after startup and repeats every six hours, or on demand from "Admin" -> "Categories". An
  e-mail the user moved elsewhere, or - in a flagged category - without a flag, is kept; an account
  that fails does not hold up the others. Plauna never deletes permanently and keeps the e-mail in its
  database as a training example (`metadata.expired_at`); moving a parse batch or folder to category
  folders leaves trashed e-mails in the trash.
- The details page of an e-mail lists the model's five most likely categories with their
  probabilities, also below the categorization threshold. For a categorized e-mail the assigned
  category is shown in bold, so the page also shows how sure the model is about the alternatives.

- Plauna learns from e-mails you move into a category folder in your mail client. Every account's
  category folders are scanned periodically (setting `category-folder-scan-interval`, default 300
  seconds, `0` turns it off) over a short-lived IMAP connection. A stored e-mail found there takes the
  folder's category as an explicit user decision (confidence 100%); an unknown one is saved with that
  category. The scan remembers how far it has read each folder by IMAP UID and UIDVALIDITY (new
  `category_folder_watermarks` table), so it only reads newly arrived messages and catches up on moves
  made while Plauna was down. Inspired by the folder watching of upstream release 2026-09-30.0, but
  without keeping one IMAP connection open per category folder.

- Faster training: the classification features of each e-mail are computed once and cached in the
  new `training_tokens` table (invalidated when an e-mail is re-fetched), the languages train in
  parallel, and the MaxEnt trainers use several processor cores. A new "MaxEnt, L-BFGS" model option
  trains the same model family with the quasi-Newton optimiser in far fewer passes than GIS.

- Allow explicitly selected mTLS client certificates, verified by an NGINX reverse proxy, to bypass
  the web UI password and establish a normal signed Plauna session. The opt-in integration uses a
  SHA-256 certificate-fingerprint allowlist and requires a shared proxy secret so forwarded headers
  cannot be spoofed by a client with direct access to Plauna. The allowlist and write-only proxy
  secret can be managed and activated immediately from the administration UI; environment variables
  remain available as a read-only higher-priority configuration source. Configuration changes
  require the current admin password again. A CA-verified but not-yet-allowed certificate can be
  enrolled from the mTLS settings page without accepting its fingerprint from the browser as input.
- Require a configurable login name in addition to the web UI password. Existing and new
  installations default to `root`; administrators can change the case-sensitive name under Login
  Settings after re-entering the current password.
- Re-scan the e-mails of the last N days: the connection page has a "Re-scan Recent E-mails" box
  (days required, default 7; "Move e-mails after categorization" ticked by default) that re-reads
  the watched folder and processes only the e-mails Plauna does not know yet - for mail that landed
  in the spam folder first and was moved back to the inbox. The "Parse E-mails from Folders" form
  gets the same limit as an optional "Only e-mails of the last N days" field, combinable with the
  batch size. The period is matched against the day the e-mail reached the server (IMAP received
  date, whole calendar days, today included), which a move between folders keeps; the finished
  run's message names the period.
- Parse IMAP folders in batches: the "Parse E-mails from Folders" form has a "Batch size" field
  (default 100) that stops a run after that many newly saved e-mails. Already stored e-mails are
  recognised by their Message-ID alone, skipped without downloading the body again and do not count
  towards the batch, so repeating the same parse continues with the next batch. When a run finishes,
  a message reports how many e-mails were saved, skipped, failed and how many older e-mails remain
  unexamined. Leaving the field blank processes the whole folder as before.
- Review a folder parse run right after it finishes: each run is stored with its counts and the
  e-mails it saved, listed under "Recent Folder Parse Runs" on the connection page (which reloads
  while a run is in progress), and both the finished message and the table link to the E-mails page
  filtered to exactly those e-mails. The batch filter is a removable chip that combines with the
  other filters. Runs interrupted by a restart are marked as aborted.
- Record messages that could not be read during a folder parse or the reconnect catch-up (folder,
  IMAP UID, Message-ID, subject, error, attempts) and list them on the connection page (the most
  recent 200 rows, with exact per-folder counts). A "Retry" re-reads them by UID and presents the
  recovered e-mails as a reviewable batch; entries clear themselves once the message is stored or has
  disappeared from the server, and "Dismiss" removes one by hand. A run gives up after 50 unreadable
  messages in a row - the sign of a lost connection - instead of recording every remaining message,
  and repeated failures of a message whose UID cannot be read are still deduplicated (by sequence
  number). Folder parses prefetch message envelopes in blocks of 100, cutting the per-message round
  trips when re-scanning a mostly known folder.
- Move all categorized e-mails still recorded in a folder into their category folders at once, across
  every parse run: the connection page lists each source folder with its stored e-mails with and
  without a category and offers "Move N to category folders".
- Parse runs distinguish why an e-mail was skipped: saved by an earlier run of the same folder (still
  waiting to be moved) or a duplicate of an e-mail stored from another folder ("elsewhere"). Both the
  run's message and the run table show the breakdown.
- Move a parse batch to its category folders afterwards: a run parsed without "Move e-mails after
  categorization" offers "Move to category folders" on the connection page and on the batch's e-mail
  list. The categorized e-mails of the batch are moved in the background over a single IMAP
  connection, in chunks of 200, and a summary reports how many were moved, not found or left in place
  because they have no category.
- Remember the IMAP account each e-mail was read from (`metadata.connection_id`, back-filled from
  parse runs and, with a single configured account, from that account). Moves and re-fetches try that
  account first instead of guessing from the recipient address; the other active connections remain
  the fallback when it does not hold the message. Adopted from upstream Plauna.
- React to the IMAP server closing the connection right away: a connection listener on the store
  schedules the same reconnect-and-catch-up the periodic health check performs, a few seconds after
  the drop, instead of waiting for the next health-check interval; listener and health check are
  serialized per connection so a drop is never repaired twice at once. Adopted from upstream Plauna.
- The connection page reloads itself while a parse, retry or batch move runs by polling a small
  status endpoint, and never while a form field is being edited.
- Model training runs in the background and shows a live progress page with a progress bar, a
  checklist of every step (prepare, collect, train per language, write, finish) that is ticked off as
  the run advances, the collection count and the per-language MaxEnt iteration, instead of blocking
  the request until the reverse proxy reports a 504 gateway time-out. Manual training, the model switch and the daily
  automatic run share one slot, so only one training runs at a time. A request that finds the slot occupied is
  told so instead of being dropped; the run's result is also shown as a message on the next page load;
  a model switch is validated before it occupies the slot; languages that cannot be trained (a
  single category) do not block the switch but are named in the result.

## [2026-07-10.0] - 2026-07-10

### 🐛 Bug Fixes

- Save each e-mail (and each batch) in a single database transaction. A failure
  mid-save could previously leave a header without its bodies, participants, or
  metadata — and because "already saved" checks only look at the header, such a
  partial e-mail was permanently skipped by every later backfill.
- Actually enforce SQLite foreign keys. The PRAGMA was only applied to one
  temporary connection, so cascades and reference validation never ran for
  normal queries; it is now part of the JDBC URL and applies to every
  connection. Deleting a connection now also removes its OAuth tokens, as the
  schema always intended.
- Deleting a category now clears it from all affected e-mails in the same
  transaction (previously it failed outright under MariaDB and left dangling
  category references under SQLite). Deleting an OAuth provider likewise
  detaches it from connections that referenced it.
- Store one OAuth token row per connection (upsert) instead of appending a new
  row on every authorization and then reading back an arbitrary — often the
  oldest — token. A re-authorization that omits a refresh token keeps the
  stored one.
- Creating a connection with OAuth 2 selected now saves the authentication type
  and provider; previously both were silently dropped and the connection was
  created as basic/unconfigured.
- Deleting a connection now closes its active monitor first. Previously the
  monitor kept running (and accessing the mailbox) while the connection
  vanished from the UI, leaving no way to disconnect it.
- Categories with spaces in their names now train and predict correctly: models
  are trained on category ids instead of names (a name like "Work Projects" was
  silently trained as "Work" and never matched again). Old models keep working
  until the next re-training.
- A failed IMAP login is now reported as an error on the Connections page
  instead of pretending the connection succeeded.
- Fixed the e-mail detail page throwing when updating an uncategorized e-mail
  or selecting "n/a".
- Unchecking a subject in the Subject filter no longer also hides every e-mail
  that has no subject at all.
- The saved OAuth provider is selected again when reopening a connection page;
  previously it rendered unselected and an unrelated edit could wipe it.
- Fixed the provider "Update" button doing nothing in browsers without the
  non-standard global `event` object (e.g. Firefox).
- Success and error toasts redirected to the admin page are shown again instead
  of being silently discarded.
- Preferences are now validated before saving: thresholds must be between 0 and
  1, the health-check interval must be a positive number (a saved 0 used to
  break all new connections), and only known settings and log levels are
  accepted. Invalid input saves nothing.
- E-mails without a detected language no longer break the language
  administration page under MariaDB.
- Fixed a slow leak where every mbox upload or bulk language-detection run left
  behind a permanent internal event subscriber.

## [2026-07-09.0] - 2026-07-09

### 🚀 Features

- Automatically catch up on mail missed while a connection was offline. Live
  monitoring uses IMAP IDLE, which only delivers messages that arrive while
  connected, so a dropped connection or a container restart previously left a
  permanent gap (mail that arrived during the outage never appeared, even after
  reconnecting) until a manual folder parse. Now, whenever a connection is
  (re)established - at startup, on a manual reconnect, or when the periodic
  health check restores a dropped connection - Plauna re-reads the most recent
  messages in the monitored folder and saves/categorizes anything that was
  missed. Already-stored e-mails are skipped, so nothing is duplicated. The
  scan is bounded to the most recent messages; a larger gap is still
  recoverable with the manual folder Parse control.

## [2026-07-08.3] - 2026-07-08

### 🚀 Features

- Each Subject/From/To/Category filter checklist now only lists values still
  reachable given every other active filter (e.g. once a category is picked, the
  From checklist only shows senders who actually have mail in that category),
  matching Excel's own AutoFilter behavior. The per-row category reassignment
  dropdown is unaffected and always offers every category.

### 🐛 Bug Fixes

- Fix long subjects and sender names/addresses overflowing the filter dropdowns:
  widened the popovers and switched to proper CSS ellipsis truncation, with the
  full value still available as a hover tooltip.

## [2026-07-08.2] - 2026-07-08

### 🐛 Bug Fixes

- Fix the "(Select All)" checkbox in a Subject/From/To/Category filter dropdown
  immediately resetting the filter instead of letting you pick specific values:
  it now only toggles the checkboxes and no longer submits by itself.
- Fix HTTP 414 (URI Too Long) still occurring when actually narrowing a
  Subject/From/To filter (e.g. unchecking a couple of senders out of hundreds
  still left most of them checked). Each checklist now always submits
  whichever side - checked or unchecked - is smaller, capping the query
  string at roughly half the list regardless of which few values you're
  including or excluding.

## [2026-07-08.1] - 2026-07-08

### 🐛 Bug Fixes

- Fix HTTP 414 (URI Too Long) when using the Subject/From/To filter checklists on
  a mailbox with many distinct senders or recipients: a fully-checked checklist
  (the default, unfiltered state) no longer submits every individual value.
- Checking or unchecking a box in the Subject/From/To/Category filter dropdowns
  now applies the filter immediately, instead of requiring a scroll down to the
  Apply button.

## [2026-07-08.0] - 2026-07-08

### 🚀 Features

- Add Excel-style checklist filters to the e-mail list's "Subject", "From", and
  "To" column headers, matching the existing "Category" filter: check one or
  more distinct values and click Apply. Each dropdown includes a search box to
  narrow a long list of values, since unlike categories these can number in
  the hundreds.
- The "Search Text" field now matches e-mail body content instead of the
  subject, since Subject filtering moved to its own column header filter.

## [2026-07-07.4] - 2026-07-07

### 🚀 Features

- Add an Excel-style filter to the e-mail list's "Category" column header: click it
  to check one or more categories (plus "n/a" for uncategorized e-mails) and click
  Apply. Every category is checked by default; a "(Select All)" toggle flips them
  all at once, and the selection is preserved across pagination.
- Extend category color-coding to the whole row: each e-mail list row is now tinted
  with its category's color at 20% opacity, in addition to the dropdown's left
  border added previously.

## [2026-07-07.3] - 2026-07-07

### 🚀 Features

- Add color-coding for e-mail categories. Set a category's color with a color picker
  in Admin > Categories; the category dropdown on the e-mail list and on an e-mail's
  details page shows a left-border accent matching the selected category's color.

## [2026-07-07.2] - 2026-07-07

### 🐛 Bug Fixes

- Fix the Subject filter added in 2026-07-07.1: it rendered full-width inside the
  table header, which distorted the column widths and hid other columns. Removed it
  and restored the normal-sized "Search Text" field in the filter card instead.

## [2026-07-07.1] - 2026-07-07

### 🚀 Features

- Add a calendar date-range picker for the e-mail list's date filter, replacing the
  two separate "Date From"/"Date To" boxes. Vendored locally rather than loaded from
  a CDN, so it keeps working without internet access.
- Add a "Subject" filter directly in the e-mail list's header row, and a new "From"
  filter that matches a sender's name or address.
- Make the e-mail list's page size a free-form field (previously a fixed 10/20/30
  dropdown), moved to the bottom of the list.

### 🐛 Bug Fixes

- Fix a crash (500) when using the new "From" filter: the pagination count query
  rewrote SQL text with a regex that also matched the filter's own subquery,
  producing an unfillable placeholder.
- Escape `%` and `_` in Subject/From search text so they match literally instead of
  acting as SQL LIKE wildcards.
- Match e-mails whose sender participant type was stored as the legacy `:sender`
  spelling (with the leading colon), not just `sender`.
- Skip loading full e-mail body content for the list view, which never renders it -
  relevant now that the page size can go as high as 500.

## [2026-07-07.0] - 2026-07-07

### 🐛 Bug Fixes

- Fix the IMAP message listener being recreated (instead of reused) on every
  monitoring restart. Since `stop-monitoring` only ever removed the listener
  stored on the connection, each restart (e.g. after moving an email into the
  monitored folder) left the old listener attached and added a new one, so
  incoming emails were processed once per stacked listener.
- Restart the periodic health check after a category move that pauses and
  resumes monitoring on the connection's own folder. It was being cancelled
  but never rescheduled, so the connection silently lost automatic reconnect
  after the first such move.
- Fix connections read from the config file on first boot never actually
  connecting: the code looked up the freshly generated connection id in the
  wrong map, always got `nil`, and only succeeded on the next restart once the
  connection existed in the database.
- Fix "Categorize Fresh Data" always clearing the category (and never setting
  one) because it read a `:sanitized-content` field that only exists on
  emails prepared for display, not on raw body parts from the database.
- Fix a broken redirect URL after deleting an auth provider (the status code
  ended up appended inside the URL string instead of being passed to the
  redirect).
- Close the output stream used to write a freshly trained language model
  instead of leaking the file descriptor.
- Fix a rate limiter that could freeze the whole event pipeline (e.g. on a
  second mbox upload) if an earlier upload or "detect languages" run left its
  limiter's token bucket abandoned and blocked on.

## [2026-06-28.3] - 2026-06-28

### 🐛 Bug Fixes

- Fix IMAP IDLE monitoring for SSL connections, which broke with "Folder is not using
  SocketChannels" during health checks. SSL is enabled via mail.imap.ssl.enable on the
  "imap" store; switching SSL configs to the "imaps" store (in 2026-06-28.0) moved
  property resolution to the mail.imaps.* prefix, so mail.imap.usesocketchannels no
  longer applied and IdleManager could not watch the folder.

## [2026-06-28.2] - 2026-06-28

### 🚀 Features

- Add a "Re-fetch from server" button on the e-mail details page. It re-reads the
  message from the IMAP server by Message-ID and fills in data that could not be
  extracted earlier (body parts, and the language when it was never detected),
  without clobbering content or a language the user set manually.

## [2026-06-28.1] - 2026-06-28

### 🐛 Bug Fixes

- IMAP emails with a non-text attachment (e.g. a PDF) were stored with no body parts
  ("Email has no parseable text content"). JavaMail returns an attachment's content as
  an InputStream; storing it broke the body insert on MariaDB (the header was saved
  first, so the email survived without any body). Attachment content is now dropped at
  parse time, matching the mbox parser and the documented "attachments are not stored"
  behaviour, so the text parts are saved.
- Live IMAP parsing no longer fails for a text part with no charset parameter (e.g.
  "Content-Type: text/plain"); the charset helper falls back instead of throwing an NPE.

## [2026-06-28.0] - 2026-06-28

### 🔒 Security

- Bind the in-app nREPL to localhost instead of all network interfaces
- Persist the session cookie key and set HttpOnly + SameSite=Lax (mitigates CSRF)
- Reject off-site redirect targets from redirect-url/Referer (open redirect)
- Return 400/500 with a generic message instead of leaking stack traces on bad input

### 🐛 Bug Fixes

- IMAP connections always used plaintext instead of SSL
- BCC recipients were stored with the CC type
- Message rate limiter could busy-spin after the main channel closed
- OAuth refresh token was deleted on transient network errors; add HTTP timeouts
- Add graceful shutdown of IMAP connections, server and watchdog on SIGTERM
- Language detection picked an arbitrary candidate instead of the best match, and crashed on hyphenated codes (e.g. zh-cn)
- Categorizing an email with empty content no longer kills the process
- Guard against nil MIME types and nil content while parsing emails
- Plain-text bodies are no longer mangled by HTML stripping
- Decode message bodies as UTF-8 deterministically
- Empty mbox files no longer emit a spurious empty email
- IMAP moves restore monitoring even on failure; health-check tasks no longer leak; only the moved message is expunged

### ⚡ Performance

- Batch-load email listing data, eliminating per-row N+1 queries
- Run IMAP health checks on a thread pool so one slow connection cannot stall the others
- Index metadata(language) and metadata(category)
- Fix a MariaDB pagination crash on the first page (negative OFFSET)
- Use a column-preserving upsert for the SQLite metadata batch (was INSERT OR REPLACE)

### 🚜 Refactor

- Remove the unused specs namespace and clear migration reflection warnings

## [2026-03-18.0] - 2026-03-18

### 🚀 Features

- Add search functionality to the email list

### 🐛 Bug Fixes

- Server error due to changes in pagination structure
- Creating categories and moving emails fail
- *(client)* Empty folder name not recognized as default folder name
- Empty strings are treated as nil in default folder names
- Non latin texts are not normalized correctly

### 🚜 Refactor

- Logic for moving emails
- Simplify logic for incoming emails and add tests

### ⚙️ Miscellaneous Tasks

- Update dependencies and docker images

## [2026-01-18.0] - 2026-01-18

### 🚀 Features

- IMAP connections are managed in the ui instead of the config file
- Use environment variables for configuration
- Add oauth2 authentication for imap

### 🐛 Bug Fixes

- Imap parsing, add new connection, statistics page
- Client deletes access token after a non-200 response from the oauth server
- Parsing emails from IMAP folders now handles all emails
- Moving an email does not go through all connections if the connection id can be guessed
- Client falls back to INBOX if the folder to monitor is empty in the config
- *(client)* Monitored folder falls back to "Inbox" when no name is provided

### ⚙️ Miscellaneous Tasks

- *(ui)* Clean up statistics page

## [2025-09-06.0] - 2025-09-06

### 🚀 Features

- Toggle the repl on/off over the ui

### 🐛 Bug Fixes

- Imap client now properly idles and handles dead connections
- Closed folder when moving emails causes emails to get stuck in the inbox
- Text normalizer removes extra whitespaces and special characters from texts properly

## [2025-07-29.0] - 2025-07-29

### 🚀 Features

- Visiting root path on server redirects to /emails if there are e-mails to show
- Add delete functionality for e-mails in the db

### 🐛 Bug Fixes

- Creating categories without any IMAP connections returns 500
- Broken reconnection logic in the IMAP client
- [**breaking**] Email url uses base64 encoding instead of urlescaping

### 📚 Documentation

- Add screenshots from new design to docs and improve

### ⚙️ Miscellaneous Tasks

- Update dependencies for security reasons
- Update ring dependencies

## [2025-05-26.0] - 2025-05-26

### 🚀 Features

- Use IMAP copy and delete when move is not available
- Move e-mail when its category is changed by user
- *(ui)* Make ui better and mobile friendly
- *(ui)* Add the new plauna logo

### 🐛 Bug Fixes

- Change text sanitization for cleaner training texts
- Adjust text sanitization for cleaner training texts
- Moving emails no longer triggers a search through the whole folder
- *(imap client)* Wrong method call during reconnection
- Faulty partial update of connection data on reconnect
- Setting category to n/a now moves messages back to Inbox
- *(ui)* Toast messages cannot be closed anymore

### ⚙️ Miscellaneous Tasks

- Add flow-storm for better debugging experience
- Update ring dependencies

## [2025-03-22.0] - 2025-03-22

### 🚀 Features

- Health check interval for IMAP client watcher is configurable
- Show sanitized text next to the original on the email details page
- *(ui)* Add pie charts to statistics pages for better data overview
- Add optional config parameters for the email client

### 🐛 Bug Fixes

- Choose correct text content to train on when text attachments present
- Evict preferences cache after updating a value
- Throw an exception if no config file can be found during startup

### 📚 Documentation

- Fix the link to the Docker image in README
- Add 'features' and 'screenshots' subsections

### 🎨 Styling

- Remove the delete buttons from admin ui

### ⚙️ Miscellaneous Tasks

- Update JRE 23 Docker image

## [2025-02-23.0] - 2025-02-23

### 🚀 Features

- *(ui)* Remove links to half-baked features

## [2025-02-21.0] - 2025-02-21

### 🚀 Features

- *(ui)* Reorganize e-mail lists and data training
- *(ui)* Clean up and visually improve /emails
- *(ui)* Unify input styles on different pages
- *(ui)* Email details page is styled in the new fashion
- [**breaking**] Remove check for training binaries before starting imap client
- Enrich e-mails parsed from an mbox
- Rename the page "watchers" to "connections"
- Create directories on imap servers upon category creation
- Set log level from ui
- *(ui)* Async operations and errors are shown to the user as toast messages

### 🐛 Bug Fixes

- Message ids are now url encoded in the email list
- Exception when moving emails if they could not be categorized
- Save language metadata in detail view and preferences
- Display category as n/a in email views if note set
- N/a no longer listed as a language in admin
- Event loops restart when they fail
- Change wrong order of functions on main
- Compare categorization threshold with the probability correctly
- Restart all event loops after a failure or restart in messaging
- Add new languages to language preferences with the value false
- Confidence is set properly after categorization
