-- A category can move its e-mails to a holding folder (archive_folder, blank: "Temporary") a number of
-- days after they got the category (archive_days). The retention then counts from that move and only
-- cleans up the holding folder. archived_at records when Plauna moved an e-mail there and
-- archived_folder where to (only meaningful while archived_at is set): the trash takes the e-mail
-- from that folder only, even after the category's holding folder was changed.
ALTER TABLE categories ADD COLUMN archive_days INTEGER;
ALTER TABLE categories ADD COLUMN archive_folder TEXT;
ALTER TABLE metadata ADD COLUMN archived_at INTEGER;
ALTER TABLE metadata ADD COLUMN archived_folder TEXT;
