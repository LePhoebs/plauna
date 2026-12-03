-- headers.message_id is the primary key and metadata.message_id has a UNIQUE index: the extra plain
-- indexes on the same columns only cost disk space and a second copy of the longest key on every write.
DROP INDEX IF EXISTS idx_headers_message_id ON headers;
DROP INDEX IF EXISTS idx_metadata_message_id ON metadata;
