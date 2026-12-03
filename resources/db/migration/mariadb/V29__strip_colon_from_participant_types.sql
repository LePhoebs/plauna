-- Upstream Plauna stored the participant type with a leading colon (":sender", ":receiver"); Plauna
-- writes it without since June 2026. Re-fetched e-mails can have both rows, so the colon row goes where
-- its plain twin exists, and every other one loses the colon.
DELETE c FROM communications c
  JOIN communications plain
    ON plain.message_id = c.message_id
   AND plain.contact_key = c.contact_key
   AND plain.type = SUBSTRING(c.type, 2)
 WHERE c.type LIKE ':%';

UPDATE communications SET type = SUBSTRING(type, 2) WHERE type LIKE ':%';
