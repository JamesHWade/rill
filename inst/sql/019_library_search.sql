-- Search matches the start of words without stemming, so results stay
-- predictable for feeds in any language and agree with the in-memory store.
-- Tags, entities, and punctuation separate words, which makes "node.js" and
-- "TCP/IP" two words each, and accents don't matter. PostgreSQL's own parser
-- would keep host names and paths whole and, in some locales, treat a curly
-- quote as a letter.
CREATE FUNCTION rill_search_words(value text, size integer) RETURNS text
LANGUAGE sql IMMUTABLE PARALLEL SAFE
AS $$
  SELECT CASE
    WHEN octet_length(words) = length(words) THEN words
    ELSE translate(
      words, 'àáâãäåçèéêëìíîïñòóôõöøùúûüýÿšžč', 'aaaaaaceeeeiiiinoooooouuuuyyszc'
    )
  END
  FROM (
    SELECT lower(regexp_replace(
      left(coalesce(value, ''), size),
      '<[^>]*>|&[#[:alnum:]]+;|[-./_@:+#%~\\''’‘“”„«»‹›…–—·•¿¡。、，！？：；（）「」『』《》' || chr(160) || ']',
      ' ',
      'g'
    )) AS words
  ) AS separated
$$;

-- A tsvector holds at most 1 MB, so very long text is searchable up to a limit.
ALTER TABLE entries
  ADD COLUMN search_vector tsvector GENERATED ALWAYS AS (
    to_tsvector(
      'simple',
      rill_search_words(title, 2000) || ' ' || rill_search_words(author, 2000)
        || ' ' || rill_search_words(summary, 20000)
        || ' ' || rill_search_words(feed_content, 200000)
    )
  ) STORED;
CREATE INDEX entries_search_idx ON entries USING gin (search_vector);

ALTER TABLE documents
  ADD COLUMN search_vector tsvector GENERATED ALWAYS AS (
    to_tsvector(
      'simple',
      rill_search_words(title, 2000) || ' ' || rill_search_words(author, 2000)
        || ' ' || rill_search_words(site, 2000)
        || ' ' || rill_search_words(markdown, 200000)
    )
  ) STORED;
CREATE INDEX documents_search_idx ON documents USING gin (search_vector);
