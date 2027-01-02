import assert from "node:assert/strict";
import { test } from "node:test";
import {
  canonicalAddress, capturePayload, connection, outcome, rillAddress, storyAddress
} from "../capture.js";

const address = "https://mac.example.ts.net:8443/rill";

test("an address keeps its path and loses what was pasted along with it", () => {
  assert.equal(rillAddress(` ${address}/?view=saved#story=a `), address);
  assert.equal(rillAddress("http://localhost:4321/"), "http://localhost:4321");
  assert.equal(rillAddress("http://127.0.0.1:4321"), "http://127.0.0.1:4321");
});

test("the token never goes to an address without encryption", () => {
  for (const value of [
    "http://mac.example.ts.net", "http://localhost.example", "ftp://localhost",
    "https://reader:secret@mac.example", "mac.example.ts.net", ""
  ]) assert.equal(rillAddress(value), null, value);
});

test("a canonical address drops tracking and never names another page", () => {
  const page = "https://www.journal.example/tides?id=4&utm_source=mail#notes";
  const clean = "https://www.journal.example/tides?id=4&utm_source=mail";
  assert.equal(canonicalAddress(page, "https://journal.example/tides/?id=4"), "https://journal.example/tides/?id=4");
  for (const other of [
    "https://journal.example/", "https://journal.example/harbor", "https://other.example/tides",
    "https://journal.example/tides?id=5", "https://journal.example/tides", "https://journal.example:8443/tides?id=4",
    "javascript:alert(1)", "https://"
  ]) assert.equal(canonicalAddress(page, other), clean, other);
});

test("articles told apart by their query are never filed as one", () => {
  const shared = "https://journal.example/article";
  for (const own of [`${shared}?id=1`, `${shared}?id=2`, `${shared}?p=7&page=2`]) {
    assert.equal(canonicalAddress(own, shared), own);
  }
  assert.equal(canonicalAddress(`${shared}?fbclid=a&UTM_Medium=b`, shared), shared);
});

const page = {
  url: "https://journal.example/tides#notes",
  canonical: null,
  title: "  The tides ",
  author: "Ines Vale",
  site: "",
  published: "2026-12-20",
  markdown: "The water rose.",
  words: 3
};
const sending = { id: "one", now: new Date("2026-12-30T10:00:00Z"), version: "0.1.0" };

test("a capture carries the page's words and where they came from", () => {
  assert.deepEqual(capturePayload(page, sending), {
    capture_id: "one",
    source_url: "https://journal.example/tides",
    canonical_url: "https://journal.example/tides",
    title: "The tides",
    author: "Ines Vale",
    site: null,
    published_at: "2026-12-20T00:00:00.000Z",
    markdown: "The water rose.",
    captured_at: "2026-12-30T10:00:00.000Z",
    producer: "rill-browser-extension",
    producer_version: "0.1.0",
    metadata: { extractor: "defuddle", words: 3 }
  });
});

test("details that Rill would refuse don't stop the page from being saved", () => {
  const { title, author, published_at: published } = capturePayload(
    { ...page, title: "", author: "a".repeat(2000), published: "last Tuesday" }, sending
  );
  assert.deepEqual([title, author.length, published], ["journal.example", 1000, null]);
  assert.equal(capturePayload({ ...page, published: "+012026-01-01T00:00:00Z" }, sending).published_at, null);
});

test("only an answer that names the story counts as saved", () => {
  for (const status of [200, 201]) {
    assert.deepEqual(outcome(status, { entry_id: "entry:1" }, address), { ok: true, entryId: "entry:1" });
    assert.equal(outcome(status, null, address).ok, false);
  }
});

test("each refusal says what to do, and links to Settings when that's the fix", () => {
  const settings = [null, 0, 401, 404];
  const elsewhere = [403, 413, 422, 500, 503];
  for (const status of [...settings, ...elsewhere]) {
    const result = outcome(status, { error: "Too long." }, address);
    assert.equal(result.ok, false);
    assert.ok(result.message, `${status} has a message`);
    assert.equal(Boolean(result.settings), settings.includes(status), `${status}`);
  }
  assert.match(outcome(422, { error: "`title` is too long." }, address).message, /`title` is too long\.$/);
});

test("a refused link isn't called a page", () => {
  for (const status of [404, 422, 500]) {
    const { message } = outcome(status, { error: "`url` is private." }, address, "link");
    assert.match(message, /link/);
    assert.doesNotMatch(message, /page/);
  }
});

test("Rill refusing an empty capture means the address and token work", () => {
  assert.deepEqual(connection(422, { error: "`markdown` is required." }, address), { ok: true });
  for (const status of [null, 200, 401, 404, 422]) {
    const result = connection(status, null, address);
    assert.equal(result.ok, false);
    assert.ok(result.message);
  }
});

test("a story opens under Rill's own path", () => {
  assert.equal(storyAddress(address, "entry:a/b"), `${address}/#story=entry%3Aa%2Fb`);
});
