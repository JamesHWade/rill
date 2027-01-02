// What the extension sends to Rill, and what Rill's answers mean. Nothing here
// touches the page or the browser, so the tests can run it in Node.

export const capturePath = "/api/v1/captures";
export const linkPath = "/api/v1/links";

// Rill's address without what a Reader might paste along with it. The token goes
// to this address, so only this computer may be reached without encryption.
export function rillAddress(value) {
  let url;
  try {
    url = new URL(String(value).trim());
  } catch (_error) {
    return null;
  }
  const local = ["localhost", "127.0.0.1"].includes(url.hostname);
  if (url.protocol !== "https:" && !(local && url.protocol === "http:")) return null;
  if (url.username || url.password) return null;
  return url.origin + url.pathname.replace(/\/+$/, "");
}

const withoutHash = url => {
  const clean = new URL(url);
  clean.hash = "";
  return clean;
};
const host = url => url.hostname.replace(/^www\./, "");
const path = url => url.pathname.replace(/\/+$/, "");

// What an address can lose and still name the same page. Anything else might be
// the part that says which article it is.
const tracking = /^(utm_\w+|mc_[ce]id|fbclid|gclid|gbraid|wbraid|dclid|msclkid|igshid)$/i;

// The address without its tracking, when the page gives one. Rill files the page
// by it, so an address for another page would put this text in the wrong story.
// Sites that change pages without loading a new one often leave an old one behind.
export function canonicalAddress(pageUrl, canonical) {
  const page = withoutHash(pageUrl);
  let named;
  try {
    named = withoutHash(new URL(canonical, page));
  } catch (_error) {
    return page.href;
  }
  const samePage = /^https?:$/.test(named.protocol) &&
    host(named) === host(page) &&
    named.port === page.port &&
    path(named) === path(page) &&
    Array.from(named.searchParams).every(([key, value]) =>
      page.searchParams.getAll(key).includes(value)) &&
    Array.from(page.searchParams.keys()).every(key =>
      named.searchParams.has(key) || tracking.test(key));
  return samePage ? named.href : page.href;
}

// Rill refuses a page whose date it can't read, so a doubtful one is left out.
function date(value) {
  const parsed = new Date(value || NaN);
  const written = Number.isNaN(parsed.getTime()) ? "" : parsed.toISOString();
  return /^\d{4}-/.test(written) ? written : null;
}

const short = value => String(value || "").trim().slice(0, 1000) || null;

// `page` is what readPage() found. Trying again sends the same ID, which Rill
// answers with the copy it already has.
export function capturePayload(page, { id, now, version }) {
  const source = withoutHash(page.url).href;
  return {
    capture_id: id,
    source_url: source,
    canonical_url: canonicalAddress(source, page.canonical || source),
    title: short(page.title) || new URL(source).hostname,
    author: short(page.author),
    site: short(page.site),
    published_at: date(page.published),
    markdown: page.markdown,
    captured_at: now.toISOString(),
    producer: "rill-browser-extension",
    producer_version: version,
    metadata: { extractor: "defuddle", words: page.words }
  };
}

// The Reader's next step for each way it can go. `status` is null when nothing
// answered, and `what` is what they were saving.
export function outcome(status, body, address, what = "page") {
  if ((status === 200 || status === 201) && body?.entry_id) {
    return { ok: true, entryId: body.entry_id };
  }
  const settings = message => ({ ok: false, settings: true, message });
  const failed = message => ({ ok: false, message });
  if (status === null) {
    return settings(`Rill isn’t answering at ${address}. Check that it’s running, then try again.`);
  }
  if (status === 401) return settings("Rill didn’t accept the token. Check it in Settings.");
  if (status === 403) return failed("Rill has turned off saving for this account.");
  if (status === 404) {
    return settings(`Rill isn’t accepting ${what}s. Set RILL_CAPTURE_TOKEN where Rill runs and restart it.`);
  }
  if (status === 413) return failed("This page is too long. Rill takes up to 5 MB of text.");
  if (status === 422 && body?.error) return failed(`Rill couldn’t use this ${what}. ${body.error}`);
  if (status >= 500) return failed(`Rill couldn’t save this ${what}. Try again.`);
  return settings(`The answer from ${address} didn’t come from Rill. Check the address in Settings.`);
}

// An empty capture is never saved. Rill checks the token first, so refusing the
// body means that the address and the token are right.
export function connection(status, body, address) {
  if (status === 422 && body?.error) return { ok: true };
  return { ok: false, message: outcome(status, body, address).message };
}

export const storyAddress = (address, entryId) =>
  `${address}/#story=${encodeURIComponent(entryId)}`;
