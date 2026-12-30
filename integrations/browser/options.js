import { rillAddress } from "./capture.js";

const $ = id => document.getElementById(id);

function say(message, error = false) {
  $("status").textContent = message;
  $("status").classList.toggle("is-error", error);
}

const kept = await chrome.storage.local.get({ address: "", token: "" });
$("address").value = kept.address;
$("token").value = kept.token;

$("form").addEventListener("submit", async event => {
  event.preventDefault();
  const address = rillAddress($("address").value);
  const token = $("token").value.trim();
  if (!address) {
    say("Enter an address that starts with https://. On this computer, http://localhost works too.", true);
    $("address").focus();
    return;
  }
  if (!token) {
    say("Enter the capture token.", true);
    $("token").focus();
    return;
  }
  // Chrome only shows its question right after a click, so this comes first.
  const { protocol, hostname } = new URL(address);
  const allowed = await chrome.permissions.request({ origins: [`${protocol}//${hostname}/*`] })
    .catch(() => false);
  if (!allowed) {
    say("Chrome needs your permission to reach Rill. Choose Connect to be asked again.", true);
    return;
  }
  say("Checking…");
  const result = await chrome.runtime.sendMessage({ action: "check", address, token });
  if (!result.ok) {
    say(result.message, true);
    return;
  }
  await chrome.storage.local.set({ address, token });
  $("address").value = address;
  say("Connected. Open a page and choose Save to Rill in the toolbar.");
});
