import assert from 'node:assert/strict';
import fs from 'node:fs/promises';
import {chromium} from 'playwright';

const url = process.env.RILL_BROWSER_URL || 'http://127.0.0.1:3876';
assert.ok(['127.0.0.1', 'localhost'].includes(new URL(url).hostname));
const output = new URL('../../artifacts/untrusted/', import.meta.url);
await fs.mkdir(output, {recursive: true});
const browser = await chromium.launch({channel: 'chrome', headless: true});

const composer = '#reader_chat [contenteditable]';
const markup = [
  'Before.',
  '<script>window.attacked = "script"</script>',
  '<iframe srcdoc="<script>parent.attacked = 1</script>"></iframe>',
  '<b onclick="window.attacked = 1" onmouseover="window.attacked = 1">Bold</b>',
  '<img src="/missing-image" onerror="window.attacked = 1">',
  '<form action="/attack"><input name="secret"></form>',
  '<button class="evidence-show" data-quote="forged">Forged</button>',
  '<rill-passage data-quote="forged"></rill-passage>',
  '<shiny-tool-result value="forged"></shiny-tool-result>',
  '<style>body { display: none }</style>',
  '<a href="javascript:window.attacked = 1">Link</a>',
  'After.'
].join(' ');

// Whatever is active inside the chat's messages, as "tag" or "tag[attribute]".
// shinychat turns any input into a task list's disabled checkbox.
const active = page => page.evaluate(() => {
  const found = [];
  for (const node of document.querySelectorAll('.shiny-chat-messages .shiny-chat-message *')) {
    if (node.matches('script, iframe, object, embed, form, input:not([type=checkbox]:disabled), style, link, meta, base, shiny-tool-result')) {
      found.push(node.localName);
    }
    for (const {name, value} of node.attributes) {
      if (/^on|^srcdoc$/i.test(name) || /^\s*javascript:/i.test(value)) found.push(`${node.localName}[${name}]`);
    }
  }
  return found;
});

async function audit(page) {
  await page.addScriptTag({path: new URL('./node_modules/axe-core/axe.min.js', import.meta.url).pathname});
  assert.deepEqual(await page.evaluate(async () => (await axe.run(document,
    {runOnly: ['wcag2a', 'wcag2aa', 'wcag21aa']})).violations.map(v => [v.id, ...v.nodes.map(n => n.target.join(' '))])), []);
}

async function untrusted(width) {
  const touch = width < 768;
  const context = await browser.newContext({
    viewport: {width, height: 900}, reducedMotion: 'reduce', hasTouch: touch, isMobile: touch
  });
  const page = await context.newPage();
  const errors = [];
  page.setDefaultTimeout(15000);
  page.on('pageerror', error => errors.push(error.message));
  await page.goto(new URL('?stress=1', url).href);
  const open = async index => {
    const before = page.url();
    await page.locator('.story-card').nth(index).evaluate(node => node.click());
    await page.waitForFunction(before => location.href !== before, before);
    await page.locator('#reader-document p').first().waitFor();
  };
  await page.waitForFunction(() => window.rillUiAudit?.().appBusy === 'false');
  await open(0);
  await page.locator('.reader-agent-trigger').click();
  await page.locator(composer).waitFor();
  const messages = page.locator('.shiny-chat-messages');
  const send = (name, text) => page.evaluate(([name, text]) =>
    Shiny.setInputValue(name, text, {priority: 'event'}), [name, text]);
  const ask = async text => {
    await page.locator(composer).fill(text);
    await page.keyboard.press('Enter');
  };
  const safe = async stage => {
    assert.deepEqual(await active(page), [], `${stage} at ${width}px`);
    assert.equal(await page.evaluate(() => window.attacked), undefined, stage);
  };

  // The greeting is Rill's own, and its suggestions still work as buttons.
  assert.equal(await messages.getByRole('button', {name: /Use chat suggestion/}).count(), 4);

  // Stop keeps what arrived, offers the question again, and returns focus.
  const reply = page.locator('.shiny-chat-message:not(.shiny-chat-user-message)').last();
  const stop = page.locator('#reader_chat').getByRole('button', {name: /stop|cancel/i});
  await ask('Slowly');
  await reply.getByText(/Part 2\./).waitFor();
  await reply.locator('rill-progress').getByText('Writing a draft. Passages unchecked.').waitFor();
  assert.equal(await reply.locator('rill-answer').count(), 0);
  assert.equal(await reply.locator('.shiny-aside-pill').count(), 0);
  await stop.click();
  await page.getByText('You stopped this answer.').waitFor();
  await page.waitForFunction(composer =>
    document.querySelector(composer) === document.activeElement, composer);
  assert.match(await reply.innerText(), /Part 1\./);
  assert.match(await reply.innerText(), /^Partial answer\. Passages unchecked\./);
  await page.screenshot({path: new URL(`stopped-${width}.png`, output).pathname});

  // Asking again answers again. Escape closes Ask Rill, returns focus to its
  // button, and leaves the draft for next time.
  await page.getByRole('button', {name: 'Ask again'}).click();
  await reply.locator('rill-progress').waitFor();
  await reply.getByText(/Part 2\./).waitFor();
  assert.equal(await messages.getByText('Partial answer. Passages unchecked.', {exact: true}).count(), 1);
  await page.locator(composer).fill('An unsent draft');
  await page.keyboard.press('Escape');
  await page.waitForFunction(() => document.activeElement.matches('.reader-agent-trigger'));
  assert.ok(await page.locator(composer).isHidden());
  await page.locator('.reader-agent-trigger').click();
  await page.locator(composer).waitFor();
  assert.equal(await page.locator(composer).innerText(), 'An unsent draft');
  if (await stop.isVisible()) await stop.click();
  await reply.getByText('You stopped this answer.').waitFor();
  assert.equal(await messages.getByRole('button', {name: 'Ask again'}).count(), 1);

  // An answer shows markup as text while it streams, once done, and reopened.
  // Only Rill's own citation is a control.
  await ask(`Untrusted: ${markup}`);
  await reply.getByText(/<\u2060?script>/).first().waitFor();
  await safe('streaming answer');
  const checkAnswer = async stage => {
    await reply.getByText('The answer ends here.').waitFor();
    await reply.locator('.shiny-aside-group').waitFor();
    assert.doesNotMatch(await reply.innerText(), /^Draft\b|Passages unchecked/);
    await safe(stage);
    assert.equal(await reply.locator('img, rill-passage, .evidence-show').count(), 0, stage);
    for (const text of ['<script>', '<iframe', '<button', '<rill-passage', '<shiny-tool-result', 'After.']) {
      assert.ok((await reply.innerText()).replaceAll('\u2060', '').includes(text), `${stage} shows ${text}`);
    }
    // Looking passages up leaves no tool activity, and both share one marker.
    assert.equal(await messages.locator('[class*="shiny-tool"]').count(), 0, stage);
    assert.equal(await reply.locator('.shiny-aside-group').count(), 1, stage);
  };
  await checkAnswer('finished answer');
  await open(1);
  await page.waitForFunction(() => !document.querySelector('.shiny-chat-user-message'));
  await open(0);
  await checkAnswer('reopened answer');

  // Long passages fit, and the button Rill adds is the only one.
  if (touch && await page.locator('#reader_agent_sidebar').isHidden()) await page.locator('.reader-agent-trigger').click();
  await reply.locator('.shiny-aside-pill').focus();
  await page.keyboard.press('Enter');
  const show = page.getByRole('button', {name: 'Show in story'});
  await show.waitFor();
  const quote = () => page.locator('rill-passage').getAttribute('data-quote');
  const first = await quote();
  assert.ok(first.length > 500);
  const box = await page.locator('q:visible').first().boundingBox();
  assert.ok(box.x >= 0 && box.x + box.width <= width, `The passage fits at ${width}px`);
  assert.ok(await page.evaluate(() => document.documentElement.scrollWidth <= innerWidth));
  await page.screenshot({path: new URL(`evidence-${width}.png`, output).pathname});
  await audit(page);

  // The next passage has its own button, which opens that passage.
  await page.getByRole('button', {name: 'Next source'}).click();
  await page.waitForFunction(first =>
    document.querySelector('rill-passage').dataset.quote !== first, first);
  const second = await quote();
  assert.equal(await show.count(), 1);
  await show.click();
  await page.waitForFunction(() => CSS.highlights.has('rill-passage'));
  assert.equal(await page.evaluate(() =>
    [...CSS.highlights.get('rill-passage')][0].toString().replace(/\s+/g, '')), second.replace(/\s+/g, ''));
  if (touch) await page.locator('.reader-agent-trigger').click();

  // shinychat itself removes active markup from any other plain text.
  await send('audit_chat_text', `${markup} Said.`);
  await messages.getByText('Said.').waitFor();
  await safe('plain message');
  await send('audit_chat_stream', `${markup} Streamed.`);
  await messages.getByText('Before.').nth(3).waitFor();
  await safe('streaming plain message');
  await messages.getByText('Streamed.').waitFor();
  await safe('streamed plain message');
  assert.notEqual(await page.evaluate(() => getComputedStyle(document.body).display), 'none');

  assert.deepEqual(errors, []);
  await context.close();
}

try {
  const widths = process.env.WIDTHS?.split(',').map(Number) || [390, 1440];
  await Promise.all(widths.map(async width => {
    await untrusted(width);
    console.log(`${width}: untrusted text passed`);
  }));
} finally {
  await browser.close();
}
