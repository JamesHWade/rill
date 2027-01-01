import assert from 'node:assert/strict';
import {chromium} from 'playwright';

const [url, documentId] = process.argv.slice(2);
assert.equal(new URL(url).hostname, '127.0.0.1');
assert.ok(documentId);
const browser = await chromium.launch({channel: 'chrome', headless: true});
const errors = [];

async function navigation(width) {
  const phone = width < 768;
  const page = await browser.newPage({
    viewport: {width, height: 844}, isMobile: phone, hasTouch: phone, reducedMotion: 'reduce'
  });
  page.on('pageerror', error => errors.push(error.message));
  const button = name => page.getByRole('button', {name});
  const activate = locator => phone ? locator.tap() : locator.press('Enter');
  const first = button(/^Ferry details/);
  const second = button(/^How long is the crossing/);
  const log = page.getByRole('log');
  const citations = log.getByRole('button', {name: /Quoted from the story/});
  const history = async () => {
    await activate(button('Conversation history'));
    await first.waitFor();
    await second.waitFor();
  };
  const turns = [
    'How long is the crossing?',
    'The story says the crossing takes 18 minutes. [1]',
    'How many passengers?',
    'The story says the boat carries 120 people. [1]'
  ];
  const checkTurns = async expected => {
    await page.waitForFunction(count =>
      document.querySelector('[role="log"]')?.children.length === count, expected.length);
    const text = await log.locator(':scope > *').allInnerTexts();
    assert.deepEqual(text.map(value => value.trim().replace(/\s+/g, ' ')), expected);
    assert.equal(await citations.count(), expected.length / 2);
  };

  await page.goto(url);
  await history();
  const search = page.getByRole('textbox', {name: 'Search conversations'});
  await search.fill('ferry');
  await second.waitFor({state: 'hidden'});
  await activate(first);
  await checkTurns(turns);
  for (const citation of [citations.last(), citations.first()]) {
    await activate(citation);
    const aside = page.getByRole('dialog', {name: /Quoted from the story/});
    assert.equal(await aside.locator('q').innerText(),
      'The boat carries 120 people and crosses the bay in 18 minutes.');
    assert.match(await aside.innerText(), /Alder Bay gets an electric ferry/);
    assert.match(await aside.innerText(), /Automatic extraction/);
    const id = await aside.locator('rill-passage').getAttribute('data-document-id');
    assert.equal(id, documentId);
    await page.keyboard.press('Escape');
    await aside.waitFor({state: 'hidden'});
  }

  await history();
  await activate(second);
  await checkTurns(turns.slice(0, 2));
  await page.reload();
  await history();
  await checkTurns([]);
  await activate(first);
  await checkTurns(turns);
  await history();
  await activate(page.locator('.shiny-chat-history-new'));
  await checkTurns([]);
  await page.close();
  console.log(width + ': history navigation passed');
}

try {
  for (const width of [390, 1440]) await navigation(width);
  assert.deepEqual(errors, []);
} finally {
  await browser.close();
}
