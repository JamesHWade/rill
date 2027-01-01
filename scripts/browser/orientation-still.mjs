// Draws Orientation again while a Reader looks at it, and checks that nothing they
// were looking at moves.
import assert from 'node:assert/strict';
import {chromium} from 'playwright';

const url = process.env.RILL_BROWSER_URL || 'http://127.0.0.1:3898';
assert.ok(['localhost', '127.0.0.1'].includes(new URL(url).hostname));
const browser = await chromium.launch({channel: 'chrome', headless: true});
const wide = {viewport: {width: 1440, height: 700}};
const phone = {viewport: {width: 390, height: 700}, hasTouch: true, isMobile: true};
const stream = '#rill-orientation';
const after = '#stream-after';

async function open(options, prepare = () => {}) {
  const context = await browser.newContext({reducedMotion: 'reduce', ...options});
  const page = await context.newPage();
  page.setDefaultTimeout(15000);
  page.errors = [];
  page.on('pageerror', error => page.errors.push(error.message));
  await prepare(page);
  await page.goto(url);
  await page.locator(`${stream} .stream.is-drawn`).waitFor();
  return page;
}

async function done(page) {
  assert.deepEqual(page.errors, []);
  await page.context().close();
}

// Each pick's place on the screen, by its title.
const places = (page, within = stream) => page.evaluate(within => {
  const steps = Array.from(document.querySelectorAll(`${within} .orientation-step`));
  return Object.fromEntries(steps.map(step => [
    step.querySelector('.orientation-read').textContent,
    Math.round(step.getBoundingClientRect().top)
  ]));
}, within);
const scrolled = page => page.locator('.reader-scroll').evaluate(pane => Math.round(pane.scrollTop));

async function scrollTo(page, selector) {
  await page.locator(selector).evaluate(element => element.scrollIntoView({block: 'start'}));
}

async function redraw(page, change, within = stream) {
  await page.evaluate(([change, within]) => {
    window.drawnBefore = document.querySelector(within);
    window.Shiny.setInputValue('audit_verdict', change, {priority: 'event'});
  }, [change, within]);
  await page.waitForFunction(within => !window.drawnBefore.isConnected &&
    document.querySelector(`${within} .stream.is-drawn`), within);
  await page.evaluate(() => new Promise(done => requestAnimationFrame(() => requestAnimationFrame(done))));
}

function same(now, before) {
  assert.deepEqual(Object.keys(now), Object.keys(before));
  for (const [title, top] of Object.entries(before)) {
    assert.ok(Math.abs(now[title] - top) <= 1, `${title} moved from ${top} to ${now[title]}`);
  }
}

// A line over the picks says that new ones are waiting.
async function newLine(options, from) {
  const page = await open(options);
  if (from) await scrollTo(page, from);
  const before = await places(page);
  await redraw(page, 'waiting');
  await page.locator(`${stream} .orientation-more`).getByText(/new picks are ready/).waitFor();
  same(await places(page), before);
  await done(page);
}

// What the Reader opened stays open, and so does the button they're on.
async function opened() {
  const page = await open(wide);
  const first = page.locator(`${stream} .orientation-step`).first();
  const copy = first.locator('.orientation-evidence');
  await copy.locator('summary').click();
  await page.locator('.orientation-evaluated summary').click();
  await scrollTo(page, '.orientation-step:nth-of-type(2)');
  await first.locator('.orientation-start').evaluate(button => button.focus({preventScroll: true}));
  const before = await places(page);
  await redraw(page, 'again');
  same(await places(page), before);
  assert.equal(await copy.evaluate(details => details.open), true);
  assert.equal(await page.locator('.orientation-evaluated').evaluate(details => details.open), true);
  await page.waitForFunction(() => document.activeElement.matches('.orientation-step:first-of-type .orientation-start'));
  await done(page);
}

// Other picks are something new to read, from the top.
async function otherPicks() {
  const page = await open(wide);
  await scrollTo(page, '.orientation-step:nth-of-type(2)');
  assert.ok(await scrolled(page) > 100);
  await redraw(page, 'next');
  assert.equal(await scrolled(page), 0);
  await done(page);
}

async function underStory() {
  const page = await open(phone);
  await page.locator('.is-next .orientation-open').tap();
  await page.locator(`${after} .stream.is-drawn`).waitFor();
  // The picks learn a moment later that this one was read.
  await page.waitForFunction(() => !document.documentElement.classList.contains('shiny-busy'));
  await page.locator(`${after} .orientation-evidence summary`).first().tap();
  await scrollTo(page, `${after} .orientation-step:nth-of-type(2)`);
  const before = await places(page, after);
  await redraw(page, 'waiting', after);
  same(await places(page, after), before);
  await done(page);
}

// What the server hears about someone being on the page.
async function listen(page) {
  await page.evaluate(() => {
    window.told = [];
    window.jQuery(document).on('shiny:inputchanged', event => {
      if (event.name === 'orientation_in_use') window.told.push(event.value);
    });
  });
  return (...values) => page.waitForFunction(
    values => JSON.stringify(window.told) === values, JSON.stringify(values));
}

// It learns when someone is there, and when they aren't any more.
async function inUse() {
  const page = await open(wide, page => page.clock.install());
  const told = await listen(page);
  await page.mouse.move(40, 300);
  await told();
  await page.mouse.move(800, 300);
  await told(true);
  await page.clock.fastForward('01:00');
  await page.mouse.move(800, 320);
  await page.clock.fastForward('01:30');
  await told(true);
  await page.clock.fastForward('01:00');
  await told(true, false);
  await page.mouse.wheel(0, 200);
  await told(true, false, true);
  await redraw(page, 'again');
  await told(true, false, true);
  await page.locator('.is-next .orientation-open').click();
  await page.locator('#reader-document').waitFor();
  await told(true, false, true, false);
  await page.mouse.move(800, 300);
  await told(true, false, true, false);
  await done(page);
}

// On a phone, the page is still there behind the Library.
async function behindLibrary() {
  const page = await open(phone);
  const told = await listen(page);
  await page.locator('.is-next .orientation-passage').tap();
  await told(true);
  await page.locator('.compact-navigation').getByRole('button', {name: 'Library'}).tap();
  await told(true, false);
  await page.keyboard.press('Shift');
  await page.waitForTimeout(200);
  await told(true, false);
  await page.locator('.compact-navigation').getByRole('button', {name: 'Orientation'}).tap();
  await page.locator('.is-next .orientation-passage').tap();
  await told(true, false, true);
  await done(page);
}

const checks = {
  'a new line, at the top': () => newLine(wide),
  'a new line, scrolled': () => newLine(wide, '.orientation-step:nth-of-type(2)'),
  'a new line on a phone, at the top': () => newLine(phone),
  'a new line on a phone, scrolled': () => newLine(phone, '.orientation-step:nth-of-type(2)'),
  'a new line, at the topics': () => newLine(wide, '.stream-mouth'),
  'what was opened': opened,
  'other picks': otherPicks,
  'under a story': underStory,
  'someone on the page': inUse,
  'someone in the Library on a phone': behindLibrary
};
try {
  const failed = [];
  await Promise.all(Object.entries(checks).map(async ([name, check]) => {
    try {
      await check();
      console.log(`${name}: ok`);
    } catch (error) {
      failed.push(name);
      console.error(`${name}: ${error.stack}`);
    }
  }));
  assert.deepEqual(failed, []);
} finally {
  await browser.close();
}
