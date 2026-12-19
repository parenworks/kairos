const assert = require('node:assert/strict');
const {chromium} = require('playwright-core');

const origin = process.env.SITE_ORIGIN || `http://127.0.0.1:${process.env.PORT || 5311}`;

async function check() {
  const browser = await chromium.launch({executablePath: process.env.CHROMIUM || '/usr/bin/chromium'});
  const errors = [];
  async function visit(page) {
    const ready = page.waitForEvent('console', {
      predicate: message => message.text().includes('synchronized initial')
    });
    await page.goto(origin);
    await ready;
    await page.evaluate(() => document.fonts.ready);
  }
  async function open() {
    const page = await browser.newPage({reducedMotion: 'reduce'});
    page.setDefaultTimeout(7500);
    page.on('pageerror', error => errors.push(error.message));
    page.on('console', message => {
      if (message.type() === 'error') errors.push(message.text());
    });
    page.on('response', response => {
      if (!response.ok() || new URL(response.url()).origin !== origin) errors.push(response.url());
    });
    await visit(page);
    return page;
  }
  async function expectPhase(page, tx, phase, distance) {
    await page.locator(`[data-param-tx="${tx}"][aria-pressed=true]`).waitFor();
    assert((await page.locator('.query pre').innerText()).includes(`:as-of ${tx}`));
    assert.deepEqual(await page.locator('.result dd').allInnerTexts(), [phase, distance]);
  }
  try {
    const [a, b] = await Promise.all([open(), open()]);
    await expectPhase(a, 3, 'Earth orbit', '400 km');
    await a.getByText('Try time travel').click();
    await a.locator('[data-param-tx="1"]').click();
    await expectPhase(a, 1, 'Preflight', '0 km');
    await a.locator('.switch').click();
    await a.getByText('Show query').waitFor();
    assert.deepEqual(await a.locator('del').allInnerTexts(), ['Preflight', '0']);
    assert.deepEqual(await a.locator('ins').allInnerTexts(), ['Approach', '370,000 km']);
    await a.locator('.switch').click();
    await a.locator('.commit').click();
    await expectPhase(a, 6, 'Lunar orbit', '384,300 km');
    await a.locator('[data-param-tx="2"]').click();
    await expectPhase(a, 2, 'Ascent', '120 km');
    await visit(a);
    await expectPhase(a, 2, 'Ascent', '120 km');
    await a.locator('.commit').click();
    await expectPhase(a, 7, 'Landing', '384,400 km');
    assert(await a.locator('.commit').isDisabled());
    await a.locator('.switch').click();
    await a.getByText('Show query').waitFor();
    assert.deepEqual(await a.locator('del').allInnerTexts(), ['Lunar orbit', '384,300']);
    assert.deepEqual(await a.locator('ins').allInnerTexts(), ['Landing', '384,400 km']);
    await expectPhase(b, 3, 'Earth orbit', '400 km');
    assert.equal(await b.locator('.timeline button').count(), 5);
    await a.locator('.assets summary').click();
    await a.locator('.press img').evaluate(img => img.decode());
    for (const file of await a.locator('a[download]').evaluateAll(links => links.map(link => link.href))) {
      const response = await a.request.get(file);
      assert(response.ok() && response.headers()['content-type'].startsWith('image/'), file);
    }
    assert(await a.evaluate(() => [...document.images].every(img => img.naturalWidth)
      && [...document.querySelectorAll('a[href^="#"]')].every(a => document.querySelector(a.hash))
      && [...document.fonts].every(font => font.status === 'loaded')));
    for (const width of [1600, 1280, 1024, 850, 720, 600, 390, 320]) {
      await a.setViewportSize({width, height: 860});
      assert(await a.evaluate(() => document.documentElement.scrollWidth <= innerWidth
        && [...document.querySelectorAll('.timeline button, .result, .sample, .query, pre')].every(el =>
          el.scrollWidth <= el.clientWidth + 1)), `Overflow at ${width}px`);
    }
    await a.locator('.reset').click();
    await expectPhase(a, 3, 'Earth orbit', '400 km');
    assert.equal(await a.locator('.timeline button').count(), 5);
    assert.deepEqual(errors, []);
    console.log('PASS as-of, diff, commits, reload, isolation, media, fonts, layout and reset');
  } finally {
    await browser.close();
  }
}

check().catch(error => { console.error(error); process.exitCode = 1; });
