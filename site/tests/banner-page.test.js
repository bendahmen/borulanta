import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
import { test } from 'node:test';
import vm from 'node:vm';

import { bannerPageView, mountBannerPage } from '../src/lib/banner-page.js';
import { moduleToInline, scriptSafeJson } from '../src/lib/inline.js';
import { BANNER_PAGE } from '../src/lib/labels.js';
import { bannerFixtures } from '../src/lib/wording.js';
import { fakeElement, fakeWindow } from './helpers/fake-dom.js';

const wording = {
  no_fixtures_left: 'None left',
  no_fixture_list: 'No list',
};

const fixture = (date) => ({ date, alt: `Banner ${date}` });

const data = (fixtures, extra = {}) => ({
  fixtures,
  have_fixtures: true,
  scraped_on: null,
  stale_note: 'Stale',
  stale_days: 8,
  wording,
  ...extra,
});

// ---- Which banner the page shows ----

test('the page shows the next fixture, counting one dated today', () => {
  const fixtures = [fixture('2026-12-02'), fixture('2026-12-09'), fixture('2026-12-16')];
  assert.deepEqual(bannerPageView(data(fixtures), '2026-12-09'), {
    src: '/banner/2026-12-09.png',
    fileName: 'borulanta-2026-12-09.png',
    alt: 'Banner 2026-12-09',
    staleNote: null,
  });
  assert.equal(bannerPageView(data(fixtures), '2026-12-10').src, '/banner/2026-12-16.png');
});

test('a fixture weeks away is still shown, as over Christmas', () => {
  assert.equal(bannerPageView(data([fixture('2027-01-06')]), '2026-12-17').src, '/banner/2027-01-06.png');
});

test('no fixture left means no image, with the right one of the two wordings', () => {
  assert.deepEqual(bannerPageView(data([fixture('2026-12-02')]), '2026-12-03'), { empty: 'None left' });
  assert.deepEqual(bannerPageView(data([], { have_fixtures: false }), '2026-12-03'), { empty: 'No list' });
  assert.deepEqual(bannerPageView(data([], { scraped_on: '2020-01-01' }), '2026-12-03'), { empty: 'None left' });
});

test("Home's stale note shows once the list is over stale_days old", () => {
  const read = { scraped_on: '2026-12-01' };
  assert.equal(bannerPageView(data([fixture('2026-12-16')], read), '2026-12-09').staleNote, null);
  assert.equal(bannerPageView(data([fixture('2026-12-16')], read), '2026-12-10').staleNote, 'Stale');
});

test('every fixture gets alt text naming the opponent, kickoff and pitch', () => {
  const rows = bannerFixtures([
    { date: '2026-12-09', opponent: 'Finessin FC', kickoff: '19:40', pitch: 'Pitch 1' },
    { date: '2026-12-16', opponent: null, kickoff: null, pitch: null },
  ]);
  assert.deepEqual(rows, [
    { date: '2026-12-09', alt: 'Match banner: Borulanta v Finessin FC, Wed 09 Dec 2026, 19:40 · Pitch 1' },
    { date: '2026-12-16', alt: 'Match banner: Borulanta v Opponent to be confirmed, Wed 16 Dec 2026' },
  ]);
});

// ---- The page in a browser, on a fake DOM ----

const PNG = new Uint8Array([137, 80, 78, 71]);

// The page's slots, keyed by data-banner, and a browser whose share sheet can be switched off.
function page(t, { canShare = true, fetchOk = true, today = '2026-12-07' } = {}) {
  const { doc } = fakeWindow(t);
  const slots = {
    empty: fakeElement(),
    stale: fakeElement(),
    figure: fakeElement(),
    image: fakeElement({ src: '', alt: '' }),
    share: fakeElement(),
    download: fakeElement({ href: '', download: '' }),
  };
  const root = fakeElement({ querySelector: (selector) => slots[selector.match(/data-banner="(\w+)"/)[1]] });
  const shared = [];
  const fetched = [];
  const browser = {
    today: () => browser.now,
    now: today,
    fetch: async (url) => {
      fetched.push(url);
      return { ok: fetchOk, blob: async () => new Blob([PNG], { type: 'image/png' }) };
    },
    File,
    navigator: {
      canShare: ({ files }) => canShare && files.length === 1 && files[0] instanceof File,
      share: async (shareData) => {
        shared.push(shareData);
      },
    },
  };
  return { doc, slots, root, browser, shared, fetched };
}

const settle = () => new Promise((resolve) => setImmediate(resolve));

test('the page shows the PNG and a Download link before anything is fetched', (t) => {
  const { slots, root, browser } = page(t);
  mountBannerPage(root, data([fixture('2026-12-09')]), browser);

  assert.equal(slots.empty.hidden, true);
  assert.equal(slots.stale.hidden, true);
  assert.equal(slots.figure.hidden, false);
  assert.equal(slots.image.src, '/banner/2026-12-09.png');
  assert.equal(slots.image.alt, 'Banner 2026-12-09');
  assert.equal(slots.download.href, '/banner/2026-12-09.png');
  assert.equal(slots.download.download, 'borulanta-2026-12-09.png');
  // Share waits for the file, so a tap never has to fetch first.
  assert.equal(slots.share.hidden, true);
});

test('Share appears once the PNG is a File, and shares that file alone', async (t) => {
  const { slots, root, browser, shared, fetched } = page(t);
  mountBannerPage(root, data([fixture('2026-12-09')]), browser);
  await settle();

  assert.deepEqual(fetched, ['/banner/2026-12-09.png']);
  assert.equal(slots.share.hidden, false);

  slots.share.fire('click');
  assert.equal(shared.length, 1);
  assert.deepEqual(Object.keys(shared[0]), ['files']);
  const [file] = shared[0].files;
  assert.equal(file.name, 'borulanta-2026-12-09.png');
  assert.equal(file.type, 'image/png');
  assert.deepEqual(new Uint8Array(await file.arrayBuffer()), PNG);
});

test('no Share where the phone cannot share a file, or the fetch failed', async (t) => {
  for (const options of [{ canShare: false }, { fetchOk: false }]) {
    const { slots, root, browser } = page(t, options);
    mountBannerPage(root, data([fixture('2026-12-09')]), browser);
    await settle();
    assert.equal(slots.share.hidden, true, JSON.stringify(options));
    assert.equal(slots.download.href, '/banner/2026-12-09.png');
  }
});

test('a browser with no canShare at all gets Download only', async (t) => {
  const { slots, root, browser } = page(t);
  delete browser.navigator.canShare;
  mountBannerPage(root, data([fixture('2026-12-09')]), browser);
  await settle();
  assert.equal(slots.share.hidden, true);
});

test('cancelling the share sheet is not an error', async (t) => {
  const { slots, root, browser } = page(t);
  browser.navigator.share = () => Promise.reject(new DOMException('Share canceled', 'AbortError'));
  mountBannerPage(root, data([fixture('2026-12-09')]), browser);
  await settle();
  slots.share.fire('click');
  await settle();
  assert.equal(slots.share.hidden, false);
});

test('an empty list says so and offers no image', async (t) => {
  const { slots, root, browser, fetched } = page(t);
  mountBannerPage(root, data([]), browser);
  await settle();
  assert.equal(slots.empty.textContent, 'None left');
  assert.equal(slots.empty.hidden, false);
  assert.equal(slots.figure.hidden, true);
  assert.deepEqual(fetched, []);
});

test('the stale note sits above the image when the list is old', (t) => {
  const { slots, root, browser } = page(t, { today: '2026-12-15' });
  mountBannerPage(root, data([fixture('2026-12-16')], { scraped_on: '2026-12-03' }), browser);
  assert.equal(slots.stale.textContent, 'Stale');
  assert.equal(slots.stale.hidden, false);
  assert.equal(slots.figure.hidden, false);
});

test('coming back after the game moves on to the next banner, and fetches it afresh', async (t) => {
  const { doc, slots, root, browser, shared, fetched } = page(t, { today: '2026-12-09' });
  mountBannerPage(root, data([fixture('2026-12-09'), fixture('2026-12-16')]), browser);
  await settle();

  // Back on the same day: nothing to fetch again.
  doc.fire('visibilitychange');
  await settle();
  assert.deepEqual(fetched, ['/banner/2026-12-09.png']);

  browser.now = '2026-12-13';
  doc.fire('visibilitychange');
  assert.equal(slots.image.src, '/banner/2026-12-16.png');
  assert.equal(slots.share.hidden, true);
  await settle();
  assert.deepEqual(fetched, ['/banner/2026-12-09.png', '/banner/2026-12-16.png']);

  slots.share.fire('click');
  assert.equal(shared.at(-1).files[0].name, 'borulanta-2026-12-16.png');
});

test('the inlined source runs as a classic script and agrees with the module', () => {
  const read = (name) => readFileSync(new URL(`../src/lib/${name}.js`, import.meta.url), 'utf8');
  const inline = ['fixture-dates', 'next-match', 'banner-page'].map((name) => moduleToInline(read(name))).join('\n');
  assert.doesNotMatch(inline, /^(export|import) /m);

  const context = {};
  vm.runInNewContext(
    `${inline}\nthis.result = bannerPageView(${scriptSafeJson(data([fixture('2026-12-09')]))}, '2026-12-08').src;`,
    context,
  );
  assert.equal(context.result, '/banner/2026-12-09.png');
});

test('the page has a PNG for every fixture it can pick', () => {
  const banners = JSON.parse(readFileSync(new URL('../src/generated/banners.json', import.meta.url)));
  const fixtures = JSON.parse(readFileSync(new URL('../src/generated/fixtures.json', import.meta.url)));
  assert.deepEqual(
    bannerFixtures(banners.fixtures).map((row) => row.date),
    fixtures.fixtures.map((row) => row.date),
  );
  assert.ok(BANNER_PAGE.share && BANNER_PAGE.download);
});
