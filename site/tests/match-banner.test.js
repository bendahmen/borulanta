import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
import { test } from 'node:test';
import { fileURLToPath } from 'node:url';

import { bannerPaths, drawBanner, loadBannerAssets } from '../src/lib/banner-image.js';
import { bannerView, meetingsLine, ordinal } from '../src/lib/banner-words.js';

const siteRoot = fileURLToPath(new URL('..', import.meta.url));

const result = (goals_for, goals_against, extra = {}) => ({
  date: '2026-11-18',
  opponent: 'Ball FC',
  goals_for,
  goals_against,
  result: `${goals_for}-${goals_against}`,
  points: goals_for > goals_against ? 3 : goals_for === goals_against ? 1 : 0,
  ...extra,
});

const fixture = (extra = {}) => ({
  date: '2026-12-09',
  opponent: 'Finessin FC',
  kickoff: '19:40',
  pitch: 'Pitch 1',
  us: { team: 'Borulanta', position: 4, points: 17, form: [result(3, 1), result(5, 3), result(3, 4)] },
  them: { team: 'Finessin FC', position: 2, points: 23, form: [result(10, 1), result(2, 2), result(2, 0)] },
  meetings: [result(2, 3, { date: '2026-10-07' })],
  ...extra,
});

const file = (extra = {}) => ({
  season_id: 's3',
  top_scorers: [
    { player: 'Daniel', goals: 7 },
    { player: 'Emiliano', goals: 5 },
    { player: 'Mateus', goals: 5 },
  ],
  most_mom: [{ player: 'Luca', mom: 3 }],
  fixtures: [fixture()],
  ...extra,
});

test('ordinal gives the English suffix, teens included', () => {
  const got = [1, 2, 3, 4, 9, 11, 12, 13, 21, 22, 23].map(ordinal);
  assert.deepEqual(got, ['1st', '2nd', '3rd', '4th', '9th', '11th', '12th', '13th', '21st', '22nd', '23rd']);
});

test('the banner view carries the kickoff, the day and both sides', () => {
  const view = bannerView(file(), fixture());
  assert.equal(view.kickoff, '19:40');
  assert.deepEqual(view.where, ['Wednesday', 'Pitch 1']);
  assert.deepEqual(view.us, { name: 'Borulanta', position: '4th', points: '17', form: ['W', 'W', 'L'] });
  assert.deepEqual(view.them, { name: 'Finessin FC', position: '2nd', points: '23', form: ['W', 'D', 'W'] });
  assert.equal(view.monogram, 'F');
});

test('an opponent missing from the standings shows a dash, and a missing kickoff leaves the day', () => {
  const view = bannerView(
    file(),
    fixture({ opponent: 'New FC', kickoff: null, pitch: null, them: { team: 'New FC', position: null, points: null, form: [] } }),
  );
  assert.equal(view.kickoff, null);
  assert.deepEqual(view.where, ['Wednesday']);
  assert.deepEqual(view.them, { name: 'New FC', position: '–', points: '–', form: [] });
});

test('the monogram skips a leading "The"', () => {
  assert.equal(bannerView(file(), fixture({ opponent: 'The Dirty Boys' })).monogram, 'D');
});

test('the meetings line: none, one, and several, newest first, winner\'s score first', () => {
  assert.equal(meetingsLine([]), 'First meeting');
  assert.equal(meetingsLine([result(2, 3, { date: '2026-10-07' })]), 'Met once: 7 Oct, they won 3–2');
  assert.equal(meetingsLine([result(4, 1, { date: '2026-10-07' })]), 'Met once: 7 Oct, we won 4–1');
  assert.equal(
    meetingsLine([result(2, 2, { date: '2026-10-07' }), result(1, 0, { date: '2026-09-09' })]),
    'Met 2 times, last on 7 Oct: drew 2–2',
  );
});

test('top players: the scorers in R\'s order, and joint-top MOTM names together', () => {
  const view = bannerView(file({ most_mom: [{ player: 'Luca', mom: 3 }, { player: 'Ben', mom: 3 }] }), fixture());
  assert.equal(view.scorers, 'Daniel 7, Emiliano 5, Mateus 5');
  assert.equal(view.mom, 'Luca, Ben 3');
});

test('top players are left out when there are none, or too many level to name', () => {
  const many = ['A', 'B', 'C', 'D'].map((player) => ({ player, mom: 1 }));
  const view = bannerView(file({ top_scorers: [], most_mom: many }), fixture());
  assert.equal(view.scorers, null);
  assert.equal(view.mom, null);
});

const pngSize = (bytes) => {
  const buffer = Buffer.from(bytes);
  assert.equal(buffer.subarray(1, 4).toString('ascii'), 'PNG');
  return { width: buffer.readUInt32BE(16), height: buffer.readUInt32BE(20) };
};

test('drawBanner makes a 1080×1350 PNG', async () => {
  const assets = loadBannerAssets(siteRoot);
  const png = await drawBanner(bannerView(file(), fixture()), assets);
  assert.deepEqual(pngSize(png), { width: 1080, height: 1350 });
});

test('there is one banner path per unplayed fixture in the R export, named by its date', () => {
  const banners = JSON.parse(readFileSync(new URL('../src/generated/banners.json', import.meta.url), 'utf8'));
  const paths = bannerPaths(banners);
  assert.ok(banners.fixtures.length > 0);
  assert.deepEqual(
    paths.map((path) => path.params.date),
    banners.fixtures.map((fixture) => fixture.date),
  );
  assert.equal(paths[0].props.view.them.name, banners.fixtures[0].opponent);
});
