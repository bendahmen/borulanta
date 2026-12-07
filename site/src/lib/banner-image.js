// The match banner as a 1080×1350 PNG, drawn at build time: Satori lays the head-to-head
// layout out as SVG, and resvg (its WebAssembly build, so no native binary has to match the
// build host) turns that into a PNG. src/pages/banner/[date].png.js writes one per unplayed
// fixture in banners.json. 4:5 is the shape WhatsApp shows uncropped; the figures sit in
// the central square and no text is under 40 px.
//
// Satori takes a subset of CSS: every element with more than one child is a flex box, and
// there is no grid. Its fonts must be .woff, .ttf or .otf, so src/banner/fonts holds .woff
// copies of the site's Barlow (the site itself ships .woff2), and the crest is a PNG copy.
import { readFileSync } from 'node:fs';
import { createRequire } from 'node:module';
import { join } from 'node:path';

import { initWasm, Resvg } from '@resvg/resvg-wasm';
import satori from 'satori';

import { bannerView } from './banner-words.js';

export const WIDTH = 1080;
export const HEIGHT = 1350;

// The site's navy, from global.css.
const NAVY_1 = '#071e40';
const NAVY_2 = '#011429';
const NAVY_3 = '#003238';
const ON_NAVY = '#fdfdfb';
const MUTED = '#c3d0da';
const ACCENT = '#59be6c';
const RULE = 'rgba(255, 255, 255, 0.14)';
const RESULT_COLOURS = { W: ACCENT, D: MUTED, L: '#ff9a5c' };

const BODY = 'Barlow';
const DISPLAY = 'Barlow Condensed';

// `siteRoot` is site/. The build passes process.cwd(), because the endpoint is bundled and
// its own import.meta.url no longer points into src/.
export function loadBannerAssets(siteRoot) {
  const file = (...parts) => readFileSync(join(siteRoot, 'src', 'banner', ...parts));
  const font = (name, weight, data) => ({ name, weight, style: 'normal', data });
  const require = createRequire(join(siteRoot, 'package.json'));
  return {
    fonts: [
      font(BODY, 400, file('fonts', 'barlow-latin-400-normal.woff')),
      font(BODY, 600, file('fonts', 'barlow-latin-600-normal.woff')),
      font(DISPLAY, 700, file('fonts', 'barlow-condensed-latin-700-normal.woff')),
    ],
    crest: `data:image/png;base64,${file('crest.png').toString('base64')}`,
    wasm: readFileSync(require.resolve('@resvg/resvg-wasm/index_bg.wasm')),
  };
}

// An element as Satori takes it, without JSX.
function h(type, style, ...children) {
  const kids = children.flat().filter((child) => child !== null && child !== false && child !== undefined);
  return { type, props: { style: { display: 'flex', ...style }, children: kids.length === 1 ? kids[0] : kids } };
}

const img = (src, style) => ({ type: 'img', props: { src, width: style.width, height: style.height, style } });

const display = (size, colour = ON_NAVY) => ({ fontFamily: DISPLAY, fontWeight: 700, fontSize: size, lineHeight: 1, color: colour });

function kickoffRow(view) {
  // With no kickoff time on the league page, the day takes the big slot.
  const big = view.kickoff ?? view.where[0];
  const small = view.kickoff ? view.where : view.where.slice(1);
  return h(
    'div',
    { alignItems: 'center', justifyContent: 'center', gap: 36 },
    h('div', { ...display(168, ACCENT), letterSpacing: -2 }, big),
    small.length > 0 &&
      h('div', { flexDirection: 'column', fontSize: 44, lineHeight: 1.15, color: MUTED }, small.map((line) => h('div', {}, line))),
  );
}

const BADGE = 150;

function team(badge, name) {
  return h(
    'div',
    { flex: 1, flexDirection: 'column', alignItems: 'center', gap: 20 },
    badge,
    h('div', { ...display(80), lineHeight: 0.95, textAlign: 'center', justifyContent: 'center' }, name),
  );
}

function teamsRow(view, crest) {
  // The crest is a ring on a white square: cropping it to a circle matches the opponent's disc.
  const ours = img(crest, { width: BADGE, height: BADGE, borderRadius: BADGE });
  const theirs = h(
    'div',
    { width: BADGE, height: BADGE, boxSizing: 'border-box', borderRadius: BADGE, border: `5px solid ${MUTED}`, alignItems: 'center', justifyContent: 'center', ...display(96, MUTED) },
    view.monogram,
  );
  return h(
    'div',
    { alignItems: 'flex-start' },
    team(ours, view.us.name),
    h('div', { ...display(60, MUTED), paddingTop: 48, width: 80, justifyContent: 'center' }, 'v'),
    team(theirs, view.them.name),
  );
}

function formDots(form) {
  return h(
    'div',
    { gap: 12, justifyContent: 'center' },
    form.map((letter) =>
      h(
        'div',
        { width: 66, height: 66, borderRadius: 66, backgroundColor: RESULT_COLOURS[letter], alignItems: 'center', justifyContent: 'center', ...display(44, NAVY_2) },
        letter,
      ),
    ),
  );
}

function compareRow(left, label, right) {
  const cell = (content) => h('div', { flex: 1, justifyContent: 'center', ...display(88) }, content);
  return h(
    'div',
    { alignItems: 'center', height: 132, borderTop: `2px solid ${RULE}` },
    cell(left),
    h('div', { width: 280, justifyContent: 'center', fontSize: 42, color: MUTED }, label),
    cell(right),
  );
}

function topPlayers(view) {
  const block = (label, text, grow) =>
    text &&
    h(
      'div',
      { flexDirection: 'column', flexGrow: grow, flexShrink: 1, gap: 6 },
      h('div', { fontSize: 40, fontWeight: 600, color: ACCENT }, label),
      h('div', { fontSize: 42, color: ON_NAVY }, text),
    );
  if (!view.scorers && !view.mom) return null;
  return h('div', { gap: 48 }, block('Top scorers', view.scorers, 1.7), block('Most MOTM', view.mom, 1));
}

export function bannerElement(view, assets) {
  return h(
    'div',
    {
      width: '100%',
      height: '100%',
      boxSizing: 'border-box',
      flexDirection: 'column',
      justifyContent: 'space-between',
      padding: '84px 72px 76px',
      backgroundColor: NAVY_2,
      backgroundImage: `linear-gradient(160deg, ${NAVY_1} 0%, ${NAVY_2} 55%, ${NAVY_3} 100%)`,
      fontFamily: BODY,
      fontWeight: 400,
      color: ON_NAVY,
    },
    kickoffRow(view),
    teamsRow(view, assets.crest),
    h(
      'div',
      { flexDirection: 'column' },
      compareRow(view.us.position, 'Position', view.them.position),
      compareRow(view.us.points, 'Points', view.them.points),
      compareRow(formDots(view.us.form), 'Last three', formDots(view.them.form)),
      h(
        'div',
        { justifyContent: 'center', textAlign: 'center', fontSize: 44, padding: '30px 0', borderTop: `2px solid ${RULE}`, borderBottom: `2px solid ${RULE}` },
        view.meetings,
      ),
    ),
    topPlayers(view),
  );
}

let wasmReady = null;

export async function drawBanner(view, assets) {
  wasmReady ??= initWasm(assets.wasm);
  await wasmReady;
  const svg = await satori(bannerElement(view, assets), { width: WIDTH, height: HEIGHT, fonts: assets.fonts });
  return new Resvg(svg, { fitTo: { mode: 'width', value: WIDTH } }).render().asPng();
}

// getStaticPaths for the endpoint: one banner per unplayed fixture, at /banner/<date>.png.
export function bannerPaths(file) {
  return file.fixtures.map((fixture) => ({ params: { date: fixture.date }, props: { view: bannerView(file, fixture) } }));
}
