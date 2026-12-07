// The banner page: which fixture's PNG to offer, picked in the browser on each visit as
// Home's countdown is (ADR 0002). The build draws a PNG for every unplayed fixture, so the
// page only chooses one. Inlined by moduleToInline() after fixture-dates.js and
// next-match.js, so keep it plain: one-line imports and no multi-line strings.

import { onReturn, upcomingFixtures } from './fixture-dates.js';
import { isStale } from './next-match.js';

export function bannerPageView(data, today) {
  const next = upcomingFixtures(data.fixtures, today)[0];
  if (!next) {
    return { empty: data.have_fixtures ? data.wording.no_fixtures_left : data.wording.no_fixture_list };
  }
  return {
    src: `/banner/${next.date}.png`,
    fileName: `borulanta-${next.date}.png`,
    alt: next.alt,
    staleNote: isStale(data.scraped_on, today, data.stale_days) ? data.stale_note : null,
  };
}

// A share has to start inside the tap, and a fetch there could outlast the tap's
// permission, so the PNG is fetched into a File as soon as it is shown. Share appears only
// once that File is ready and the phone says it can share it; Download is always there.
export function mountBannerPage(root, data, browser) {
  const slot = (name) => root.querySelector(`[data-banner="${name}"]`);
  const share = slot('share');
  let shown = null;
  let file = null;

  const fill = (name, text) => {
    const element = slot(name);
    element.textContent = text || '';
    element.hidden = !text;
  };

  const load = (view) => {
    browser
      .fetch(view.src)
      .then((response) => (response.ok ? response.blob() : Promise.reject(new Error(view.src))))
      .then((blob) => {
        if (shown !== view.src) return;
        const ready = new browser.File([blob], view.fileName, { type: 'image/png' });
        const canShare = browser.navigator.canShare;
        if (!canShare || !browser.navigator.canShare({ files: [ready] })) return;
        file = ready;
        share.hidden = false;
      })
      .catch(() => {});
  };

  const paint = () => {
    const view = bannerPageView(data, browser.today());
    fill('empty', view.empty);
    fill('stale', view.staleNote);
    slot('figure').hidden = !view.src;
    if (view.src === shown) return;
    shown = view.src || null;
    file = null;
    share.hidden = true;
    if (!view.src) return;
    const image = slot('image');
    image.src = view.src;
    image.alt = view.alt;
    const download = slot('download');
    download.href = view.src;
    download.download = view.fileName;
    load(view);
  };

  share.addEventListener('click', () => {
    if (!file) return;
    // A closed share sheet rejects with AbortError; Download is still there either way.
    browser.navigator.share({ files: [file] }).catch(() => {});
  });

  paint();
  onReturn(paint);
}
