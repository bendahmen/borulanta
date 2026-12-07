// The match banner for each unplayed fixture, written by the build as /banner/<date>.png.
// The banner page picks the next one in the browser (ADR 0002), so every fixture gets one.
import banners from '../../generated/banners.json';
import { bannerPaths, drawBanner, loadBannerAssets } from '../../lib/banner-image.js';

export const prerender = true;

export function getStaticPaths() {
  return bannerPaths(banners);
}

let assets = null;

export async function GET({ props }) {
  // The build runs in site/, and this file is bundled, so its own URL is no guide to src/.
  assets ??= loadBannerAssets(process.cwd());
  const png = await drawBanner(props.view, assets);
  return new Response(png, { headers: { 'Content-Type': 'image/png' } });
}
