# WhatsApp image shape and size for a text-heavy graphic

Research for issue #14 (part of #12). Researched 2026-12-07.

## Answer

**Make it a 4:5 portrait at 1080 x 1350 px, PNG or a high-quality JPEG, sRGB.** Keep every line of text at least about 40 px tall (cap height) and keep the key text (teams, date, kick-off time) inside the central 1080 x 1080 square. A 1:1 graphic at 1080 x 1080 is the safest fallback.

Why:

- 1080 x 1350 is under the roughly 1600 px long-edge cap that Standard quality applies. Standard is still the default, so the graphic is re-encoded as JPEG but not downscaled.
- 1:1 and 4:5 are the shapes that are reported to show in the chat bubble in full, or almost in full. Reports say 9:16 is cropped in the bubble until it is tapped, and landscape shows small.
- The bubble is roughly 260 to 300 pt wide on a phone, so a 1080 px-wide graphic is shown at about a quarter of its pixel width in points. Text 40 px tall in the image comes out at about 10 to 11 pt in the bubble, which is about the smallest that reads comfortably without tapping.

## Confidence key

- **Primary**: WhatsApp or Meta's own words, such as the Help Centre, official posts or the company's quoted statements.
- **High**: several independent secondary sources agree, or the claim is easy to check.
- **Medium**: one or two careful secondary sources, such as a measured test or a developer's write-up.
- **Low**: vendor or SEO "size guide" pages that give no method.

## 1. Compression and downscaling

| Claim | Source(s) | Confidence |
|---|---|---|
| WhatsApp offers **Standard** and **HD** quality for photos. Standard is selected by default, and HD is chosen per photo with the "HD" button on the send screen. Launched 17 Aug 2023. | Meta's announcement as reported by [TechCrunch](https://techcrunch.com/2023/08/17/whatsapp-adds-support-for-hd-photos-says-hd-video-coming-soon/) and [MacRumors](https://www.macrumors.com/2023/08/18/whatsapp-hd-photos-send-high-res-images/). WhatsApp Help Centre: [About HD photos and videos](https://faq.whatsapp.com/759301289012856/?cms_platform=iphone). This page could not be fetched from the research environment because the proxy blocks faq.whatsapp.com. | High (primary statement relayed) |
| Recipients on low-bandwidth connections get the Standard version even if HD was sent, and can upgrade to HD per photo. | Meta, via [MacRumors](https://www.macrumors.com/2023/08/18/whatsapp-hd-photos-send-high-res-images/) and [TechCrunch](https://techcrunch.com/2023/08/17/whatsapp-adds-support-for-hd-photos-says-hd-video-coming-soon/) | High |
| Since mid-2024 there is a **Settings > Storage and data > Media upload quality** setting (Standard or HD) that sets the default for all uploads. It went to iOS 24.12.78 in June 2024 and to Android around the same time. It is **opt-in**: the out-of-the-box default is still Standard. | [WABetaInfo, iOS 24.12.78](https://wabetainfo.com/whatsapp-for-ios-24-12-78-whats-new/), [PhoneArena, 17 Jun 2024](https://www.phonearena.com/news/whatsapp-rolling-out-feature-that-lets-you-set-hd-quality-as-the-default-for-media_id159490), [Dexerto](https://www.dexerto.com/tech/how-to-send-hd-photos-in-whatsapp-2814153/) ("Standard ... is the default") | Medium-high. HD being the default for a fresh install is **not** confirmed anywhere; all sources describe it as a choice. |
| **Standard caps the long edge at about 1600 px.** Dexerto's screenshots of the quality sheet show 1600 x 1052 for Standard and 4096 x 2692 for HD on one 3:2 photo. One hands-on test got 1600 x 1200 or 960 x 1280. MacRumors quotes an older 920 x 1280 portrait figure. | [Dexerto](https://www.dexerto.com/tech/how-to-send-hd-photos-in-whatsapp-2814153/), [iDownloadBlog test](https://www.idownloadblog.com/2023/08/18/send-hd-photos-whatsapp-tutorial/), [MacRumors](https://www.macrumors.com/2023/08/18/whatsapp-hd-photos-send-high-res-images/), [Phasm](https://phasm.app/blog/how-15-platforms-process-your-photos) | Medium. WhatsApp publishes no pixel cap; [Chatarmin](https://chatarmin.com/en/blog/whats-app-image-size-guide) says so explicitly. Portrait images may still be capped at 1280 px tall in some builds. |
| **HD caps at about 4096 px**, with one test reporting 5120 x 5120. HD is still re-encoded, not the original file. To send the original, send the image as a **document**. | [Dexerto](https://www.dexerto.com/tech/how-to-send-hd-photos-in-whatsapp-2814153/), [iDownloadBlog](https://www.idownloadblog.com/2023/08/18/send-hd-photos-whatsapp-tutorial/), [WABetaInfo](https://wabetainfo.com/whatsapp-for-ios-24-12-78-whats-new/) | Medium |
| Standard re-encodes JPEG at an estimated quality of about 50 to 60, and HD at about 70 to 80. | [Phasm](https://phasm.app/blog/how-15-platforms-process-your-photos), which estimated this from quantisation tables and gives no app version or test date | Low-medium |

**What this means for small text.** A 1080 px-wide graphic is under every reported cap, so it is not resized. The only damage is JPEG re-encoding at modest quality. That produces ringing and blocking around thin, high-contrast edges, which is exactly what small text on a flat colour is. Mitigations:

- Avoid thin or light-weight fonts and hairline strokes.
- Do not put small text over busy photos.
- Do not go below about 40 px text.
- Do not upscale to 2000+ px "for sharpness". Standard would just shrink it back to 1600 px or less, and the resampling softens text further.

A 1600 px-wide design (for example 1600 x 2000) also survives Standard unscaled on the long-edge-1600 reading. If some builds cap portrait images at 1280 px tall, though, it would be shrunk. 1080 x 1350 is safe on both readings.

## 2. How the chat bubble crops a single image

**There is no primary source for the bubble geometry.** WhatsApp has never documented it. The only first-party statement is the April 2021 change: "Photos and videos in WhatsApp are now even bigger". Since then, images show more of their real shape inline instead of a fixed crop ([Social Media Today, 30 Apr 2021](https://www.socialmediatoday.com/news/whatsapp-rolls-out-expanded-image-display-in-messaging-threads/599398/), [WeRSM](https://wersm.com/whatsapp-photos-and-videos-in-chats-will-no-longer-be-cropped), [TestingCatalog, Android, 5 Apr 2021](https://www.testingcatalog.com/whatsapp-is-releasing-bigger-media-previews-to-everyone-on-android/)). TestingCatalog's screenshot still showed some cropping of vertical images.

What secondary sources report:

| Shape | Reported bubble behaviour | Source(s) | Confidence |
|---|---|---|---|
| 1:1 (1080 x 1080) | Fills the bubble and nothing is cut off. | [Rapid Sender](https://rapid-sender.com/guides/whatsapp-bulk-message-image-size), [Chatarmin](https://chatarmin.com/en/blog/whats-app-image-size-guide) | Medium (several sources agree; no method given) |
| 4:5 (1080 x 1350) | Shown in its real ratio, or almost whole. A developer testing on iPhone says the official app "showed the real ratio" for 4:5. | [evolution-go PR #212](https://github.com/evolution-foundation/evolution-go/pull/212), [Rapid Sender](https://rapid-sender.com/guides/whatsapp-bulk-message-image-size), [Chatarmin](https://chatarmin.com/en/blog/whats-app-image-size-guide) | Medium |
| 9:16 (1080 x 1920) | **Cropped in the bubble until tapped**: WhatsApp "keeps a maximum height and fills the box by cropping", which appears to be a centre crop. | [Rapid Sender](https://rapid-sender.com/guides/whatsapp-bulk-message-image-size), [warust PR #127](https://github.com/soefyan45/warust/pull/127) review comment | Low-medium. The exact maximum height or aspect limit was **not found**. |
| Landscape (16:9, 1.91:1) | Shown whole but small, because it is limited by bubble width, so fine text is hard to read. One vendor saw 1:1 cropped on WhatsApp **Web**, but this conflicts with the other sources and is probably out of date. | [Rapid Sender](https://rapid-sender.com/guides/whatsapp-bulk-message-image-size), [Zoko](https://zoko.io/learning-micro-lessons/aspect-ratio-for-images) | Low-medium |

A side note from the developer write-up: the bubble is sized from the width and height fields of the image message, which are set by the sending client. The official apps always set them. Third-party API senders that leave them out get a square, centre-cropped bubble on iOS ([evolution-go PR #212](https://github.com/evolution-foundation/evolution-go/pull/212)). This matters only if the banner is ever sent through a bot or API instead of from a phone.

No source separated iOS from Android behaviour in detail. Both reportedly follow the same "real ratio up to a height limit" pattern.

## 3. Recommendation for a match-preview banner

- **Canvas:** 1080 x 1350 px (4:5). Fallback: 1080 x 1080 (1:1). Avoid 9:16, which is reportedly cropped until tapped, and landscape, which shows small.
- **Safe area:** put the essentials inside the central 1080 x 1080 square (y = 135 to 1215) so that a tighter crop on some device still keeps them. Keep about 60 px side margins.
- **Type sizes at 1080 px width:**
  - headline (teams) 90 px or more
  - key facts (date, time, venue) 48 to 60 px
  - nothing below 36 to 40 px
  - use bold or semi-bold sans serif with strong contrast

  These follow from the arithmetic in the Answer section (a bubble of about 260 to 300 pt showing 1080 px). They are a design inference, not a WhatsApp figure.
- **Format:** export as PNG or as a JPEG at quality 90 or higher. WhatsApp re-encodes it anyway, so sending a clean source avoids compounding artefacts.
- **Sending:** the Standard default is fine at this size. Sending HD gives a slightly cleaner re-encode. For a pixel-exact copy, send the file as a document, but that shows as a file attachment and not an inline image, so it is not the right choice for a group-chat preview.

## Not confirmed

- **The WhatsApp Help Centre text itself.** faq.whatsapp.com was blocked from the research environment, so the "About HD photos and videos" article is cited but was not read. Its claims are relayed through press coverage.
- **Exact pixel caps.** Meta does not publish them, and the figures above (about 1600 for Standard, about 4096 to 5120 for HD) are third-party measurements.
- **Whether Standard caps portrait images at 1280 or 1600 px tall in current builds.** Sources disagree.
- **The bubble's maximum height or aspect clamp for tall images** on iOS and Android. No measured value was found, and no Meta engineering post covers it.
- **Whether HD became the default for new installs** by Dec 2026. Nothing says so, and all sources describe it as opt-in.
- **A cheap way to settle all of the above:** send 1:1, 4:5, 9:16 and 16:9 test cards with a ruler grid to a two-person group and screenshot them on one iPhone and one Android phone.
