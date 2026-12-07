# Sharing a PNG to WhatsApp from the site with the Web Share API

Research for issue #13 (part of #12). Researched 2026-12-07.

**Question:** Can a page on the static site (Astro on Cloudflare Workers, served over HTTPS) hand a PNG straight to WhatsApp from a phone, so posting the banner takes a tap or two? This covers current iOS Safari and Android Chrome.

## Short answer

- **Yes, on both platforms.** `navigator.share({ files: [pngFile] })` opens the OS share sheet. On iOS 15 and later and on Android Chrome 75 and later, WhatsApp is listed in that sheet as an app that accepts images. Check support with `navigator.canShare({ files })` before calling `share()`.
- **Image, not document:** what WhatsApp receives is a PNG with MIME type `image/png`. On Android it arrives as `ACTION_SEND` with `EXTRA_STREAM`. On iOS WhatsApp's share extension accepts `public.image`. Both are the photo path, so WhatsApp should treat it as an image. No WhatsApp document says outright that a web share lands as a photo and not a document. This needs a test on a real device.
- **Caption:** on Android, Chrome puts `text` (plus `url`) into `EXTRA_TEXT` and `title` into `EXTRA_SUBJECT`, next to the image. Whether WhatsApp uses `EXTRA_TEXT` as the caption is not documented by WhatsApp. On iOS there are first-hand reports that adding text or a title makes WhatsApp take only the text, or makes the share fail. **Do not count on a caption.** Share the file alone, and put the caption on the clipboard or show it for copying.
- **Requirements:** a secure context (HTTPS), a user gesture (transient activation, consumed by `share()`), a permitted file extension and MIME type (`.png` / `image/png` is allowed), and at most 10 files and 50 MiB in Chrome. WhatsApp's own limit for images is 16 MB.
- **Timing:** build the `File` **before** the tap. `share()` must be called while the tap's activation is still live. In current Chromium and WebKit source that window is 5 s, and older WebKit used 2 s. Expensive work between the click and `share()` (render, `fetch`, `canvas.toBlob`) risks a `NotAllowedError`.
- **Fallback:** when `canShare({files})` is false (Firefox desktop, Chrome on Linux, older devices), offer a download (`<a download>` on a same-origin `blob:` URL) and/or copy the PNG to the clipboard (`navigator.clipboard.write([new ClipboardItem({'image/png': blob})])`). WhatsApp's `wa.me/?text=` link only carries text, so it cannot replace either.

## 1. Does file sharing work on current iOS Safari and Android Chrome?

### The API

- `navigator.share(data)` accepts `files`, `text`, `title` and `url`. "To share files, first test for and call `navigator.canShare()`. Then include the list of files in the call to `navigator.share()`." [MDN: Navigator.share()](https://developer.mozilla.org/en-US/docs/Web/API/Navigator/share)
- `canShare()` returns `false` if "Files are specified but the implementation does not support file sharing." [MDN: Navigator.canShare()](https://developer.mozilla.org/en-US/docs/Web/API/Navigator/canShare)
- MDN's list of "usually shareable" types includes `.png` under Image. It adds that "you should always test with `navigator.canShare()`". [MDN: Navigator.share()](https://developer.mozilla.org/en-US/docs/Web/API/Navigator/share)

### Android Chrome

- File sharing shipped in Chrome 75: "Share files with the Web Share API … audio files, images, videos, and text documents." [Chrome 75 release post](https://developer.chrome.com/blog/new-in-chrome-75)
- On Android the Java `ShareServiceImpl` handles the request. Its permitted-extension list includes `"png"`, and it limits shares to `MAX_SHARED_FILE_COUNT = 10` and `MAX_SHARED_FILE_BYTES = 50 * 1024 * 1024`. Each file is checked by name **and** MIME type before it is written to temp storage and handed on. [Chromium: components/browser_ui/webshare/android/.../ShareServiceImpl.java](https://github.com/chromium/chromium/blob/main/components/browser_ui/webshare/android/java/src/org/chromium/components/browser_ui/webshare/ShareServiceImpl.java)
  - So the `File` needs a `.png` name **and** `type: 'image/png'`.
- Chrome builds a standard Android share intent: `ACTION_SEND` for one file, with `setType(params.getFileContentType())`, `EXTRA_STREAM` set to the file URI, and `FLAG_GRANT_READ_URI_PERMISSION`. [Chromium: ShareHelper.java](https://github.com/chromium/chromium/blob/main/components/browser_ui/share/android/java/src/org/chromium/components/browser_ui/share/ShareHelper.java)
  - This is the ordinary "send an image" intent. Android's chooser lists every app that accepts `image/png`, WhatsApp included. WhatsApp's developer FAQ says to use "Android's intent system to send media through WhatsApp". [WhatsApp FAQ: Android integration](https://whatsapp.com/faq/android/28000012)

### iOS Safari

- Safari 15 brought file sharing: "Web Share level 2 enhancements to Web Share enable sharing files from a web page to an app." [WebKit: New WebKit Features in Safari 15](https://webkit.org/blog/11989/new-webkit-features-in-safari-15/)
- It was **not** enabled in iOS 14, even though it worked in the iOS 14 betas. A WebKit engineer confirmed this on the implementation bug. [WebKit bug 198606](https://bugs.webkit.org/show_bug.cgi?id=198606) A related bug says "file sharing isn't supported through `navigator.share` on iOS 14.x". [WebKit bug 234187](https://bugs.webkit.org/show_bug.cgi?id=234187)
- In current WebKit, `Navigator::share` checks the web-share permissions policy, rejects a second share that starts while one is pending (`InvalidStateError`), consumes transient activation, and validates the data. Then a `ShareDataReader` reads the files, and only after that does it call `showShareSheet`. [WebKit: Source/WebCore/page/Navigator.cpp](https://raw.githubusercontent.com/WebKit/WebKit/main/Source/WebCore/page/Navigator.cpp)
  - Unlike Chromium, WebKit's `canShare` does **no** file-type check. It only checks that the file-share setting is on and that the list is not empty.
- WhatsApp's iOS developer FAQ lists **photos (UTI `public.image`)** among the content its Share Extension accepts. Other apps reach it through `UIActivityViewController`, the system share sheet that Safari's Web Share uses. The FAQ gives limits of "up to 30 files at a time" and images capped at **16 MB**, and says "Editing when sharing from another app isn't supported". [WhatsApp FAQ: How to link to WhatsApp from a different app (iPhone)](https://whatsapp.com/faq/iphone/23559013)

### Image vs document

Both platforms pass the file with its image type (Android `image/png`, iOS `public.image`/PNG). That is the input WhatsApp documents for photos, not for documents. WhatsApp's docs do not say what it does with a shared PNG: whether it recompresses it, or whether transparency survives. **Unconfirmed; check on a real phone.** Exporting the banner as an opaque PNG (or JPEG) avoids any transparency issue.

## 2. Does `text` / `title` become the caption?

- **The spec:** `title` "May be ignored by the target", and `text` is "Arbitrary text that forms the body of the message being shared." [W3C Web Share spec](https://w3c.github.io/web-share/) The spec does not say how a target pairs text with files.
- **Android:** Chrome sets `EXTRA_TEXT` to the combined text and URL (`params.getTextAndUrl()`). It sets `EXTRA_SUBJECT` to the title only when the title differs from that text. Both go in the same intent as `EXTRA_STREAM`. [Chromium: ShareHelper.java](https://github.com/chromium/chromium/blob/main/components/browser_ui/share/android/java/src/org/chromium/components/browser_ui/share/ShareHelper.java) Whether WhatsApp turns `EXTRA_TEXT` into the image's caption is **not in WhatsApp's documentation**. Its Android FAQ covers `EXTRA_TEXT` only for plain-text shares. [WhatsApp FAQ: Android integration](https://whatsapp.com/faq/android/28000012)
- **iOS:** there is no first-party statement. First-hand developer reports on Apple's forums:
  - A PNG `File` shared together with a `title` from iOS Safari was treated as text, so the image did not arrive (Facebook, later Instagram). One user hit the same thing with **WhatsApp**, and sending an empty `title: ''` fixed it. [Apple Developer Forums thread 665812](https://developer.apple.com/forums/thread/665812)
  - A native app passing `[title, image]` to `UIActivityViewController` got image and text through to Facebook, Instagram and Telegram, but "only share text on LinkedIn and WhatsApp". [Apple Developer Forums thread 733508](https://developer.apple.com/forums/thread/733508)
- **Recommendation:** call `share({ files: [png] })` with **no `text` or `title`**. To post words with the banner, copy them to the clipboard first and let Ben paste them into WhatsApp's caption field. Or show them on the page with a "copy caption" button. Test on a real device whether Android WhatsApp picks up `text` as a caption before relying on it.

## 3. Requirements

| Requirement | Detail | Source |
|---|---|---|
| Secure context | `share()` and `canShare()` are `[SecureContext]`. HTTPS on Cloudflare works, and so does `localhost` in dev. | [W3C spec](https://w3c.github.io/web-share/), [MDN](https://developer.mozilla.org/en-US/docs/Web/API/Navigator/share) |
| Permissions policy | `web-share` must be allowed. It is allowed by default for top-level pages. A cross-origin iframe needs `allow="web-share"`. | [MDN](https://developer.mozilla.org/en-US/docs/Web/API/Navigator/share), [WebKit Navigator.cpp](https://raw.githubusercontent.com/WebKit/WebKit/main/Source/WebCore/page/Navigator.cpp) |
| User gesture | "If global does not have transient activation, return a promise rejected with a NotAllowedError", followed by "consume user activation". Each tap gives you one share. | [W3C spec](https://w3c.github.io/web-share/), [WebKit: User Activation API](https://webkit.org/blog/13862/the-user-activation-api/) |
| One at a time | A second `share()` while one is pending rejects with `InvalidStateError`. | [MDN](https://developer.mozilla.org/en-US/docs/Web/API/Navigator/share), [WebKit Navigator.cpp](https://raw.githubusercontent.com/WebKit/WebKit/main/Source/WebCore/page/Navigator.cpp) |
| File type | Chrome checks extension and MIME against an allow-list that includes `png`. Name the file `*.png` with `type: 'image/png'`. | [Chromium ShareServiceImpl.java](https://github.com/chromium/chromium/blob/main/components/browser_ui/webshare/android/java/src/org/chromium/components/browser_ui/webshare/ShareServiceImpl.java), [share_service_impl.cc](https://chromium.googlesource.com/chromium/src/+/main/chrome/browser/webshare/share_service_impl.cc) |
| Size / count | Chrome allows at most 10 files and 50 MiB in total (Android: `MAX_SHARED_FILE_BYTES`; desktop: `kMaxSharedFileBytes`). WhatsApp iOS caps images at 16 MB. A banner PNG is far below both. | [Chromium ShareServiceImpl.java](https://github.com/chromium/chromium/blob/main/components/browser_ui/webshare/android/java/src/org/chromium/components/browser_ui/webshare/ShareServiceImpl.java), [share_service_impl.h](https://chromium.googlesource.com/chromium/src/+/main/chrome/browser/webshare/share_service_impl.h), [WhatsApp iPhone FAQ](https://whatsapp.com/faq/iphone/23559013) |
| Errors to handle | `AbortError` means the user cancelled (ignore it). `NotAllowedError` means no activation or the file was blocked. `TypeError` means invalid data or files not supported. `DataError` means the target failed. | [MDN](https://developer.mozilla.org/en-US/docs/Web/API/Navigator/share) |

### How long between the tap and `share()`? Must the file be ready first?

- **Chromium:** `kActivationLifespan = base::Seconds(5)`. The comment says it is "long enough to allow network round trips even in a very slow connection … yet not too long to make an 'unattended' page feel activated." [Chromium: user_activation_state.h](https://chromium.googlesource.com/chromium/src/+/main/third_party/blink/public/common/frame/user_activation_state.h) An older Chrome blog post says "about a second". [Chrome blog: user activation](https://developer.chrome.com/blog/user-activation) The source code is the current value.
- **WebKit:** current `main` has `defaultTransientActivationDuration { 5_s }`. [WebKit: LocalDOMWindow.cpp](https://raw.githubusercontent.com/WebKit/WebKit/main/Source/WebCore/page/LocalDOMWindow.cpp) An older WebKit revision had `2_s`. [WebKit DOMWindow.cpp @3644f1b](https://github.com/WebKit/WebKit/blob/3644f1bb237c11a5e51754fd4a56b041d247ecb6/Source/WebCore/page/DOMWindow.cpp) WebKit's own blog says only "a few seconds, maybe", with each engine choosing its own value. [WebKit: The User Activation API](https://webkit.org/blog/13862/the-user-activation-api/)
- **Implication:** the spec and both engines allow some `await` between the tap and `share()`, but it is a race against a 2 to 5 s clock that varies by version. The safe pattern is to **build the PNG `File` ahead of time** (on page load, or when the banner is rendered) and call `share()` straight from the click handler. Run `canShare({files:[file]})` before the tap too, so the right button (Share or Download/Copy) is shown from the start.
- On iOS, WebKit reads the file *after* consuming activation and before it shows the sheet. A large file therefore delays the sheet, but it does not cost the gesture. [WebKit Navigator.cpp](https://raw.githubusercontent.com/WebKit/WebKit/main/Source/WebCore/page/Navigator.cpp)

```js
// Prepared ahead of time, e.g. after the banner is generated:
const blob = await (await fetch('/banner.png')).blob();        // or canvas.toBlob
const file = new File([blob], 'banner.png', { type: 'image/png' });
const canShareFile = navigator.canShare?.({ files: [file] }) ?? false;

button.addEventListener('click', async () => {
  if (canShareFile) {
    try {
      await navigator.share({ files: [file] });   // no title/text: see section 2
    } catch (e) {
      if (e.name !== 'AbortError') fallback(blob);
    }
  } else {
    fallback(blob);
  }
});
```

## 4. Fallback when sharing isn't available

The fallback is for browsers where `canShare({files})` is false. These include Firefox desktop and older iOS (14 and below). Chrome on Windows, macOS and ChromeOS also implements Web Share with files (the desktop `share_service_impl.cc` covers those platforms). On those systems the native share sheet may appear on desktop as well, and WhatsApp Desktop may or may not be listed there. [Chromium share_service_impl.cc](https://chromium.googlesource.com/chromium/src/+/main/chrome/browser/webshare/share_service_impl.cc)

1. **Download:** `<a download="banner.png" href={URL.createObjectURL(blob)}>`. `download` "only works for same-origin URLs, same-origin `blob:`, and `data:` schemes", so serve the PNG from the site itself or use a blob URL. [MDN: `<a>` download attribute](https://developer.mozilla.org/en-US/docs/Web/HTML/Reference/Elements/a) Ben then attaches the file in WhatsApp Web or Desktop.
2. **Copy image to clipboard:** `navigator.clipboard.write([new ClipboardItem({ 'image/png': blob })])`. It needs a secure context. "Browsers commonly support writing text, HTML, and PNG image data". [MDN: Clipboard.write()](https://developer.mozilla.org/en-US/docs/Web/API/Clipboard/write) In WebKit the write "must be triggered during a user gesture", and `image/png` is the only image type it supports. `ClipboardItem` values may be Promises, so the blob can resolve after the gesture. [WebKit: Async Clipboard API](https://webkit.org/?p=10855), [MDN: ClipboardItem()](https://developer.mozilla.org/en-US/docs/Web/API/ClipboardItem/ClipboardItem) Ben can then paste into a WhatsApp Web or Desktop chat.
3. **Not a fallback for the image:** WhatsApp click-to-chat links (`https://wa.me/?text=urlencodedtext`) only pre-fill text. [WhatsApp FAQ: click to chat](https://whatsapp.com/faq/en/general/26000030) They are still useful for sending the caption or a link to the page.

## Not confirmed / needs a device test

- That WhatsApp on each platform sends a web-shared PNG as a **photo** (compressed, with preview) and not as a document, and what it does with PNG transparency. No WhatsApp document covers this.
- Whether Android WhatsApp uses `EXTRA_TEXT` (from `text`/`url`) as the image caption. Whether the iOS text-drops-image behaviour reported in 2022 and 2023 still happens on current iOS and WhatsApp. These come from developer forum reports, not first-party docs.
- Which iOS release moved WebKit's activation window from 2 s to 5 s. Apple does not announce WebKit change timing (Darin Adler on [WebKit bug 216913](https://bugs.webkit.org/show_bug.cgi?id=216913)).
- Whether a `clipboard.write()` made in the same tap as `share()` still has activation in each engine (call the clipboard write first if you try this).
- MDN's browser-compat tables did not render in the fetched pages, so version support comes from the Chrome 75 post and the WebKit Safari 15 post and bugs.
