// linkArchive-killsticky.js: SingleFile user-script for `linkArchive.sh`; removes overlays before a snapshot is serialized.
// Author: Gwern Branwen
// Date: 2026-12-11
// License: CC-0
//
// Passed to the SingleFile CLI as `--browser-script`; it runs in the page (and all frames) before load, and hooks
// SingleFile's user-script API (<https://github.com/gildas-lormeau/SingleFile/wiki/How-to-execute-a-user-script-before-a-page-is-saved>)
// so that immediately before the DOM is serialized we delete everything that floats over the content:
// cookie/GDPR/consent bars, newsletter/sign-up/app-install/donation popups, modal dialogs & their backdrops, 'sticky' headers/footers.
// In a static snapshot these can never be dismissed, and so they permanently cover the text
// (in the 2026-12 audit of /doc/www/, they were the single largest class of bad snapshot).
//
// Rules:
// 1. `position: fixed` elements are deleted, *unless* they look like the page itself (an 'app shell': a fixed container
//    which covers most of the viewport and holds most of the page's text), in which case deleting it would blank the snapshot.
// 2. `position: sticky` elements are un-stuck (`position: static`), since they are usually legitimate content (table headers, ToCs).
// 3. <dialog open> & [aria-modal] elements are deleted on the same 'unless it is the page' condition.
// 4. 'veils' are deleted: a `position: fixed/absolute` layer which covers the whole viewport with a translucent colour
//    (a modal's backdrop, which dims or greys out the page) is never the page, whatever it contains.
// 5. all of the above also applies inside open shadow roots, where consent managers like to hide their dialogs.
// 6. scroll-locks which modals put on <html>/<body> (`overflow: hidden`, `position: fixed`) are undone, or else the snapshot cannot be scrolled.
(() => {
  const textLength = (element) => (element.innerText || "").trim().length;

  function isThePage(element, pageText) {
    const rect = element.getBoundingClientRect();
    const coversViewport = rect.width >= 0.7 * innerWidth && rect.height >= 0.7 * innerHeight;
    return coversViewport && pageText > 0 && textLength(element) >= 0.5 * pageText;
  }

  // every element, including those inside (open) shadow roots:
  function* allElements(root) {
    for (const element of root.querySelectorAll("*")) {
      yield element;
      if (element.shadowRoot) yield* allElements(element.shadowRoot);
    }
  }

  // the opacity with which an element's background paints over what is beneath it:
  function backgroundAlpha(style) {
    const match = /^rgba?\(([^)]+)\)/.exec(style.backgroundColor);
    if (!match) return 0;
    const parts = match[1].split(/[,\/ ]+/).filter(Boolean);
    return (parts.length >= 4 ? parseFloat(parts[3]) : 1) * parseFloat(style.opacity);
  }

  function isVeil(element, style) {
    if (style.position !== "fixed" && style.position !== "absolute") return false;
    const rect = element.getBoundingClientRect();
    const width = Math.min(rect.right, innerWidth) - Math.max(rect.left, 0), height = Math.min(rect.bottom, innerHeight) - Math.max(rect.top, 0);
    if (width < 0.9 * innerWidth || height < 0.9 * innerHeight) return false;
    const alpha = backgroundAlpha(style);
    return alpha >= 0.15 && alpha < 0.98;
  }

  function killSticky() {
    if (!document.body) return;
    const pageText = textLength(document.body);
    const doomed = [];
    for (const element of allElements(document.body)) {
      const style = getComputedStyle(element);
      if (isVeil(element, style)) {
        doomed.push(element);
      } else if (style.position === "fixed" || element.matches("dialog[open], [aria-modal='true']")) {
        if (!isThePage(element, pageText)) doomed.push(element);
      } else if (style.position === "sticky") {
        element.style.setProperty("position", "static", "important");
      }
    }
    // remove outermost first; descendants of an already-removed element are skipped:
    for (const element of doomed) if (element.isConnected) element.remove();

    for (const root of [document.documentElement, document.body]) {
      const style = getComputedStyle(root);
      if (style.overflow === "hidden" || style.overflowY === "hidden") root.style.setProperty("overflow", "visible", "important");
      if (style.position === "fixed") root.style.setProperty("position", "static", "important");
    }
  }

  dispatchEvent(new CustomEvent("single-file-user-script-init"));
  addEventListener("single-file-on-before-capture-request", () => {
    try { killSticky(); } catch (error) { console.error("linkArchive-killsticky.js:", error); }
  });
})();
