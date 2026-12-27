import { initSidebar } from "./sidebar.js";
import { initScrollTracker } from "./scroll-tracker.js";

const client = document.currentScript;
const search = document.querySelector('meta[name="sourcey-search"]');
search.content = new URL(search.content, location.href).href;
let tracker = new AbortController();
initSidebar();
initScrollTracker(tracker.signal);

function syncScreenshots(root) {
  const dark = document.documentElement.classList.contains("dark");
  for (const image of root.querySelectorAll("img.doc-screenshot")) {
    const src = dark ? image.dataset.darkSrc : image.dataset.lightSrc;
    if (image.getAttribute("src") !== src) image.src = src;
  }
}

new MutationObserver(() => syncScreenshots(document)).observe(document.documentElement, {
  attributes: true, attributeFilter: ["class"],
});

// Only intercept built docs routes. Leave downloads, hash links, reloads and
// other applications on the same origin to the browser.
if (window.navigation && client.dataset.pages) {
  const paths = new Set(client.dataset.pages.split(" ").map((slug) =>
    new URL(`${slug}/`, client.src).pathname
  ));
  navigation.addEventListener("navigate", (event) => {
    const url = new URL(event.destination.url);
    if (!event.canIntercept || event.hashChange || event.downloadRequest !== null ||
        event.formData || event.navigationType === "reload" || !paths.has(url.pathname)) return;

    // Stop Sourcey's smooth TOC scroll on the outgoing page. Otherwise the
    // compositor can apply its last scroll delta after the new page is shown.
    window.scrollTo({ top: window.scrollY, behavior: "instant" });

    // intercept() changes the base URL immediately. Keep the outgoing links
    // usable during a slow fetch, including when leaving the docs root.
    if (new URL(".", url).pathname !== new URL(".", location.href).pathname) {
      for (const link of document.querySelectorAll('#page a[href]:not([href^="#"])')) {
        link.setAttribute("href", link.href);
      }
    }
    event.intercept({
      scroll: "manual",
      async handler() {
        const next = await loadPage(url, event.signal);
        if (event.signal.aborted) return;
        if (!next) return location.reload();

        const update = () => {
          if (!event.signal.aborted) showPage(next, event);
        };
        if (document.startViewTransition && !matchMedia("(prefers-reduced-motion: reduce)").matches) {
          await document.startViewTransition(update).updateCallbackDone;
        } else {
          update();
        }
      },
    });
  });
}

async function loadPage(url, signal) {
  let html;
  try {
    const response = await fetch(url, { signal });
    if (!response.ok || response.redirected) return null;
    html = await response.text();
  } catch (error) {
    if (signal.aborted || error instanceof TypeError) return null;
    throw error;
  }

  // A template is inert: no scripts or light-mode noscript images run/load.
  const template = document.createElement("template");
  template.innerHTML = html;
  const next = template.content;
  const page = next.querySelector("#page");
  // A new deployment may need different styles or client code.
  if (!page || next.querySelector("script[data-build]")?.dataset.build !== client.dataset.build) return null;
  page.querySelectorAll("script, noscript").forEach((node) => node.remove());
  document.adoptNode(page);
  syncScreenshots(page);
  const first = page.querySelector("img.doc-screenshot");
  if (first) {
    // Don't hold up text for slow, missing or below-the-fold images.
    await Promise.race([
      first.decode().catch(() => {}),
      new Promise((resolve) => setTimeout(resolve, 200)),
    ]);
  }
  return { next, page };
}

function showPage({ next, page }, event) {
  const sidebar = document.querySelector("[data-sourcey-sidebar-scroll]");
  const previous = { tab: sidebar.dataset.sourceySidebarTab, top: sidebar.scrollTop };
  tracker.abort();
  tracker = new AbortController();
  // Keep the controls and dialog that Sourcey's document-wide handlers own.
  for (const id of ["theme-toggle", "search-open", "search-open-mobile", "search-dialog"]) {
    page.querySelector(`#${id}`).replaceWith(document.getElementById(id));
  }
  document.title = next.querySelector("title").textContent;
  const metadata = 'link[rel="canonical"], meta[name="description"], meta[property^="og:"], meta[name^="twitter:"], style[data-page]';
  document.head.querySelectorAll(metadata).forEach((node) => node.remove());
  document.head.append(...next.querySelectorAll(metadata));
  syncScreenshots(page); // The user may have toggled the theme during decode.
  document.getElementById("page").replaceWith(page);
  initSidebar(previous);
  event.scroll();
  initScrollTracker(tracker.signal);
}
