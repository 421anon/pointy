import { canDrawFrame, captureFrameArea } from "./frame-drawing.js";
import { createPageSnapshot } from "./page-snapshot.js";

const snapshots = new WeakMap();

function snapshotFor(frame) {
  const document = frame.contentDocument;
  if (!document) throw new Error("The artifact frame has no document.");
  let snapshot = snapshots.get(document);
  if (!snapshot) {
    snapshot = createPageSnapshot(document);
    snapshots.set(document, snapshot);
  }
  return snapshot;
}

function prepareSoon(frame) {
  setTimeout(() => {
    if (frame.isConnected && frame.contentDocument) snapshotFor(frame).prepare().catch(() => {});
  }, 0);
}

// The browser shows the overlay's crosshair only after the pointermove that reaches the overlay has been handled, so the snapshot starts in a later task. A frame the browser can draw needs no snapshot.
export function prepareArtifactArea({ frameId }) {
  const frame = document.getElementById(frameId);
  if (!frame?.contentDocument || canDrawFrame(frame)) return;
  const armOnFirstMove = () => {
    const overlay = frame.parentElement?.querySelector(".artifact-viewer-capture");
    if (!overlay) return false;
    if (overlay.dataset.prewarming) return true;
    overlay.dataset.prewarming = "true";
    overlay.addEventListener(
      "pointermove",
      () => {
        delete overlay.dataset.prewarming;
        prepareSoon(frame);
      },
      { once: true },
    );
    return true;
  };
  if (armOnFirstMove()) return;
  requestAnimationFrame(() => {
    if (!armOnFirstMove()) prepareSoon(frame);
  });
}

function selectionContext(document, { x, y, width, height }) {
  if (!document) return null;
  const hits = new Set();
  for (const dy of [0.5, 0.25, 0.75]) {
    for (const dx of [0.5, 0.25, 0.75]) {
      const element = document.elementFromPoint(x + width * dx, y + height * dy);
      if (element) hits.add(element);
    }
  }
  const [center] = hits;
  if (!center) return null;

  const headings = document.querySelectorAll("h1, h2, h3, h4, h5, h6, [role=heading]");
  const preceding = [...headings].findLast((h) => {
    const before = h.compareDocumentPosition(center) & Node.DOCUMENT_POSITION_FOLLOWING;
    return (h === center || before) && h.getClientRects().length;
  });
  const svg = center.closest("svg");
  const labelledBy = svg?.getAttribute("aria-labelledby")?.trim().split(/\s+/, 4);
  const label = labelledBy?.map((id) => document.getElementById(id)?.textContent).join(" ").trim();
  const bounded = (text) => [...(text ?? "").replace(/\s+/g, " ").trim()].slice(0, 200).join("");
  const heading = bounded(preceding?.innerText);
  const svgLabel = bounded(label || svg?.getAttribute("aria-label") || svg?.querySelector(":scope > title")?.textContent);
  const classes = new Set();
  if (svg) hits.add(svg);
  for (const element of hits) {
    for (const token of element.classList) {
      if (classes.size === 8) break;
      if (token.length <= 64) classes.add(token);
    }
  }
  return heading || svgLabel || classes.size ? { heading, svgLabel, classes: [...classes] } : null;
}

export async function captureArtifactArea({ frameId, x, y, width, height }) {
  const frame = document.getElementById(frameId);
  const rect = { x, y, width, height };
  const context = selectionContext(frame.contentDocument, rect);
  const { selection, overview, documentSize, selectionRect } = (await captureFrameArea(frame, rect)) ?? (await snapshotFor(frame).captureArea(rect));
  return {
    overview: overview.toDataURL("image/png"),
    selection: selection.toDataURL("image/png"),
    documentSize,
    selectionRect,
    context,
  };
}
