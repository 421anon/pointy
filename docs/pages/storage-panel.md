---
description: "See how much disk and cold storage step outputs use, and freeze, rewarm, or delete old revisions."
---

# Storage panel

Open **Storage** from the drive icon in the bottom status bar to see how much space built step outputs take on this server and, when configured, in cold storage.

![The Storage panel open above the status bar, showing warm quota and cold storage bars, steps grouped by size, and an expanded step with its revision actions.](screenshots/light/storage-panel.png)

## Warm and cold capacity

The panel header shows compact capacity meters next to the **Storage** title. Hover a meter for its full description:

- **Warm storage** counts everything this notebook stores: step outputs, uploaded and downloaded files, certificates, and the tools those paths need. On a filesystem, the bar compares those bytes against them plus the filesystem's free space; on a quota, it compares the quota's reported used bytes, or else the kept bytes, against the quota total, so freezing or deleting outputs frees quota immediately.
- **Cold storage**, marked with a snowflake, appears only when your administrator configured a cold storage provider. When the provider reports available space, the meter shows a capacity bar; otherwise it shows your cold bytes without a bar. Its tooltip explains freezing and rewarming.

**Freezing** and **Rewarming** show how many bytes have moved out of the total for active transfers in each direction. These totals cover the whole notebook, even when you filter the list. Choose **Freezing** or **Rewarming** in the toolbar to see the steps copying files in that direction.

Space is measured from the NAR sizes Nix records for each path the notebook keeps. A row's size is what its output keeps beyond its inputs, so an upload row includes its uploaded files rather than the small link to them; paths shared with unrelated steps count on each row. A path the provider resolves to a dataset of its own counts on that dataset, and one it resolves to a different dataset is a pointer that adds no warm bytes; a dataset reported entirely offloaded counts no warm bytes either. **Checked** shows when Pointy last finished checking storage state.

## Steps and revisions

Below the header, Pointy lists every step that still has built output revisions in the store, ordered by the larger of each step's warm and cold bytes so frozen steps stay easy to find.

Each step row shows its total local bytes, cold bytes (when cold storage is enabled), and revision count. A step row shows active freeze or rewarm progress even when it is collapsed. Click a step's id to open its output page, or expand the row to inspect individual revisions:

- the short Git commit hash and how long ago it was committed
- the step's historical name (when it differs from the current name)
- the output kind: **derived**, **download**, or **upload** (including scratch wraps)
- its local and cold sizes

When Pointy opens a large repository for the first time, it scans Git history in the background and shows scan progress at the top of the panel.

Choose **History** under a step's name to open [Step history](steps.md#step-history), including for a removed step that still has stored outputs. Storage counts distinct outputs; History shows changes to the step, including edits that produced the same output or have no output left. Deleting a stored output does not erase the Git history.

## Freezing, rewarming, and deleting outputs

Each row's actions are visible at muted contrast and brighten on hover or focus; they stay visible on touch screens. Use them to:

- **Freeze** (when cold storage is enabled) moves local output files to cold storage. On a step row, it freezes every revision whose files are still local, one after another; on a revision row, it freezes that revision. A revision whose rewarm failed has little or nothing left to freeze; a revision whose freeze failed stays local with its error message and can be frozen again. Progress appears on the row while files move, and the cold watch reports a transfer again after the server restarts mid-freeze; revisions of a step-level freeze that had not started yet when the server restarted stay local and need Freeze again.
- **Rewarm** (when cold storage is enabled) copies a frozen or failed revision's files back to this server. On a step row, it sends one `POST /storage/onload-step` request that rewarms every cold or failed revision of that step, the same single-request pattern as step-level Freeze.
- **Delete** permanently removes a revision's output from this server — and, when it has files in cold storage, removes its cold copy too — after asking for confirmation. The revision leaves the panel as soon as the server accepts the delete, and its files are removed in the background; if they cannot be removed, the revision comes back with the reason on its row. A delete is final for this notebook: with `POINTY_STORE_RELEASE_COMMAND`, Pointy records every deleted path in a durable released set, removes the revision and its bytes from the panel, capacity, statuses, and output endpoints, and releases the paths to the shared store. A later Run of the step roots the output again and removes it from the released set, restoring it without rebuilding. Other notebooks keep their view and their bytes until they release the paths too. The confirmation shows **Frees up to** the bytes only that revision keeps and explains what happens to its files: derived output can be rebuilt, downloaded files can be fetched again while the source lasts, and uploaded files would have to be uploaded again.
- **Freeze old** and **Delete old** on a step row act on every revision except the current one; Delete old also keeps uploads. After confirmation, the panel sends all listed revisions in one request. Every listed revision shows as in progress until the server answers; a revision the server refuses stays listed, and a notification gives its reason.

Freezing, rewarming, and deleting are disabled while a running or queued job reads or builds any of the revision's own paths. The row names the blocking step. An older revision stays available if no active job needs it. If Pointy cannot read an active job's inputs, these actions remain disabled until it can check them or the job ends.

For opening individual frozen files or rewarming frozen inputs before a run, see [Outputs](outputs.md#browsing-output-files). For cold storage configuration and provider setup, see [Storage](storage.md).
