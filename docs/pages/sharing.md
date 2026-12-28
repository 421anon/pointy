---
description: "Send links to what you are looking at, and open read-only views."
---

# Sharing

## Share links

Use **Share** on a step that has a result or is running, an output file or output directory, or a selection of source-file lines. Failed steps do not offer the step-level share action.

A share link:

- opens the folder in a [read-only view](#read-only-views)
- keeps the version you were viewing, rather than following future edits
- can open a particular step, file, directory, or selected lines of text

Your colleague sees the same saved inputs, parameters, and files, with any selected lines highlighted. If the shared file's step has not been built at that version yet, the file opens as soon as the build completes. They need access to the same Pointy instance; sharing a link does not make the folder public.

![The Share button beside an output file.](screenshots/light/output-file-share-button.png)

## Read-only views

A [share link](#share-links) opens a folder at a fixed commit; its URL carries `?commit=`. In such a view you can still browse folders, sort and group the listing, show hidden items, search for steps, read the rollups, and copy share links for built steps and their files. **Run**, **Stop**, and the review controls keep working.

[Step history](steps.md#step-history) shows every change to the step, including those made after the shared commit, and marks the shared version as **Viewing**. You can compare versions or open another commit. Return to the current branch to restore a version.

The shared commit pins the folders and steps, not the instance configuration. [Settings](settings.md) still opens the current settings for everyone on the instance.

Editing, uploading, and organizing are disabled: there are no checkboxes or action bar, no **New** menu, **Link existing**, **Unhide all**, or clipboard controls, no dragging, no **Edit project**, and no inline rename. Step rows offer **Inspect Parameters** instead of **Edit**; folder rows offer neither.

Use **Past · View current** in the status bar to return to the current version.

![A folder opened in read-only mode from a commit-pinned link: editing and organize controls are hidden, step rows offer Inspect Parameters, and the status bar shows Past · View current.](screenshots/light/sharing-readonly-view.png)
