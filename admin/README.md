# Studio

Open `/admin` to see upcoming classes, sales, the pages that make up the site, and shared blocks. Use **⌘ K** or **Ctrl K** from any screen to find a page, block, section, class or action. Use the arrow keys to move through results and Escape to go back. On a phone, tap the search icon.

## Publish a change

1. Open a page and select a section in the preview. Selecting a shared section opens its source. The editor shows which pages use it.
2. Write with the rich text toolbar or switch to source. The formatting vocabulary includes bold and italic text, links, lists and paragraphs. Use the photo picker for a supplied image or a new upload. Preview at phone and desktop widths.
3. Check the save status. **Saved on device** means a local copy is waiting for a server receipt. **Draft synced** means the server accepted that version. **Keep tab open** calls for a manual download if the connection or device storage cannot recover.
4. Review the merged draft before publishing. Changes from another tab can require a second review. Publishing a shared block updates every use. **Make reusable** can link exact copies or create a new block from one section.
5. Open **Version history** to compare previous content and restore a page, block or site. Reread the current version after a conflict. A restore respects occupied class dates.

## Frame a photo

### Choose the shape of one image in a draft

Open **Choose image** in a gallery. **Match photo** sets the proportions
and allows enough height for the widest column in the current theme. It is
the default for a new gallery image and for a replacement when the current
frame already fits. **Keep frame** previews the new photo in the existing
shape. Studio starts there for custom crops, story images and product cards.
Both choices respect a saved focus or zoom.

You can upload a photo or search the library by filename or page. Check
the caption after replacing a photo. **Undo** brings back the previous
photo and size together, preserving independent caption edits.

To repair an existing crop, choose **Use photo ratio**. If the photo fits
at the current width but could reach its height limit on a larger screen,
look under **Frame size**. Preview the draft and publish when ready.

### Adjust a photo wherever it appears

Find photos by filename or page in **Media**. Choose **Adjust framing** on
a photo or beside its image field. Select a page to compare the published
phone, tablet and desktop crops. If a page uses a photo twice, choose the
occurrence in reading order. **This section** uses the current draft preview.
Sample shapes are also available for trying other compositions.

Select a preview to outline the visible area on the original. Tap a subject
or drag the focus point, then adjust zoom. Arrow keys move the point by one
percent. Hold Shift for ten percent. **Show whole photo** keeps the full
image visible with space around it as needed.

**Save framing** changes every use of the photo immediately. It leaves the
file, captions and unfinished section drafts intact. If someone else saves
first, compare the new crop before choosing **Use saved** or **Keep my edits**.
**Version history** can restore the framing for a single photo.

## How drafts work

The rich editor binds ProseMirror to Yjs. Other fields and repeatable rows share the document. A deterministic seed lets two offline tabs start with the same content. Local journals have independent keys per client and generation. Tabs exchange changes through BroadcastChannel. The authenticated server reconciles clients through conditional reads and version-checked writes. Yjs merges the changes in the browser.

Each write carries its source revision and the last known draft fingerprint. The server checks the editor envelope and the target before replacing a draft. The browser validates and decodes the Yjs update in a disposable document before merging it. A conflict triggers a fresh read. A delayed receipt cannot clear newer work. Damaged copies can be downloaded, and archiving a damaged shared draft requires confirmation.

An editor draft is limited to 1 MiB, including the Yjs state and plain field copy. Break long work into smaller sections. Clearing browser storage can destroy unsynced work. Download a copy if saving is interrupted. Devices sharing a browser profile share its local drafts. Use separate profiles on shared computers.

## Storage and operations

Run one writer per site. The server seeds `site.json` only when absent. Checkpoint the entire state directory, including `site.json.history-v1/`, drafts, uploads, venues and operational ledgers. Keep the matching master key in separate protected storage. Version history records published site content. File deletion, business records and third-party effects require their own backups and recovery procedures.

The site lock serializes publication and schedule admission. Publication compares the current file and source version, checks that the proposed JSON can be read back, snapshots the previous bytes and writes a synced temporary file. It atomically renames the file and syncs the containing directory. Never force a reseed over a running editor. An out-of-band change blocks publication until an operator reconciles the file and reloads the server.

## Private rehearsal

Use a dedicated deployment and require sign-in at the reverse proxy for the **entire origin**, including media, fonts, editor and API paths. Studio has its own administrator password. Do not put the preview on a production host or share its data directory or credentials with a connected instance.

| Setting | Purpose |
| --- | --- |
| `SWW_STAGE=showcase` | Use a local catalogue, disable provider writes and background delivery, and keep edits under `SWW_DATA_DIR/showcase/`. |
| `SWW_PREVIEW_NAME` | Optional short Studio badge label. The default is “Private”. |
| `SWW_SITE_DIR` | Read-only template with site content, `preview-catalogue.json` and optional `assets/`, `fonts/` and `site.css`. |
| `SWW_DATA_DIR` | Private writable directory, separate from the template. |
| `SWW_MASTER_KEY_FILE` | Path to a dedicated, single-line 64-hex-character storage key. |
| `SWW_ADMIN_PASSWORD_FILE` | Path to a separate, single-line editor password. |
| `BASE_URL` | Exact browser origin, including HTTPS. |
| `SWW_SYSTEMD_SOCKET=1` | Accept one inherited Unix stream socket. For local TCP testing instead, omit this setting and specify `SWW_BIND=127.0.0.1` and `PORT`. |

Use a local example catalogue like the following. The ticket selector matches `priceIds` on an `upcomingClasses` section with the feed. Place dates in a `scheduleClass` section.

```json
{"data":[{"name":"One seat","metadata":{"sww_seats":"1"},
  "default_price":{"id":"price_preview_one","type":"one_time","unit_amount":9500,"currency":"gbp"}}]}
```

Use only synthetic `price_preview_` identifiers. Review dialogs stay in the browser. A server allowlist limits writes to local Studio edits, uploads, layouts, schedule management and venues. Keep outbound network access disabled for this service. The server refuses a stored integration credential bundle in showcase mode.

## Develop

Run `npm ci` and `npm run build` in this directory. Check in the generated `editor.js` and `NOTICE.txt`. The Haskell build embeds those assets, CSS, scripts and the local Studio font, so it needs no npm install or asset server. The separate `ts/` package is a client for the native layout API.

Run `SWW_SERVER="$PWD/../result/bin/swwstructor-server" npm test` after building the repository's server. Tests create disposable sites with temporary credentials and use a local Chromium executable. Linux socket activation coverage uses `systemd-socket-activate` when available.

Set `WEBKIT` to a Playwright WebKit launcher to run the framing tests on
that engine as well. If it requires a different Playwright release, point
`WEBKIT_PLAYWRIGHT` at the matching package directory.
