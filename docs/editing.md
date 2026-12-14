<!-- SPDX-FileCopyrightText: 2026 Edward Kmett
SPDX-License-Identifier: BSD-2-Clause OR Apache-2.0 -->

# Editing

Open a directory to work on its files, or pass filenames to put them directly
on the desktop:

```sh
hide .
hide src/Main.hs src/Library.hs
```

With no argument, the editor finds the nearest enclosing Cabal package, falling
back to the current directory. A directory argument takes precedence. Opening a
package also opens its `.cabal` file; with several package files, the editor
prefers the directory namesake, then the first alphabetically. Explicit source
files stay selected.

## Your first session

[Install hide](install.md) first, then change to a directory containing files
that you want to edit and run `hide .`. From the hide source checkout, use
`cabal run hide -- .` instead. Add `--window` or `--web` before the directory
to choose a native window or browser. The default display is your terminal.
You can edit and save without HLS, a project compiler or an agent provider.

1. **Open a file.** The Files pane shows the directory you opened. A Cabal
   package file may already be open. Choose **File > Open** (F3), select a file
   and choose **Open**. The picker starts with the `*.hs` filter. For another
   file type, replace the filter in **Name** with the filename and press Enter.
   To start with a blank buffer, choose **File > New**.
2. **Make an edit.** Click in the source window and type. A star in its title
   marks unsaved edits. **Edit > Undo** reverses the edit. To find text, choose
   **Search > Find**, enter the text and press Enter.
3. **Save.** Choose **File > Save** (F2). For a new buffer, enter a filename
   in **Save file as** and press Enter. The title star clears after a
   successful save. Use **File > Save as** to write to a new filename.
4. **Finish.** Choose **File > Close** to close a source window, or
   **File > Exit** to end the session. If prompted about unsaved edits, choose
   **Save**, **Discard** or **Cancel**. See [sessions](sessions.md) for how to
   detach and return later.

Click menu names, or press F10 and use the arrows and Enter. Escape cancels a
menu or dialog. Press **F1** or choose **Help > Contents** to open Help. Press
**F6** to cycle back to your source window, or click it.
On some keyboards, function keys need Fn/Globe. Menu actions remain available
when the operating system or browser reserves a shortcut.

In the browser, press Escape, then Tab or Shift+Tab to move from the editor
to the first or last available toolbar control. Use Tab from the toolbar to
reach the editor again.

Once you can open, edit and save, continue with [Haskell language tools](haskell.md)
for types and diagnostics, [running and debugging](running.md) for your first
build, or [conversations](conversations.md) to configure an agent.

## Files and directories

**File > Open** (Ctrl+O or F3; ⌘O on Mac) opens the file dialog. Enter a
name or wildcard filter, select a file and choose Open. **File > New**
(Ctrl+N; ⌘N on Mac) starts an unnamed buffer. Double-click a directory to
browse into it, or a file to open it, including in a mouse-enabled terminal.
The file list grows with the display, giving long names more room and showing
more entries at once. Arrow keys select entries; Left/Right change columns and
Page Up/Down change pages. The footer shows the path, size and local modification
time. **Change dir** uses the same picker.

**Ctrl+B** (⌃B in the Mac window), or **Tools > File tree**, toggles the
Files pane. Expand directories to browse their contents and open files from the
tree. Drag the divider to make room for long names; adjacent windows follow it.
Unsaved filenames appear in red and return to normal after saving or undoing the
change. Files shows a green `+` when there are inserted lines and a red `-` when
there are deleted lines. Buffer window titles keep the green `+n` and red `-n`
counts since opening or the last save. Changing an existing line counts as
one removal and one addition. Split views share these counts; unnamed buffers
show them in their titles too. Saving establishes a new baseline.

Right-click a saved file in Files and choose **Rename…**. Its basename is
selected for replacement. Rename keeps open buffers, their selections and undo
history, and refuses an occupied destination or affected unsaved edits. If the
file changes while the form is open, reopen Rename. This action renames regular
files within the same directory; directory moves remain a separate operation.

**File > Change dir** changes the working directory and refreshes Files without
closing open buffers. Enter browses into the selected directory, Browse opens
a typed path, and OK accepts the displayed directory.

## Export a buffer copy

Choose **File > Export buffer copy…**, or right-click in a source editor and
choose **Export buffer copy…**, to export the current buffer. The copy includes
unsaved edits, preserves text line endings and exports binary buffers byte for
byte. Unnamed buffers use their suggested filename or a default name. Exporting
does not save the buffer, clear its unsaved state or change the file on disk.

In a browser, use the **Download** link above the editor. Click it to download
the snapshot, or drag it to another application in Chromium where supported.
The link remains available when the destination cannot receive the drag.
**File > Download** also downloads the current buffer directly.

In the native macOS window, wait for the snapshot to become ready, then drag the
source window's title to the desktop, Finder or another application. This exports
a copy. Editing, moving, resizing or changing the source window invalidates the
prepared gesture; choose Export buffer copy again. Other native frontends and
text terminals use an optional [file drag helper](configuration.md#terminal-file-drag-helper),
which opens a separate window to drag from. The export is prepared on the
connected frontend, including when the editor runs over SSH.

Snapshots are limited to 16 MiB. Native and helper frontends retain at most four
copies until the frontend closes, allowing the receiving application to finish
reading them. Right-clicking a file in Files and choosing **Export saved copy…**
continues to export its saved disk contents.

## Sidebar sections

An overflowing sidebar shows a scrollbar even when it does not have focus.
Click **↓ N more sections** above the list to reach the next section below the
viewport. The mouse wheel scrolls without moving focus.

With the sidebar focused, **Ctrl+Up/Down** selects the previous or next section
header; **Home/End** selects the first or last row. These are the
`hide.sidebar.previous-section`, `hide.sidebar.next-section`,
`hide.sidebar.first` and `hide.sidebar.last` commands in the `sidebar` binding
context. Resizing or collapsing a section keeps the scroll position inside the
remaining list.

## Cabal packages

The sidebar shows each `.cabal` package in the selected directory as a separate
root beside Files and Agents. Expand a package to browse its library, executable,
test and benchmark targets, then expand a target to open its source files.
Right-click the package name to open its package description. For component
actions, including Debug and GHC Test/Benchmark, see
[running from the sidebar](running.md#compile-make-run).

Right-click a package or component and choose **Inspect** to browse its
components, source declarations and warnings. Select a row and use **Open** to
follow it. View links and **Back** stay in the same window; **More…** advances
through long lists. A changed package invalidates its continuation pages.

Source entries follow Cabal declarations, including common stanzas and conditional
source directories. A `?` marks conditional entries; multiple existing candidates
expand into their paths. Generated, virtual and missing sources remain visible,
but entries without an available file are gray.
Opening a source reuses an existing buffer, preserving unsaved edits.

Package descriptions refresh after changes on disk. Discovery currently covers
the selected directory; it does not require a build or a Cabal plan.

## Documentation and links

Press **F1** or choose **Help > Contents** to open the bundled
[editor guide](README.md). Click a colored link such as
**Install hide** to open that Markdown document in Help. Press **Tab** or
**Shift+Tab** to select the next or previous link in Help and **Enter** to open
it. Relative links follow from the document you are reading, including links
back up to its parent folder. Drag across a link to select its text without
opening it.

Web links open in your browser. Right-click a linked screenshot and choose
**Open** to view it. In Files, **Open externally** hands a supported file to
the connected frontend; the ordinary file action chooses its editor window. In a browser session, external links and images open in a new tab;
if popup blocking prevents that, click **Open link** above the editor.
Linked Markdown and transferred images/PDFs are limited to 8 MiB each.

[![The Installation link in Help, with its Open context menu.](site/screenshots/documentation-links.png)](site/screenshots/documentation-links.png)

## Images

![An alpine lake open in an image window.](site/screenshots/png-view.png)

Open an image from Files, the file dialog or the command line, or drop it into
the editor. PNG and JPEG files open in an image window, fitted to its size.
JPEGs follow their EXIF orientation. Press **F** to fit again, **1** for actual
size, or **+** / **−** to zoom. Screen readers in the browser and on macOS expose
**Fit Image**, **Actual Size**, **Zoom In** and **Zoom Out** on the image. The
wheel zooms; arrow keys and dragging pan. Resize or tile it like a source window.

Metal, Vulkan and browser frontends keep the image crisp over the optional CRT
filter. Other windows, menus and dialogs cover it normally. In a text terminal,
the window shows its name, dimensions and an **Open externally** link. That link
opens through the connected frontend, including when the editor runs over SSH.

The viewer reads the saved image without changing an open buffer. It accepts files
up to 16 MiB, 4096 pixels per side and four megapixels. Image windows share a
64 MiB decoded-pixel budget. Private images follow the same streamer and agent
visibility rules as other protected content. Session recovery retains a short
unavailable-image description; reopen the file to load its pixels again.

## Buffer views

The section at the bottom of **Window** changes how the selected source window
displays its contents:

- **Current** shows the editable file with deleted text hidden.
- **Changes** includes deleted originals in red and additions in green.
- **Only Changes** keeps two unchanged lines around each changed region and
  folds the rest behind omission markers.
- **Side by Side** aligns saved text on the left and current text on the right.
  Red and green blank regions show where the other side has no corresponding
  line. Drag the center divider to give either side more room.
- **Markdown** renders headings, lists, tables, links and code blocks in `.md`
  and `.markdown` files. It shows the current buffer, including unsaved edits.

Click a view name to change this window. Click its radio control, or highlight
the row and press Space, to choose the default for newly opened buffers. The
default is saved in the existing THC configuration; other open windows keep
their views. Split views share edits and undo history but can use different views.

[![Window menu with per-window view choices and a separate default radio control.](site/screenshots/window-views-menu.png)](site/screenshots/window-views-menu.png)

[![Unsaved changes to Frontend.hs aligned side by side with a draggable divider.](site/screenshots/side-by-side.png)](site/screenshots/side-by-side.png)

Deleted text and the saved side can be selected and copied. The editing caret
stays in current text; Cut removes only selected live text and does not delete
lines hidden by Only Changes. Right-click a changed region and choose
**Revert this change** to restore its originals and remove its additions in one
undoable operation. Saving establishes a new baseline and clears the change view.

### Reading Markdown

Open a Markdown file and choose **Window > Markdown**. Select and copy the
rendered text, or follow links relative to the file's location. **Options >
Preferences > Wide section titles** applies here as it does in Help. In
**Current**, the file keeps its Markdown syntax and normal source highlighting.

The Markdown view is read-only. Switch back to **Current** to edit; your source
cursor, selection and scroll position are preserved. You can also split the
window, keeping Current in one half and Markdown in the other. Edits refresh
the preview in the background. Both windows share the same file and undo history.
Resizing or refreshing the preview clears its rendered selection; it does not
change your source selection.

[![The editing guide open as Markdown source and a rendered view, with wide section titles.](site/screenshots/markdown-view.png)](site/screenshots/markdown-view.png)

## Text and selection

Type to insert text. Hold Shift while moving to select it, or drag with the
mouse. The Mac column below describes the native window and browser:
⌃ Control, ⌥ Option, ⇧ Shift and ⌘ Command. Text terminals use the Windows/Linux bindings when their
emulator forwards them; Command shortcuts belong to the terminal app.
**Options > Preferences** can display Mac modifier symbols in text-mode key
labels. It keeps the actual Control/Alt bindings; it does not remap them to
Command. The choice is saved in [configuration](configuration.md).

Mac shortcuts follow [Apple’s modifier order](https://developer.apple.com/design/human-interface-guidelines/keyboards):
Control, Option, Shift, Command (⌃⌥⇧⌘). Symbols are joined without plus signs,
so redo is ⇧⌘Z and Replace is ⌥⌘F. Return is the main key labeled Enter on
Windows keyboards; Esc cancels. Shortcuts written with Ctrl or Alt elsewhere in
this guide still mean Control or Option on Mac, unless a Mac alternative is given.
Command is a separate key. See [keybinding configuration](configuration.md#keybindings)
to replace or unbind commands, reload the bindings and inspect the effective map.

| Action | Windows / Linux | Mac |
| --- | --- | --- |
| Move by word | Ctrl+← / Ctrl+→ | ⌃← / ⌃→ |
| Select by word | Ctrl+Shift+← / Ctrl+Shift+→ | ⌃⇧← / ⌃⇧→ |
| Copy / cut / paste / select all | Ctrl+C / Ctrl+X / Ctrl+V / Ctrl+A | ⌘C / ⌘X / ⌘V / ⌘A |
| Undo / redo | Ctrl+Z / Ctrl+Shift+Z (Ctrl+Y) | ⌘Z / ⇧⌘Z |
| Start / end of file | Ctrl+Home / Ctrl+End | ⌃Home / ⌃End |

Ctrl+Insert, Shift+Delete and Shift+Insert also copy, cut and paste. Split views
share text and undo history; each view keeps its own cursor and selection.
UTF-8 text retains its line endings, including CRLF. Combining sequences and
joined emoji move and delete as complete graphemes; your terminal or selected
frontend supplies their appearance.

Choose **ACP** or **Copilot** from the **Provider** dropdown in
**Options > Autocomplete** for inline suggestions. Choose **Off** to disable them.
Click the field or press Enter to open it, use the arrow keys to choose, and
press Enter to select or Escape to cancel.

| Action | Windows / Linux | Mac |
| --- | --- | --- |
| Request a suggestion | Alt+\ | ⌘\ |
| Previous / next alternative | Alt+[ / Alt+] | ⌘[ / ⌘] |
| Accept all / next word | Tab / Alt+→ | Tab / ⌥→ |
| Dismiss | Escape | Escape |

Holding Alt (⌥ on Mac) alone for a second requests a suggestion in a native
window or browser. Modifier-only holds are unavailable in text terminals.
The explicit Mac completion shortcuts also work in the browser; Option remains
available for composed text. HLS identifier completion is a separate action on
Ctrl+Space (⌃Space), subject to OS shortcut interception.

Syntax highlighting follows the filename. Haskell, C, C++, Cabal files and over
100 other languages use Skylighting's language definitions. New unnamed text
buffers start with Haskell highlighting; unknown extensions use plain text.
Colors update in the background after edits; the current text remains visible
while coloring is pending. A slow coloring job leaves plain text until the next
edit, and results from older text are discarded.

The native window and browser use the system clipboard. Text terminals keep an
editor-local clipboard and request a system clipboard write through OSC 52 on
Copy and Cut. Whether that reaches your system clipboard depends on the terminal.
Use the terminal's paste command for external text. See
[frontend controls](display.md) for browser shortcut differences and clipboard
permissions.

## Search

| Action | Windows / Linux native window or terminal | Mac native window |
| --- | --- | --- |
| Find / replace | Ctrl+F / Ctrl+H (Ctrl+R) | ⌘F / ⌥⌘F |
| Next / previous match | Ctrl+L / Ctrl+Shift+L | ⌘G / ⇧⌘G |
| Go to line | Ctrl+G | ⌃G |

Find and Replace share a dialog: click either tab or press Ctrl+Tab (⌃Tab) to
switch without losing the search or replacement text. The corresponding
Find/Replace shortcut also switches tabs. Search is literal and case-sensitive;
Replace changes one match.

[![Find and Replace tabs with both search and replacement text.](site/screenshots/find-replace.png)](site/screenshots/find-replace.png)

In the browser, Ctrl+G / Ctrl+Shift+G (⌘G / ⇧⌘G on Mac) find the next and
previous matches; use **Search > Go to line** for a line number. Browsers retain
Ctrl+R (⌘R on Mac) for Reload,
and native Mac ⌘H keeps Hide. F3 still opens files. Embedded terminals retain
control keys while the terminal has focus; native Mac menu shortcuts still
invoke their editor commands.

## Windows

Use **Window > Split vertically** or **Split horizontally** to keep two parts
of a file visible. A split is another view of the same file, so an edit or Undo
in either window appears in both.

[![Two views of Buffer.hs, split horizontally with independent scroll positions.](site/screenshots/split.png)](site/screenshots/split.png)

Drag a title to move a window, a frame edge to resize that side, or the
bottom-right corner to resize both dimensions. **Window > Tile** arranges
windows alongside one another; **Cascade** staggers them. **F5** zooms the active
window. During a move or resize, arrows move, Shift+arrows resize and Enter
finishes. Escape restores all windows affected by the drag.

Touching edges stay together when you drag a title or move a divider. Equal sides
share the divider; a smaller window whose whole side touches the edge moves with it. Once
that window reaches a desktop boundary, its outer edge stays there and further
divider movement resizes it. The same rule carries a chain of touching windows.
Partial overlaps stay independent, and a diagonal corner drag breaks the contact.

Windows touching a desktop edge grow with that edge when the desktop grows.
Floating windows keep their position and size. Dragging a title preserves size
while there is room, then shrinks the window against the desktop or dock boundary.
Files and Messages remain the boundaries for adjacent windows.

| Action | Windows / Linux | Mac native window |
| --- | --- | --- |
| Next / previous window | Ctrl+Tab (F6) / Ctrl+Shift+Tab | ⌃Tab (F6) / ⌃⇧Tab |
| Activate numbered window | Alt+1…9 | ⌥1…9 |
| Zoom | F5 | F5 |

Drop a window's title bar onto another title bar to group them into tabs. The
receiving bar highlights before release. Click a tab to select it; drag it out
of the bar to return it to a separate window. Drag the spare title-bar border
to move the group. Escape cancels a drag.

Resize, zoom and tile operate on the whole group. Each member retains its buffer,
selection, undo, terminal or conversation. Closing a tab closes only that member.
The title-bar arrows scroll crowded tabs; the sidebar and numbered-window
shortcuts still select any member. Session recovery keeps the groups and selected
tabs. Pinning a terminal detaches it into the bottom panel.

Each editor and Messages window has a stable number.

**Alt+Tab** cycles the menu, Files, windows and Messages; Shift reverses it.
Some operating systems reserve this shortcut. Click the destination or use the
window shortcuts when the OS intercepts it.

## Menus and dialogs

**F1** opens the bundled guide. Press **F10** to enter the menu bar, then use
arrows or letter mnemonics.
The status bar describes the highlighted action. Its key labels are clickable.
**Help > About hide** identifies the application as a Haskell IDE; **F1** opens
**hide Help**. On macOS, **Haskell > Settings…** (⌘,) opens
**Options > Preferences**, and **Haskell > About Haskell** opens the same About
dialog. The native menu bar provides ⌘ shortcuts. Other Control bindings remain Control; ⌘ is not a universal substitute. Function keys may need Fn/Globe.

Right-click the macOS Dock icon to use **Editor windows** above **Options**.
The list includes open editor views and docked terminal tabs, checks the selected
view, and follows title changes. Choosing a row focuses that view and restores a
minimized native window. Rows are unavailable while a dialog or human question
owns input.

[![File popup menu with Open selected in green and native Mac shortcuts.](site/screenshots/file-menu.png)](site/screenshots/file-menu.png)

Tab and Shift+Tab (⇧Tab on Mac) cycle dialog controls. Enter (Return on Mac)
accepts and Escape (Esc) cancels.
Ctrl or Alt plus a button's marked letter activates it. In the native Mac
window, use Control with the letter; Option keeps its text-entry role. Dialogs also accept
Alt+Tab for focus traversal. Mouse buttons activate when released over the
button; releasing outside cancels the click.

## Save, close and external changes

**F2** or **Ctrl+S** (⌘S on Mac) saves. **File > Save as** (⇧⌘S) writes
under a new name and refuses to replace an existing destination. **Alt+F3**
(⌘W) closes the current window; **Ctrl+Q** or **Alt+X** (⌘Q) exits. Closing the
last view of a changed file, or exiting with changed files,
asks what to save. **File > Exit** ends the editor session. To leave the desktop
running, detach and use `hide --resume` later; **Ctrl+]** detaches from the
terminal frontend. See [sessions](sessions.md) for the other frontends.

Saving replaces the file atomically. Background file reads can finish against the
previous version while new opens see the saved version, including on Windows. The
save still checks its disk baseline before replacement and refuses a detected
conflict. Windows saves also support long directory paths; the temporary file
stays beside the destination so replacement remains atomic.

A title star means the buffer has unsaved edits. The branch badge's star means
saved changes in Git; saving a buffer can clear one while setting the other.

The editor watches open files and expanded directories. A clean buffer reloads
when the file changes on disk, retaining Undo. If the buffer also has edits, or
the file was deleted, the editor keeps the versions and offers:

| Choice | Effect |
| --- | --- |
| Compare | Inspect the editor, last-saved and disk versions |
| Reload | Use the disk version |
| Keep | Keep editing your version without overwriting the disk file |
| Save as | Write your version under another name |

**File > Disk changes** reopens the conflict. Keep does not accept the new disk
contents as a save baseline: the next Save still checks the conflict. Repeated
observations of the same change do not repeatedly interrupt you. These checks
also apply after Git operations and conversation edits.

## WordStar keys

Select WordStar under **Options > Preferences**, or start with `--wordstar`.

| Action | Windows / Linux | Mac |
| --- | --- | --- |
| Up / left / right / down | Ctrl+E / S / D / X | ⌃E / ⌃S / ⌃D / ⌃X |
| Previous / next word | Ctrl+A / F | ⌃A / ⌃F |
| Delete line | Ctrl+Y | ⌃Y |
| Mark block start / end | Ctrl+K, then B / K | ⌃K, then B / K |
| Copy / cut / delete block | Ctrl+K, then C / V / Y | ⌃K, then C / V / Y |
| Save / close | Ctrl+K, then S / D | ⌃K, then S / D |
| Start / end of line | Ctrl+Q, then S / D | ⌃Q, then S / D |
| Start / end of file | Ctrl+Q, then R / C | ⌃Q, then R / C |
| Find / replace | Ctrl+Q, then F / A | ⌃Q, then F / A |

These are defaults. Configure the starters in `wordstar` and second strokes in
`wordstar-block` / `wordstar-quick`; see [keybinding configuration](configuration.md).
Second letters also accept Ctrl and Shift. Escape cancels a prefix; unknown or
unbound steps end it without editing. Alt/Command menu and platform shortcuts
retain their own priority.

## Vim keys

Select Vim in **Options > Preferences > Key bindings**. Editable source
windows in Current view start in Normal mode. The status bar shows Normal or
Insert. Changing the input owner or resuming a session returns to Normal.

| Keys | Action |
| --- | --- |
| `h` / `j` / `k` / `l` | Move left / down / up / right |
| `0` / `$` | Move to the first / last character on the line |
| `i` / `a` | Insert before / after the caret |
| Escape | Return to Normal |
| `x` | Delete the character under the caret |
| `u` | Undo the last editor edit |

Configured shortcuts and clipboard paste remain available. Insert uses the
editor’s regular text entry, including composed input. Browser Normal mode
uses keyboard events, so it requires a keyboard that sends those events.
Native SDL treats single-character text commits as layout-aware key input.
Multi-character commits are ignored in Normal.

This mode covers the keys above. Operators, counts, registers, Visual mode,
and the Vim command line are outside its scope.

See also [Haskell tools](haskell.md), [Git](git.md) and [hex editing](hex.md).
