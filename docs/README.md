<!-- SPDX-FileCopyrightText: 2026 Edward Kmett
SPDX-License-Identifier: BSD-2-Clause OR Apache-2.0 -->

# Editor guide

In Help, press **Tab** or **Shift+Tab** to select a link and **Enter** to open
it. Use **Help > Back** or its default shortcut **Alt+Left** to restore the
previous Help page and position.
**F6** or **Window > Next** switches between editor windows.

- [Install hide](install.md)
- [Open, edit and save your first file](editing.md#your-first-session)
- [Navigate and arrange windows](editing.md#windows)
- [Switch buffer views](editing.md#buffer-views)
- [Install and connect an agent provider](conversations.md#configure-a-provider)
- [Send your first query](conversations.md#send-a-query)
- [Try a conversation offline](conversations.md#try-a-conversation-offline)

## Getting started

Choose **Help > Search documentation…** to find text across the bundled
guides. In the results, use **Tab** and **Enter** to open a match. **Help > Back**
returns to the results and restores your selection.

Open the current project from a terminal with:

```sh
hide .
```

No language server, agent provider or Turbo Haskell installation is needed to
edit files. The command `hide --help` lists startup options.

| Task | Guide |
| --- | --- |
| Search, navigate, and arrange windows | [Editing](editing.md) |
| Detach, return later or change frontends | [Sessions](sessions.md) |
| Choose a frontend, change appearance or use the clipboard | [Display and frontends](display.md) |
| Set startup defaults and tool permissions | [Configuration](configuration.md) |
| Inspect and change binary files | [Hex editing](hex.md) |

## Working on a project

| Task | Guide |
| --- | --- |
| Inspect types, follow definitions, rename and handle diagnostics | [Haskell language tools](haskell.md) |
| Run a program, use a shell, attach a debugger | [Running and debugging](running.md) |
| Review, commit, fetch, pull and merge | [Git](git.md) |
| Give an agent access to the live editor and its tools | [Session tools](session-tools.md) |
| Choose a task workflow for the agent | [Agent skills](agent-skills.md) |
| Look up calls by category | [Agent operation reference](agent-tools.md) |
| Discuss code, provide context and review proposed changes | [Conversations](conversations.md) |
| Work on another machine with a local display | [Remote editing](remote.md) |

## Development and reference

[Development](contributing.md) gives the source layout and checks.
[Architecture](architecture.md) describes shared buffers, saves, rendering and
remote transport. The [plugin design](design/haskell-plugins.md) and
[sidebar navigation plan](plans/sidebar-navigation.md) explain those parts of
the editor.
