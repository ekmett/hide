<!-- SPDX-FileCopyrightText: 2026 Edward Kmett
SPDX-License-Identifier: BSD-2-Clause OR Apache-2.0 -->

# Conversations

Keep a conversation beside the source you are working on. Ask about selected
text or another open file, including unsaved work, then read the reply and review
proposed changes in the same desktop.

Links in replies work like [documentation links](editing.md#documentation-and-links):
click to open, or drag to select text. Relative Markdown and image links resolve
from the conversation's project directory. Right-click a linked image and choose
**Open** to view it.

The conversation displays text from ACP replies and shows a notice when a reply
contains only unsupported content such as an ACP image or audio block.

## Configure a provider

Install and authenticate an Agent Client Protocol (ACP) provider that runs
over standard input and output. This can be the agent's own executable in ACP
mode or a separate adapter. With the built-in launch and no saved settings,
**Options > Agents…** opens the private **Agent launch** form. If you already
have a saved launch, choose **Add launch…** for a blank setup. Enter a
**Name**, the **Executable**, **Arguments** as
a JSON array of strings, and **Environment** overrides as a JSON object with
string values. Select **Save**.
The editor launches the executable directly, with one process argument per
array item.

For Codex, install the published
[codex-acp adapter](https://github.com/agentclientprotocol/codex-acp) and enter:

| Field | Value |
| --- | --- |
| Name | `Codex` |
| Executable | `codex-acp` |
| Arguments | `[]` |
| Environment | `{}` |

The adapter version exercised with the editor is
`@agentclientprotocol/codex-acp@2.0.1`. Its `CODEX_PATH` environment override can
select an existing Codex executable. Provider installation, authentication and
model access are separate from the editor.

Launches are saved on the editor host. In a remote session, configure the
provider on the remote host, where it runs beside the project.
[ACP launch configuration](configuration.md#acp-launches)

### Use another ACP agent

Install and authenticate that agent's ACP stdio executable or adapter on the
host running hide. Use the adapter's documented ACP command in **Options > Agents…**.
Set **Executable** to the program's absolute path or a command on the editor
host's `PATH`. Put each ACP flag or argument in its own JSON string under
**Arguments**. Use `[]` when the program needs no arguments, and `{}` for
**Environment** when it needs no overrides.

**Add launch…** starts with an empty executable, `[]` for arguments, and `{}`
for environment overrides. Give it a new name. To reuse settings, open
**Edit current launch…** and save under a new name. In the edit form, saving
under the current name updates that launch. **Options > Agents…** offers
**Use** followed by each saved name and **Edit current launch…**. The private
chooser identifies the current launch by name when it matches a saved entry.
Select a **Use** option and choose **Continue** to switch to that launch.
To edit a saved launch, switch to it first, then reopen **Options > Agents…**
and choose **Edit current launch…**. If the previous save failed, the chooser
offers **Retry unsaved launch…** separately. Switching launches keeps the
retry draft. If another editor changed the saved launch, retry under a new
name, or switch to that launch and open **Edit current launch…** to review it.
Choose **Reload launch settings** to see changes saved by another editor.

To remove an unused entry, choose **Remove saved launch…**, select the launch,
and confirm **Remove**. The current launch and saved default are protected.
Removal only changes the launch catalogue. Existing providers and saved session
records keep their own launch settings.

To switch providers after chatting, let the active reply finish or use
**Tools > Cancel reply** before changing the launch. Changing the executable,
arguments, or environment disconnects the primary conversation from its
current provider session. Saving or selecting a name with identical launch
settings keeps the existing connection. Choose **Tools > New conversation**
to start with an empty transcript and send a query using the configured provider.

The provider starts in the conversation's project directory. Fork, resume,
model controls and steering depend on the capabilities it advertises. See the
[provider integration contract](design/haskell-plugins.md#provider-acquisition-and-delivery)
to integrate a different transport into the editor.

### Verify your first conversation

1. Install and sign in to your provider on the editor host. Save its launch in
   **Options > Agents…**.
2. Open **Tools > Conversation**, enter “Reply with ready,” and press **Enter**.
   Wait for the reply to finish. This checks that the editor can start the
   provider, open a session and receive its answer.
3. If your provider supports session load or resume, you can also test
   **Tools > Resume session…**. Open it with the primary conversation focused
   and submit the saved ID shown in the form. If the provider supports history
   loading, look for the exchange marked as provider history. With a resume-only
   provider, send a follow-up to check that the session continues.

### Try a conversation offline

Use `examples/acp/ready.py` from a hide checkout, or open the
[ready.py source on GitHub](https://github.com/ekmett/hide/blob/main/examples/acp/ready.py)
and save the raw file as `ready.py` on the editor host. The example uses only
the Python 3 standard library. It runs over ACP stdio without network access,
sign-in, or a model. Every prompt gets the fixed reply `Ready.`. The example
echoes no prompt or context and provides no tools or session history.

Open **Options > Agents…**. If you see a chooser, select **Add launch…** and
choose **Continue**. On first use, the **Agent launch** form opens directly.
Replace the prefilled values with these settings and choose **Save**:

| Field | Value |
| --- | --- |
| Name | `Ready` |
| Executable | `python3` |
| Arguments | `["/absolute/path/to/ready.py"]` |
| Environment | `{}` |

Use an unused launch name and replace the example path with the script's
absolute path on the editor host. To generate the Arguments value, run this
with the path to your copy of the script:

```sh
python3 -c 'from pathlib import Path; import json, sys; print(json.dumps([str(Path(sys.argv[1]).resolve())]))' "examples/acp/ready.py"
```

Keep paths with spaces inside the one JSON string. In an SSH session, use the
script and Python executable on the remote host. Use `python` or the absolute
path to Python 3 if that is how it is installed on the editor host.

Choose **Tools > New conversation**, type a prompt, and press **Enter** to see
`Ready.`. To switch back, open **Options > Agents…**, select **Use** followed by
the previous launch's name, and choose **Continue**. If this was your first
saved launch, **Use Default** selects the built-in `codex-acp` launch. To set up
another provider, see [Configure a provider](#configure-a-provider).

## Send a query

Open **Tools > Conversation** (**Ctrl+Shift+C**, or **⇧⌘C** on macOS)
and type in the draft at the bottom. For a first query, open a source file and
try “Read the open buffer for Main.hs and summarize what it does,” using the
filename you opened. Press **Enter** (Return on Mac) to send with the default
Query setting. The first query starts the provider and opens an ACP session.
If it fails to launch, check the executable and `PATH` on the editor host.
If startup or a later query reports that sign-in is required, sign in with the
provider's tools on that host, then resend the query yourself. If the adapter
reports an unsupported ACP request, check that the launch uses the provider's ACP
command and that the provider supports the operation you requested.

**Tools > Conversation** focuses the existing conversation
without repainting its history or replacing its draft. Your messages
align right in cyan; replies align left in gray. Code keeps its syntax colors.

[![A recorded conversation about Buffer.hs, replayed with model selection, replies, context usage and an unsent follow-up.](site/screenshots/conversation.png)](site/screenshots/conversation.png)

This recorded exchange asks the agent to explain the editor's own buffer implementation.
The screenshot replays the recorded replies and rounded context usage through the current renderer.
The cyan bubble at the bottom holds the next draft. The title selects the model and effort; the lower-left
counter reports context usage. Click the double chevron beside a run of tool
calls to see the individual calls, then expand a call to inspect its details.

| Windows/Linux | Mac window/browser | Action |
| --- | --- | --- |
| Enter | Return | Query by default: send, or queue while a reply is active |
| Shift+Enter | ⇧Return | Insert a newline |
| Ctrl+Enter | ⌃Return or ⌘Return | Steer by default, if the provider supports it |
| Escape | Esc | Cancel the active reply |
| Tab | Tab | Browse replies with the keyboard |

Choose **Options > Chat input** to make Enter **Query** or **Steer**;
Ctrl+Enter (⌃Return or ⌘Return on Mac) uses the other action. The status bar
shows which shortcut sends or queues a query and when steering is unavailable.
Steering requires a provider that supports it and an active reply that can
accept a follow-up. If Enter is set to Steer and steering is unavailable, use
Ctrl+Enter to send or queue the draft. Pressing Enter keeps the draft.
You can also set the default in the global or project configuration:

```toml
[editor.defaults]
chatSubmit = "query" # or "steer"
```

Typing while browsing replies returns to the draft. The draft grows with its
contents, then scrolls after twelve visible rows. Draft Undo and Redo remain
available while replies stream. Clickable status-bar actions offer the same
commands. Cancelling the active reply lets queued queries proceed in order.

Click the conversation title, or use **Tools > Conversation model**, to choose
from the provider's advertised models and reasoning settings. Choices are
disabled during a reply and take effect after confirmation. Providers without
these options keep a plain title. The lower-left frame shows reported context
usage, such as `37% · 148k/400k`, or `--` until those values are available.
While a child is offline or starting, its draft remains editable and Query is
unavailable. If the child has a saved session that can reconnect, open **Tools >
Agents** and choose **Reconnect**.

Child conversations use their own advertised settings and usage; model changes
also wait until their message queue is empty.

Steering keeps the draft until the provider accepts it into the active turn.
Acceptance clears only the submitted draft. Editing or replacing it while a query
is connecting or preparing, or while steering waits, preserves the newer draft
even when its text is identical. Switching conversations keeps each draft with
its original conversation.
If that turn has already finished, use Query to send the retained draft. The
editor does not automatically replay it. A legacy provider that starts an
unowned turn, or fails to confirm the outcome, is stopped; inspect the retained
history before deciding whether to resend.

## Work with live editor context

The editor automatically supplies its built-in MCP server to the ACP provider
when starting or resuming a conversation. There is no separate context picker
to configure. Ask the provider to look at a named file, the source selection or
the open windows; its tools use the editor's current state when called.

| Tool | Available context |
| --- | --- |
| `list_windows` | Window titles, numbers, geometry, active window and side panels |
| `list_buffers` | Open files and untitled buffers, paths and unsaved-change state |
| `read_buffer` | Current text, including unsaved edits, or bytes from a hex buffer |
| `read_selection` | Selected text and cursor offsets in a chosen window |

The agent can also use HLS, inspect diagnostics, arrange windows, navigate text
and hex buffers, preview/apply undo history, build/run/test, and work with shared
terminals. [Session tools](session-tools.md) describe the full interface, including
screenshots, checked diffs and source debugging. Mutating tools work on this live
session; buffer edits and saves are separate actions.

## Read and copy

Drag over reply text to select it. Copying inside one bubble gives plain text;
copying across bubbles adds `User:` and `Bot:` labels. Bubble borders and timestamp
separators are excluded. **Tools > Copy raw conversation** copies the original
Markdown instead. Pauses of five minutes or more get a local timestamp separator.

Right-click a fenced `sh`, `bash`, `zsh` or `shell` code block in a conversation
or Help and choose **Execute in terminal** to run the whole block in the current
project directory. The terminal shows output and accepts keyboard input and
**Ctrl+C**. Execution uses the original code, including tabs and line breaks,
regardless of display wrapping. `console` and `shellsession` examples containing
prompts or captured output are display-only. Empty blocks report an error.

![Right-click a rendered shell block to execute it in a terminal.](site/screenshots/shell-block-menu.png)

Replies use CommonMark, including highlighted fenced code, lists and tables.
Tables wrap to the available width and become labeled cells when columns no
longer fit. Tool calls appear as compact chevron rows. Click one to expand its
full request/update JSON; click again to collapse it.

An agent can ask a question inline with suggested choices and a free-text answer.
Choose an option or enter your own reply, then submit. Cancel dismisses the
question. Your unfinished conversation draft is retained separately. Free-text
answers are single-line and limited to 4096 characters; pasted line breaks and
tabs become spaces. Normalized or capped insertions remain one Undo step.

## Review requested work

Permission dialogs show the provider's actual choices. **Review** opens a
read-only view of the request; **Tools > Conversation** returns to the pending
choice. Escape denies it.

ACP file-write requests ask for approval, preserve the old buffer in Undo
and use the normal checked save path. If the editor or disk version changed
while the request was pending, the stale write is rejected. These file requests
are bounded by the conversation's project directory.

The provider is a subprocess with its own tools and permissions. The editor's
file boundary does not sandbox that subprocess; configure those permissions in
the provider. With the optional terminal build, ACP terminal requests also ask
before running and use the editor's embedded terminals.

## ACP Warden

Choose **Options > ACP Warden…** to observe or hold proposed agent actions in
this session. It is off by default. Select the decision supplier separately in
**Tools > System One supplier…**; [configuration](configuration.md#acp-warden)
describes the global defaults, budget and provisional threshold.

Observe samples asynchronously and skips busy work without delaying or vetoing
actions. Enforce checks the exact task, saved guidance and final action
arguments before editor MCP and native ACP filesystem/terminal effects. Existing
tool denials and human approval still apply. Failed, stale, private or oversized
judgments, and an unavailable supplier, hold the action in Enforce.

Expand a **Warden** tool activity to inspect task-alignment, rule-compliance and
justified-action scores, supplier/model provenance and static failure reasons.
These are recorded judgments, not model-written explanations or proof that the
action is correct.

Choose **Tools > Review Warden advice** in a conversation with an empty draft
when you want to check an agent's progress. The review uses recent editor-owned
results and, when available, the completed agent reply. It distinguishes a
failed operation from a returned response, a captured buffer and an actual
process exit. A returned response does not prove the work succeeded; a missing
result does not prove it failed.

Advice goes into the existing composer for you to edit and send with Query or
Steer. It is never sent automatically and cannot overwrite a newer draft.
Changing the task, agent, supplier or Warden settings expires the review.
Each task permits three reviews, with at most one completed review of each
evidence version per supplier. This is a progress check, not an interruption
after every tool call. Expand its Warden activity to inspect the observed result
IDs and scores. Missing, private or incomplete reply evidence is reported as
unavailable.

The editor can gate only actions it owns. An agent's own shell or external tools
run under that provider's permissions; ACP notifications cannot stop them.
Warden outcomes are bounded evidence, not a complete execution log. Some
requests canceled before completion have no recorded result.

## Continue later

Detach the editor and use `hide --resume` to return to the running desktop,
including its conversation. [Editor sessions](sessions.md) cover this workflow
across native windows, the browser, terminals and SSH.

**Tools > New conversation** (**Ctrl+Shift+N**, or **⇧⌘N** on macOS)
starts a fresh primary conversation directly, including from a child view.
**Tools > Resume session…** accepts a saved provider session ID. The editor
trims surrounding spaces. Use a single line of 1–4,096 characters without tabs
or other control characters. The editor catches invalid input before
disconnecting the current provider. A provider can still reject a well-formed
ID it does not recognize.

An opened session is available to Resume immediately. The editor saves the
latest ID in the background and finishes the save during a normal shutdown.
These menu actions manage the provider's conversation, independently of the
editor session selected by `--resume`.
Resumption uses capabilities advertised by the provider. When a provider loads
saved history, the primary conversation shows a bounded set of recent text
messages marked as provider history. Those rows are read-only and hidden from
guest reads. If some history was omitted, the transcript says so. A provider that only resumes can continue the session
without replaying earlier messages.
The editor uses the launch recorded for the provider session. Resuming leaves
the default launch in place. If the resumed settings have no matching saved
launch, editing them opens the **Agent launch** form with a blank **Name**. Saving
those settings under a name retains the resumed provider session's identity.
The existing transcript and saved session ID stay in place while the provider
opens a new session or resumes a saved one. If startup fails or you cancel it,
the transcript, saved session ID, and unsent draft remain available. Send a
query to open a new provider session.

See [Git](git.md) to review the resulting saved changes and [running](running.md)
to use the terminal alongside the conversation.

## Give the agent standing context

Use **Options > Agent Context** to edit global or project guidance in TOML. Global
context applies across projects; a project's `thc.toml` adds its own instructions.
Save before sending a query or steering message. The editor supplies changed
context without adding it as a visible user bubble. The agent can read the
effective guidance but cannot rewrite it. See [Agent context](configuration.md#agent-context)
for the format and precedence.

Agents receive a small [skill catalog](agent-skills.md) on their first query and
can load task workflows through the documentation tools. The
[operation reference](agent-tools.md) gives the corresponding calls by category.

## Complete code while you edit

Choose **Options > Autocomplete** and select **ACP** or **Copilot**. Completion
has its own provider settings, so your main conversation can use a different
model. Suggestions appear in gray without changing the buffer.

| Windows/Linux | Mac window/browser | Action |
| --- | --- | --- |
| **Alt+\\** | **⌘\\** | Request a proposal at the cursor |
| **Alt+[**, **Alt+]** | **⌘[**, **⌘]** | Browse alternatives; request another when you reach the end |
| **Alt+Right** | **⌥→** | Accept the next word |
| **Tab** | **Tab** | Accept the proposal |
| **Escape** | **Esc** | Dismiss it |

In the graphical and browser frontends, holding **Alt** (**⌥** on Mac) alone for a second also
requests a proposal. Traditional terminals use the explicit shortcut. Moving or
editing invalidates pending suggestions; accepted text goes into the normal undo
history.

ACP completion keeps a private conversation warm between requests. It receives
nearby lines, the cursor position and short recent-edit excerpts, and can read
more of the current file when needed. It receives acceptance feedback on later
requests. Optional [context ranking](configuration.md#autocomplete) can add two
read-only source blocks without extending the range it may edit. Its tools can
propose changes but cannot apply them, run programs or control the editor.

The completion conversation is hidden by default. Enable **Show completion chat** to inspect it beside Messages and terminals. In ACP mode you
can type hints there—such as “keep this allocation-free”—and discuss intent with
the same completion agent. **Enter** (Return on Mac) sends a hint; **Shift+Enter** (⇧Return) adds a newline.
The draft stays in place until delivery succeeds. A failure keeps it available to
edit or retry, and a late reply never clears newer typing.
This draft is separate from your main conversation. Closing the transcript keeps
the provider and hint draft; reopening restores the latest output. The transcript
is a read-only window, separate from source buffers. Recovery retains its output
as an inert view and clears the hint draft.

Copilot uses GitHub's `copilot-language-server` executable. Choose **Sign in** in
the autocomplete dialog, then **Continue** when ready to complete the device
flow. The language server manages account credentials; the editor does not put
them in TOML or session recovery. See [Configuration](configuration.md#autocomplete)
for provider settings.
