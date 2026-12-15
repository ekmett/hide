<!-- SPDX-FileCopyrightText: 2026 Edward Kmett
SPDX-License-Identifier: BSD-2-Clause OR Apache-2.0 -->

# An in-process Haskell agent provider

To try ACP stdio with your existing hide executable, follow
[Try a conversation offline](../conversations.md#try-a-conversation-offline).
This guide shows how to link a Haskell provider into hide.

[ExampleProvider.hs](https://github.com/ekmett/hide/blob/main/packages/hide-agent-api/example/ExampleProvider.hs)
implements `StartAgentProvider` using the public `hide-agent-api`. It replies
with fixed text and uses no credentials, network, subprocess or editor binaries.
Its [test host](https://github.com/ekmett/hide/blob/main/packages/hide-agent-api/example/Main.hs) acquires the
driver, submits one prompt, and checks the transcript callback, the retained
terminal result and rejection of expired submissions. It also resumes the
example session and checks its separate history callback.

```sh
cd packages/hide-agent-api
cabal test example-provider
```

The host gives each delivery a turn ID and a one-shot submission. This provider
claims the submission when accepting the prompt, publishes a bounded public
output event and, when supplied, calls the primary transcript callback with the
same turn ID. It then returns a receipt whose result is already settled. A
transport-backed implementation claims the submission in the same STM
transaction as its prepared enqueue and settles the receipt when the exact turn
finishes. Use `ProviderTurnCancelled` when the provider acknowledges exact-turn
cancellation. Here each receipt already has its result when cancellation is
called. The stop operation waits for admitted callbacks and prevents later
delivery. When a connection drops unexpectedly, publish `ProviderClosed` before
settling its outstanding replies.

The factory validates the session ID on primary Resume and calls
`providerReplay` once with two fixed history messages before returning the
driver. A real provider loads and scrubs its history during acquisition and
supplies only bounded complete messages. A resume-only provider can continue
the session without calling `providerReplay`. Child acquisition does not publish
history. See the
[provider acquisition contract](haskell-plugins.md#provider-acquisition-and-delivery)
for the bounds and callback ordering.

## Link it into hide

For a provider in this checkout, copy `ExampleProvider.hs` into `app/`. In the
`executable hide` stanza in `hide.cabal`, add `ExampleProvider` to
`other-modules` and add `hide-agent-api`, `hide-plugin-api`, `aeson` and `stm`
to `build-depends`. The executable already inherits `base` and `text` from
its common settings. To keep your provider in a separate Cabal package, expose
its factory module and declare the library dependencies used in the example.
Add your package to the repository's root `cabal.project`, then link it and
`hide-plugin-api` from the executable.

In `app/Main.hs`, import the factory and the public field used to replace the
stock provider. Keep the existing `Hide.App` and `Hide.AgentUI` imports.

```haskell
import ExampleProvider (startExampleProvider)
import Hide.Plugin.Session (Plugin(pluginAgentProvider))

main :: IO ()
main =
  Hide.App.main [Hide.AgentUI.plugin { pluginAgentProvider = Just startExampleProvider }]
```

This composition also supplies the stock sidebar, transcript, input and private
completion contributions. Primary and child conversations share the linked
factory. The example ignores the executable, arguments and other launch inputs.
Start a new conversation and submit a prompt to see its reply. Resume the
primary example session to see its fixed history. The example has no fork,
steering or configuration options.
