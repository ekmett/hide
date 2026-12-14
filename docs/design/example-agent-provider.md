<!-- SPDX-FileCopyrightText: 2026 Edward Kmett
SPDX-License-Identifier: BSD-2-Clause OR Apache-2.0 -->

# An in-process Haskell agent provider

[ExampleProvider.hs](../../packages/hide-agent-api/example/ExampleProvider.hs)
implements `StartAgentProvider` using the public `hide-agent-api`. It replies
with fixed text and uses no credentials, network, subprocess or editor binaries.
Its [test host](../../packages/hide-agent-api/example/Main.hs) acquires the
driver, submits one prompt, and checks the transcript callback, the retained
terminal result and rejection of expired submissions.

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
finishes. Here cancellation has no pending work to stop. The stop operation
waits for an admitted delivery's callbacks and prevents later delivery.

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
Start a new conversation and submit a prompt to see its reply. The example
advertises no fork, resume, steering or configuration options.
