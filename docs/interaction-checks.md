# Interaction performance in LispM.app

Run on Apple silicon in a logged-in macOS session with LispM.app, Python 3
and SBCL. Use sibling checkouts of lispm-ui, lispm-agent, lispm-browser,
lispm-auth and lispm-kernel as for `make test`.

```sh
make test-interaction INTERACTION_ELPA="$HOME/.lispm/user/elpa"
```

`LISPM_APP` defaults to `/Applications/LispM.app`. The launcher must use
`~/.lispm/user` relative to HOME. A batch probe verifies this before opening
a new application instance in the background. The runner creates a fresh
home and copies third-party package directories from `INTERACTION_ELPA`.
Omit it to let Desktop install missing packages at startup. The runner
does not load your preferences, account data, documents or sessions.
Use `LISPM_KERNEL_PROGRAM` to provide an executable instead of building
the sibling kernel with SBCL.

The [macOS workflow](../.github/workflows/interaction.yml) stages the
app with the repository installer, prepares packages and runs the same
command on pull requests and pushes to main. It also supports manual runs.
It keeps reports and logs for seven days, including failures.

## What the gate measures

LispM.app loads this checkout's early init, init and Desktop setup. The
[profile](../test/interaction/lispm-desktop-interaction-profile.el) selects
English, Platinum and Emacs keybindings, with the desktop Control Strip
hidden. It skips onboarding, credential prompts, automatic updates,
terminal setup and external launchers. The editor's Agents and Shells
tabs stay active. The default run uses installed package bytecode and
avoids rebuilding the empty native cache. To include native compilation
with the same limits, use `INTERACTION_JIT=1` or the workflow's JIT option.

Use `INTERACTION_CONTROL_STRIP=1` or the manual workflow option to include
the desktop Control Strip. With it shown, some local Emacs 31.1 runs
crashed in AppKit while creating or releasing a child window during the
first file visit. The cause is still under investigation. Check the
last entry in `app.log` alongside the macOS crash report.

Elisp inside the new application finds the live icon and tab positions.
It sends press and release events through Desktop's input driver and
types through the active keymaps. Only the test instance receives input.
The driver uses no system mouse, screen recording or external UI automation.

| In order, in one session | Samples | p95 limit | Single worst limit |
| --- | ---: | ---: | ---: |
| Select Emacs on the desktop and press Return | 1 | 2,000 ms | 2,000 ms |
| Visit the first 500-line Elisp file with C-x C-f | 1 | 2,000 ms | 2,000 ms |
| Visit the remaining files with C-x C-f | 15 | 500 ms | 500 ms |
| Cycle through all 16 buffers with C-x left and C-x right | 60 | 50 ms | 250 ms |
| Repeat with a kernel job submitted on each switch | 60 | 50 ms | 250 ms |
| Alternate clicks on Shells and Agents | 40 | 100 ms | 500 ms |

Each target must initially be absent. Timing starts before dispatch and
ends after redisplay when the expected buffer's first line or the expected
sidebar and main pane are visible. Wall time includes GC, hooks, timers,
a 5 ms command-loop turn and up to 1 ms waiting for process output. The
reading ends in Emacs and does not measure physical monitor presentation.
A 250 ms settling period follows startup and opening the editor. There
is no extra pause between inputs in a burst. Percentiles use nearest rank,
so p95 coincides with the maximum for fewer than 20 samples.

The test checks the shared Desktop kernel's identity, handshake, scheduler
and liveness. Each of 60 jobs must return 32 ordered chunks and success
through the normal Desktop frame clock. At least half must finish during
input. The rest have three seconds to drain. A stopped or replaced kernel,
frame error, missed click, unchanged state, missing report or exceeded
budget fails the run.

## Inspect or extend a run

Each run writes `app.log` and `report.json` under
`INTERACTION_OUTPUT` (default `.cache/interaction/run-*/`). Check the
zero-based `worstIndex` and `samplesMs` alongside p50, p95, max, both limits,
GC counts and time. Budget misses keep subsequent measurements. An input
error records its index, the completed samples and the error. A native
crash can leave only the log and the last attempted input.

Add steps to the [Elisp journey](../test/interaction/lispm-desktop-interaction-scenarios.el).
For example, the following check can follow the existing 40 clicks, which
leave Agents visible.

```elisp
(lispm-desktop-interaction-check
 "return-to-shells" :p95-ms 100 :max-ms 100
 :action (lambda (_) (lispm-desktop-interaction--click-tab 'shells))
 :ready (lambda (_) (lispm-desktop-interaction--sidebar-p 'shells)))
```

Both functions receive a zero-based input index. Use `:samples` for
repetition and `:warmup` for explicitly unscored leading transitions.
Keep the readiness predicate read-only. Check the actual output of the
command in the displayed window. Run `make test` for the measurement
framework's deterministic ERT tests.
