# Interaction performance in LispM.app

Run on Apple silicon in a logged-in macOS session with LispM.app, Python 3,
Git, SBCL and a working native compiler. Use sibling checkouts of lispm-ui,
lispm-agent, lispm-browser, lispm-auth and lispm-kernel as for `make test`.

```sh
make test-interaction INTERACTION_ELPA="$HOME/.lispm/user/elpa"
```

`LISPM_APP` defaults to `/Applications/LispM.app`. The launcher must use
`~/.lispm/user` relative to HOME. A batch probe verifies this before opening
a new application instance in the background by default. In a dedicated
session, `INTERACTION_FOREGROUND=1` lets LispM.app activate and request
focus normally. The GitHub macOS runner uses this setting. Both modes use
the same Elisp inputs, timing boundaries and limits. The runner creates a fresh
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
English, Platinum and Emacs keybindings. It skips onboarding, credential
prompts, automatic updates, terminal setup and external launchers.
The editor's Agents and Shells tabs stay active.

Every run starts with an empty native cache. Desktop must have native
JIT compilation and advice trampolines enabled. The report records
`details.nativeJitUnits`, the number of native libraries the app has
loaded from that cache by the end of the run. Zero fails the check.
The count excludes trampolines and libraries shipped with Emacs.
The test does not wait for the compilation queue to drain.

On macOS, Desktop asks each background compiler to lower its own CPU
priority. Desktop's compiler workers load new libraries via their late
entry point first. The main process then loads and registers the compiled
functions as usual. At startup Desktop also builds missing trampolines
for Magit's two file-hook dependencies in the background. These changes
apply to normal interactive sessions.

In a macOS file prompt, the first completion of a home directory such
as `~user` looks up the system user names. Further completion requests
in that prompt reuse the list. Accepting or quitting the prompt clears it.

The desktop Control Strip must be visible throughout the run. Before and
after each action the test checks the desktop, its Control Strip child
frame and the rendered Appearance icon. A missing or hidden strip fails
the run. Visiting files repeatedly exercises the layout changes as the
minibuffer opens and closes and the editor's scroll bars appear or resize.

Elisp inside the new application finds the live icon and tab positions.
It sends press and release events through Desktop's input driver and
types through the active keymaps. Only the test instance receives input.
During the icon press the drag tracker reads the simulated pointer's
window coordinates. The driver uses no system mouse, screen recording
or external UI automation.

| In order, in one session | Samples | p95 limit | Single worst limit |
| --- | ---: | ---: | ---: |
| Select Emacs on the desktop and press Return | 1 | 2,000 ms | 2,000 ms |
| Visit the first 500-line Elisp file with C-x C-f | 1 | 2,000 ms | 2,000 ms |
| Visit the remaining files with C-x C-f | 15 | 500 ms | 500 ms |
| Cycle through all 16 buffers with C-x left and C-x right | 60 | 50 ms | 250 ms |
| Repeat with a kernel job submitted on each switch | 60 | 50 ms | 250 ms |
| Alternate clicks on Shells and Agents | 40 | 100 ms | 500 ms |
| Visit a tracked 500-line file with C-x C-f and verify auto-revert | 1 | 2,000 ms | 2,000 ms |

The first 16 files live outside Git. After the click burst the suite
creates a local repository in the disposable home and stages a copy of
the first file. Timing for this last visit includes Magit's first use of
the repository. Both Magit's global mode and the buffer's auto-revert
mode must be active when the file appears.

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
GC counts and time. For inputs taking at least 30 ms, the log also splits
the elapsed time into dispatch, the first command-loop turn and the wait
for the visible result. GC time is included in these phases. Budget misses
keep subsequent measurements. An input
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
