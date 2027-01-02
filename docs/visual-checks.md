# Visual checks before a Desktop release

Run from the Desktop checkout you plan to ship. Point `LISPM_UI`,
`LISPM_KERNEL` and `LISPM_AUTH` at the corresponding release checkouts.
The defaults look for siblings named `lispm-ui`, `lispm-kernel` and `lispm-auth`.

```sh
make test
make test-visual
```

The second command starts a fresh graphical Emacs with a temporary home.
It loads the Desktop surface, editor, bundled Finder, UI, Auth client and local process library.
It disables the built-in agent and does not load the user's init file,
Agent checkout, model client or package installer. Python only launches
Emacs, bounds the run and checks the report. LispM drives its own keymaps,
takes screenshots and decides pass or fail with ERT. ImageMagick counts
changed pixels locally. No screen recording, OCR, model or OS mouse is used.

## Replay a drawing without a running desktop

Save this single data form as `demo.sexp`. Children paint in order in pixels
from the top left. A group gives a stable name to related drawing commands.

```lisp
(scene 1 96 64
  (rect 0 0 96 64 "#F5F5F5")
  (group "status"
    (circle 48 32 22 "#247653")
    (path "M37 32L45 40L60 24" "none" "#FFFFFF" 4)))
```

```sh
emacs -Q --batch -l lisp/lispm-desktop-scene.el \
  -f lispm-desktop-scene-batch demo.sexp demo.png
```

Use `demo.svg` for a vector image with just Emacs. PNG output and capture
also need `rsvg-convert` (`librsvg2-bin` on Debian). In Lisp, pass the data
directly to `lispm-desktop-scene-svg` or `lispm-desktop-scene-png`. The
renderer takes no display, window, buffer, font, theme or working directory
from the application. It accepts data, never arbitrary Lisp expressions.

| Node | Meaning |
| --- | --- |
| `(rect x y width height fill)` | Solid rectangle |
| `(circle cx cy radius fill)` | Solid circle |
| `(path d fill stroke pen)` | SVG path data, round caps and joins |
| `(group name node ...)` | Unique string name with ordered children |
| `(label text ink x baseline outline ...)` | Readable text for assertions, relative glyph paths for painting |
| `(sprite x y width height data)` | One embedded, non-interlaced, 8-bit RGB or RGBA PNG in base64 |

Paths use explicit uppercase M, L, H, V, Q, C and Z commands with space-separated decimal coordinates.
Paint is an absolute `#RRGGBB` string or `"none"`. To change the wording of
a label, regenerate its outlines when capturing. A renderer needs no font
files because the scene already contains those outlines.

To test layout, load `lispm-desktop-scene-geometry` and call
`(lispm-desktop-scene-check-label label rect :align 'center :tolerance 2 :baseline 18)`.
The assertion measures the actual glyph outlines including Bézier extrema
before clipping. A two-pixel optical tolerance applies to centering only.
Overflow and a wrong baseline still fail. It measures visible ink. Spaces and text
omitted before drawing need separate checks.

The first capture adapter reads the **default Platinum desktop icon layer**.
To save it from a running Desktop with that surface displayed, evaluate

```elisp
(require 'lispm-desktop-scene-surface)
(with-current-buffer (lispm-desktop-buffer)
  (lispm-desktop-scene-write
   (lispm-desktop-scene-surface (plist-get (cdr lispm-desktop--image) :data)
                                lispm-desktop--hits)
   "~/desktop.sexp"))
```

The adapter checks icon geometry against the actual hit regions. It refuses
external wallpaper and unsupported layers. The Guide test checks the Home
and Editor targets directly in the data, including deliberately missing
and misplaced marks. It replays Home in a fresh batch process with an empty
font configuration and checks the result against the original drawing.
The only allowance is one level per 8-bit channel for alpha rounding.
The existing screenshot checks continue to run on all their original scenes.

## Pick the cost and scope

| Command | What runs |
| --- | --- |
| `make test-visual` | One English Platinum session, PNGs up to 640×480 |
| `make test-visual VISUAL_PROFILE=all` | All release profiles, one private process per profile |
| `make test-visual VISUAL_PROFILE=compact` | Only the narrow Win3 session in Simplified Chinese |
| `make test-visual VISUAL_RESOLUTION=320x240` | Smaller artifacts for quick local checks |
| `make test-visual VISUAL_PROFILE=all VISUAL_RESOLUTION=native` | Full detail for release review |

The [workflow](../.github/workflows/visual.yml) runs the default profile
on every pull request. Run **Visual checks**
manually for the release matrix. The job uses Xvfb, runs one Make target and
keeps the output for seven days. New scenario files require no YAML edits.

The [profile table](../scripts/test-visual.py) pairs the seven language
catalogs with Platinum, Win3, OS/2, Neon, Phosphor and Genera at different
frame sizes. Each profile checks that Desktop, UI and Finder have named
catalogs for its language before taking screenshots.
`all` checks for catalogs missing from the table. It tries
every profile even if an earlier one fails. The table samples combinations.
It does not cover every permutation of fonts, platforms, languages and sizes.

## Default coverage

The default run checks 24 scenarios, with 164 screenshot checkpoints and
163 comparisons between states. The counts below describe the English
Platinum profile. Genera uses a Listener in place of the desktop icons.

| Surface | Actions and assertions | PNGs |
| --- | --- | ---: |
| Desktop, welcome and Listener | Icon selection, keyboard focus, history and evaluation | 22 |
| Finder | Navigation, hidden files, ranges, create and rename, collision handling, grid refresh and file chooser filters | 33 |
| Applications and Control Panels | Rename and remove entries, select each panel including Security, navigate General tabs, change and restore keyboard preferences, focus each theme | 27 |
| Workspaces and previews | Restore a split, preserve the sidebar, edit and refresh Markdown and SVG previews, close the preview | 15 |
| Console | Filter errors, warnings and notes, then restore and refresh the full list | 6 |
| Guide | Walk all 11 topics, check readable text, key captions, button alignment, keyboard focus, back and finish | 14 |
| Automatic demonstrations | Check red marks on Home and Editor, Finder contents and stacking, keyboard focus, window roll and cleanup | 6 |
| Early installer | Replay the five startup stages in order, update a background pane, dismiss a failure and retry a locked install in both sizes | 21 |
| Setup Assistant | Choose a language, keyboard and appearance, go back and check progress through completion | 14 |
| Password setup | Check masking and mismatch feedback, then hit both buttons in a small pane | 6 |

The scenarios use temporary files, synthetic application entries and
fixed Console events. They exercise the chooser inside the test frame.
General changes preferences in memory. Appearance moves focus across
theme options without applying a new system theme.
The first-run checks use the launcher's dependency sequence with package
operations stubbed. They verify that omitting the Auth completion fails.
The assistant starts in Chinese or English and switches to the profile
language. Its progress summary must include all three choices. The Auth
client handles synthetic keys, including a mismatched confirmation that
clears both fields. No packages are downloaded, passwords set or choices saved.

The Guide's graphical check waits for real demonstration timers and
requires new red pixels on all four sides of the target. An unmarked
desktop must fail the same assertion. Genera checks manual opening because
it has no Home icon. The batch suite checks all nine demonstration actions
and their cleanup, using substitutes for external applications.

## Independent PR baseline

After **Desktop on Xvfb**, the **Visual baseline** job runs on a fresh
runner. It loads the comparator and [reference images](../test/visual/baselines)
from the PR base. It checks the report against the `visual-results` artifact
and compares every decoded RGBA pixel, ignoring PNG metadata. A missing,
extra, resized or changed checkpoint fails the comparison. The 34 initial
images come from [the Xvfb run for #326](https://github.com/LispMachineLab/lispm-desktop/actions/runs/53300002214/job/165063481293).
Only the exact pre-installation commit and its recorded PNG tree can
initialize the baseline. Other release profiles remain separate from this
Linux default-profile comparison.

After a successful comparison, CI checks that the verifier can fail. In
a temporary copy it substitutes `focus.png` for `vim.png` in General while
keeping the passing report. The verifier must exit 1 and identify a pixel
mismatch at that checkpoint alone. An unexpected pass, invalid input or
unrelated error fails CI. The same test applies to proposed references.

To reproduce the comparison, unpack `visual-results` into a directory
containing one `run-*` folder and choose a fresh output directory. Use
Python 3.10+ with Pillow and the checkout at the PR base.

```sh
python3 -I test/test_visual_baseline.py
python3 -I .github/actions/visual-baseline/verify.py \
  --baseline test/visual/baselines --actual visual-results --output diff
```

For an intentional UI change, review `visual-diff/summary.json` and the
before and after images. White pixels in the difference mask mark changes
between same-size frames. Commit only the intended PNG changes under
`test/visual/baselines/`. CI never writes references. It still reports
differences from the base and checks the entire proposed set against the
captured frames. An exact match passes automatically, without a separate
approval or manual re-run.

Keep **Visual baseline** required on `main`. Agent pins this shared action
to a specific Desktop commit and maintains its own reference images.

## Screenshot resolution

`VISUAL_RESOLUTION` sets a **maximum PNG size** in physical pixels. It
preserves the aspect ratio, never enlarges the frame and does not change
layout or input coordinates. A 1432×1088 Retina frame fits into 640×480 as
632×480. For one-pixel lines, small color changes or an exact release
reference, use `native`. Downsampling can hide fine differences.

```elisp
;; The ordinary screenshot API still defaults to native resolution.
(lispm-desktop-automation-screenshot :window 'selected :resolution '(640 480))
;; A single critical checkpoint can override the suite default.
(lispm-desktop-visual-capture "hairline" :resolution 'native)
```

The `desktop_screenshot` tool accepts `resolution` as a string such as
`"640x480"` or `"native"`. AppKit draws into a bitmap at the requested
size. With `x-export-frames` or an older loaded NS snapshot module,
ImageMagick resizes the native PNG locally if necessary. The capture
returns the actual dimensions and scale on each axis.

## Requirements and artifacts

- Python 3, ImageMagick 7 (`magick`) and graphical Emacs 30.1+ with SVG.
- For macOS NS, install Xcode Command Line Tools and use an Emacs with
  `emacs-module.h`. The existing screenshot API builds the display module.
  The launcher opens an Emacs app bundle in the background when it can
  resolve the executable to that bundle. An explicit bundle also works,
  e.g. `make test-visual EMACS=/Applications/Emacs.app`.
- Other graphical builds need PNG output from `x-export-frames`. On Linux
  CI with Cairo and SVG support, use `xvfb-run -a -s '-screen 0 1280x900x24' make test-visual`.
  A text terminal alone cannot run the visual suite.

Each invocation prints a fresh directory under `.cache/visual/`. Set
`VISUAL_OUTPUT` to change the parent. Preserve the entire run directory as
a CI artifact even on failure. A successful run has a zero exit status and
a passing `report.json`. A missing report, timeout, empty suite, skipped
scenario, missing checkpoint, setup error or failed assertion blocks the
check. A process that fails during startup may only leave a log.

The report records the display, font, look, language, frame and PNG sizes,
covered and missing IDs, test names, PNG paths, step inputs, scale factors,
compared regions and changed pixel counts. Use synthetic test data only.
The matrix has an overall `report.json` and one report per profile.
On a pixel mismatch, `NAME.diff.png` marks changed pixels in white within
the compared area. The runner also tries to capture `failure.png` at native
resolution before ERT restores its windows. A failed diagnostic leaves
the original error intact.

## Two ways to check a release

1. **Transition checks** run on every invocation without reference images.
   The desktop walks its registered icons by mouse and keyboard. It
   checks the look's selection treatment, an unaffected peer, wraparound
   and exact restoration. Genera has a root Listener instead of icons,
   so it checks editing, abort and recovery. The editor walks every
   available welcome action in both directions, verifies each focus
   indicator and clicks back into the prompt. The Listener checks editing,
   history and local evaluation. Changing `42` to `52` must change the first
   digit in place. Finder operates on a private directory and checks
   hidden files, click selection, range extension and contraction, select
   all, prefix search, opening a folder, history and parent navigation.
2. **Reference checks** additionally compare every named checkpoint with
   its image from a reviewed run. Use this mode to catch a persistent
   layout or color change that survives a round trip.

```sh
make test-visual LISPM_UI=../lispm-ui LISPM_KERNEL=../lispm-kernel/lisp \
  VISUAL_BASELINE=/path/to/reviewed/run-directory
```

Keep separate references per platform, Emacs build, fonts, resolution,
scale and window geometry. For `VISUAL_PROFILE=all` give the matrix root
as `VISUAL_BASELINE`. For a single profile use its own directory.
Keep the reference directory outside the new run.
The runner never creates or updates a reference. Missing images and
different dimensions fail. A reviewed checkpoint that is no longer
exercised fails too. Review intentional changes before promoting a
new run. These checks do not launch every application, run installation
or drive the entire startup sequence.

## Add a scenario

Add a trusted ERT test tagged `lispm-visual` to a file named
`test/visual/*-scenarios.el`. The launcher discovers these files in
sorted order. See [Finder](../test/visual/lispm-desktop-finder-scenarios.el)
and [Desktop](../test/visual/lispm-desktop-visual-scenarios.el). Choose
a unique test name and checkpoint names using letters, digits, underscores
or hyphens. Reserve `failure` for diagnostics. Mount a deterministic fixture,
then exercise the normal input handlers. The tests share a process. Bind
or reset any extra state your scenario introduces.

```elisp
(ert-deftest lispm-desktop-visual-prompt-round-trip ()
  "Type and clear a local expression."
  :tags '(lispm-visual)
  (lispm-desktop-visual--with-listener
   'editor
   (lambda (prompt)
     (let ((idle (lispm-desktop-visual-step "idle" :see (concat prompt "█"))))
       (lispm-desktop-visual-step "input" :type "7" :see "7█" :changed idle)
       (lispm-desktop-visual-step "clear" :key "DEL" :same idle)
       (should (equal lispm-desktop-genera--listener-input ""))))))
```

- `lispm-desktop-visual-step` accepts one of `:key`, `:type` or `:click`
  (visible text). It optionally waits for `:see`, takes the named shot,
  compares it with `:changed` or `:same` and returns the capture. Add
  `:region` to isolate the control and `:min` to require more changed pixels.
- For a registry of controls, declare expected IDs before traversal with
  `(lispm-desktop-visual-expect-coverage 'toolbar ids)`. After each control's
  assertions, call `(lispm-desktop-visual-cover 'toolbar id)`. Empty lists,
  duplicate entries, unknown IDs or unvisited controls fail the scenario.
  Counts describe these declared checks only.
- `lispm-desktop-automation-key` sends one bound Emacs key sequence.
  `lispm-desktop-automation-type` plays characters through the keymap,
  including control characters. Only supply trusted fixtures.
- `lispm-desktop-automation-click` takes a content-frame pixel position.
  `lispm-desktop-automation-click-text` requires one visible literal match
  or exact `lispm-ui-label`. Both send press and release events. Use
  `lispm-desktop-automation-text-positions` for absence and count assertions.
- `lispm-desktop-visual-wait` pumps events while polling a predicate.
  `lispm-desktop-visual-wait-for-text` returns one visible position.
  Both time out after two seconds by default. Use
  `lispm-desktop-visual-glyph-region` on an image button's position to
  check its focus ring independently of the prompt cursor.
- `lispm-desktop-visual-require-visible` requires one literal occurrence
  and checks each non-space glyph against the window body. It catches
  missing, hidden and partially clipped text. For an SVG, inspect the
  displayed image and compare the pixels in the relevant region.
- Input and capture default to `:window 'selected`. Target a frame,
  `'desktop` or a visible application ID explicitly. Capture defaults to
  the content frame. On NS, `:composite t` includes the surrounding
  floating frame and children, whose origin may differ from the input frame.
- `lispm-desktop-visual-compare` accepts two captures or a reference path
  followed by a capture. `:region '(x y width height)` uses logical
  pixels from the upper left. The runner scales its edges to physical PNG
  pixels. `:min` and `:max` bound the number of different RGBA pixels
  inclusively. Both default to zero. Use `:max nil` for an open upper
  bound. The separate `:tolerance` on a capture allows a maximum count
  for its reference comparison only, default zero.
