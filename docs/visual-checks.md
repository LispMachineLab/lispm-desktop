# Visual checks before a Desktop release

Run from the Desktop checkout you plan to ship. Point `LISPM_UI` and
`LISPM_KERNEL` at the corresponding release checkouts. The defaults look
for siblings named `lispm-ui` and `lispm-kernel`.

```sh
make test
make test-visual
```

The second command starts a fresh graphical Emacs with a temporary home.
It loads the Desktop surface, editor, UI and local process library.
It disables the built-in agent and does not load the user's init file,
Agent checkout, model client or package installer. Python only launches
Emacs, bounds the run and checks the report. LispM drives its own keymaps,
takes screenshots and decides pass or fail with ERT. ImageMagick counts
changed pixels locally. No screen recording, OCR, model or OS mouse is used.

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

The report records the display, font, look, language, test names, PNG paths,
dimensions, scale factors, compared regions and changed pixel counts.
On a pixel mismatch, `NAME.diff.png` marks changed pixels in white within
the compared area. The runner also tries to capture `failure.png` before
ERT restores its windows. A failed diagnostic leaves the original error intact.

## Two ways to check a release

1. **Transition checks** run on every invocation. Selecting Home must
   change the icon and label pixels and leave the editor icon alone. Down reverses those
   roles. Escape must restore the original desktop pixel for pixel. On the
   welcome screen, Tab must visibly focus the New File button. Clicking
   the command prompt restores it. Typing and submitting `(+ 40 2)` must
   show the local result `42`. A second expression yields `52`. The pixels
   of the first result digit must change in place, so clearing the input
   cannot satisfy the assertion. These checks need no reference images.
2. **Reference checks** additionally compare every named checkpoint with
   its image from a reviewed run. Use this mode to catch a persistent
   layout or color change that survives a round trip.

```sh
make test-visual LISPM_UI=../lispm-ui LISPM_KERNEL=../lispm-kernel/lisp \
  VISUAL_BASELINE=/path/to/reviewed/run-directory
```

Keep separate references per platform, Emacs build, fonts, scale and
window geometry. Keep the reference directory outside the new run.
The runner never creates or updates a reference. Missing images and
different dimensions fail. Review intentional changes before promoting a
new run. The default suite uses English and Platinum, and covers two real
views. It does not exercise installation, the complete startup sequence
or other applications.

## Add a scenario

Add a trusted ERT test tagged `lispm-visual` to
[the scenarios](../test/visual/lispm-desktop-visual-scenarios.el). Choose
a unique test name and checkpoint names using letters, digits, underscores
or hyphens. Reserve `failure` for diagnostics. Mount a deterministic fixture,
then exercise the normal input handlers. The tests share a process. Bind
or reset any extra state your scenario introduces.

```elisp
(ert-deftest lispm-desktop-visual-previous-icon ()
  "Press Up on a clean desktop and check that selection wraps."
  :tags '(lispm-visual)
  (switch-to-buffer (lispm-desktop-buffer))
  (lispm-desktop--render (selected-window))
  (should-not lispm-desktop--selected)
  (let ((idle (lispm-desktop-visual-capture "idle")))
    (lispm-desktop-automation-key "<up>")
    (should (eq lispm-desktop--selected 'trash))
    (lispm-desktop-visual-compare
     idle (lispm-desktop-visual-capture "trash")
     :region (lispm-desktop-visual--icon 'trash) :min 32 :max nil)
    (lispm-desktop-automation-key "<escape>")
    (lispm-desktop-visual-compare
     idle (lispm-desktop-visual-capture "restored"))))
```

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
