EMACS ?= emacs
# lisp/ of lispm-browser, the browser the desktop draws: a checkout beside
# this one by default, as lispm-desktop-deps.el looks for it.
LISPM_BROWSER ?= ../lispm-browser/lisp
# lisp/ of lispm-agent, whose editor's agents the desktop draws.
LISPM_AGENT ?= ../lispm-agent/lisp
# MCP-backed forms use the Agent test dependency when available.
MCP_LOAD = $(addprefix -L ,$(wildcard $(LISPM_AGENT)/../.deps/mcp-*/))
# LispM UI (including Kit, Finder, and Prebuilt), with which the desktop draws
# forms, translates words, and manages files: a checkout beside this one by
# default, as lispm-desktop-deps.el looks for it.
LISPM_UI ?= ../lispm-ui
LISPM_UI_LOAD = -L $(LISPM_UI) $(foreach dir,$(wildcard $(LISPM_UI)/src/*),-L $(dir))
# lispm-stickies, whose notes the desktop shows: bundled under builtin/stickies.
LISPM_STICKIES ?= builtin/stickies
# lispm-auth, whose store the desktop opens at the first start: under
# lispm-auth by default, as lispm-desktop-deps.el looks for it.
LISPM_AUTH ?= ../lispm-auth
# lispm-kernel/lisp, which provides runtime primitives (lispm-exec,
# lispm-local-http, lispm-websocket) and the kernel client.
LISPM_KERNEL ?= ../lispm-kernel/lisp
STICKIES = $(if $(wildcard $(LISPM_STICKIES)/lispm-stickies.el),-L $(LISPM_STICKIES))
LISPM_FINDER_DIR := $(if $(wildcard builtin/finder/lispm-finder.el),builtin/finder,$(if $(wildcard ../builtin/finder/lispm-finder.el),../builtin/finder,))
FINDER_LOAD = $(if $(LISPM_FINDER_DIR),-L $(LISPM_FINDER_DIR))
FINDER_SOURCES = $(if $(LISPM_FINDER_DIR),$(wildcard $(LISPM_FINDER_DIR)/*.el $(LISPM_FINDER_DIR)/*/*.el))
FINDER_ELCS = $(FINDER_SOURCES:.el=.elc)
# Package workflow tests must never discover the user's installed packages.
TEST_PROFILE = --eval '(setq user-emacs-directory (file-name-as-directory (make-temp-file "lispm-desktop-test-profile-" t)) package-user-dir (expand-file-name "elpa" user-emacs-directory) package-directory-list nil package-alist nil)'
VISUAL_OUTPUT ?= .cache/visual
LISPM_APP ?= /Applications/LispM.app
INTERACTION_OUTPUT ?= .cache/interaction
BENCH_REPEATS ?= 4
BENCH_OUTPUT ?= docs/frp-csp-benchmark.json

.PHONY: test test-visual test-interaction compile i18n native native-test pin bench

# Tests stub a few primitives; the code they test runs uncompiled, so the
# native compiler need not build trampolines for them, which takes seconds.
# The terminals' tests use the module `make native' built, if any.
test:
	$(EMACS) -Q --batch $(TEST_PROFILE) --eval '(setq native-comp-enable-subr-trampolines nil)' \
	  --eval "(setq lispm-desktop-term-module-source 'build)" \
	  -L lisp $(FINDER_LOAD) $(LISPM_UI_LOAD) -L $(LISPM_KERNEL) -L $(LISPM_BROWSER) -L $(LISPM_AGENT) $(MCP_LOAD) -L $(LISPM_AUTH) $(STICKIES) -l test/lispm-desktop-test.el \
	  -l test/lispm-desktop-installer-screen-test.el \
	  -l test/lispm-desktop-deps-refresh-test.el \
	  -l test/lispm-desktop-store-defaults-test.el \
	  -l test/lispm-desktop-store-dependency-test.el \
	  -l test/lispm-desktop-update-safety-test.el \
	  -l test/lispm-desktop-beta-channel-test.el \
	  -l test/lispm-desktop-watchdog-test.el \
	  -l test/lispm-desktop-app-manager-test.el \
	  -l test/lispm-desktop-auth-test.el \
	  -l test/lispm-desktop-documents-test.el \
	  -l test/lispm-desktop-preview-test.el \
	  -l test/lispm-desktop-bundles-test.el \
	  -l test/lispm-desktop-split-compat-test.el \
	  -l test/lispm-desktop-welcome-test.el \
	  -L test/visual -L test/interaction -l test/lispm-desktop-automation-input-test.el \
	  -l test/lispm-desktop-interaction-test.el \
	  -l test/lispm-desktop-visual-pixels-test.el \
	  -l test/lispm-desktop-visual-test.el \
	  -l test/lispm-desktop-visual-controls-test.el \
	  -l test/lispm-desktop-visual-genera-test.el \
	  -l test/lispm-desktop-visual-sidebar-test.el \
	  -l test/lispm-desktop-visual-surface-test.el \
	  -l test/lispm-desktop-pointer-interaction-test.el \
	  -l test/lispm-desktop-sidebar-interaction-test.el \
	  -l test/lispm-desktop-early-test.el \
	  -l test/lispm-desktop-agent-optional-test.el \
	  -l test/lispm-desktop-boundaries-test.el \
	  -l test/lispm-desktop-app-ui-ownership-test.el \
	  -l test/lispm-desktop-workspace-test.el \
	  -f ert-run-tests-batch-and-exit
	$(EMACS) -Q --batch $(TEST_PROFILE) --eval '(setq native-comp-enable-subr-trampolines nil)' \
	  $(FINDER_LOAD) $(LISPM_UI_LOAD) \
	  -l $(LISPM_FINDER_DIR)/test/lispm-finder-test.el -f ert-run-tests-batch-and-exit
	EMACS="$(EMACS)" sh test/install-update-safety.sh

# Graphical release checks.  Keep them separate from the batch ERT suite.
test-visual:
	python3 scripts/test-visual.py --emacs "$(EMACS)" --ui "$(LISPM_UI)" \
	  --kernel "$(LISPM_KERNEL)" --output "$(VISUAL_OUTPUT)" \
	  $(if $(VISUAL_BASELINE),--baseline "$(VISUAL_BASELINE)")

# Use the kernel built from the same checkout as the Emacs client.
test-interaction:
	$(if $(LISPM_KERNEL_PROGRAM),,$(MAKE) -C "$(LISPM_KERNEL)/.." all)
	python3 -B scripts/test-interaction.py --app "$(LISPM_APP)" --ui "$(LISPM_UI)" \
	  --agent "$(LISPM_AGENT)" --browser "$(LISPM_BROWSER)" --auth "$(LISPM_AUTH)" \
	  --kernel "$(LISPM_KERNEL)" --output "$(INTERACTION_OUTPUT)" \
	  $(if $(filter 1 true,$(INTERACTION_JIT)),--jit) $(if $(filter 1 true,$(INTERACTION_CONTROL_STRIP)),--control-strip) \
	  $(if $(INTERACTION_ELPA),--elpa "$(INTERACTION_ELPA)") \
	  --program "$(or $(LISPM_KERNEL_PROGRAM),$(LISPM_KERNEL)/../build/lispm-kernel)"

# The messages each catalog of i18n/ lacks, and those it holds that the code
# no longer gives; the tests fail on either.
i18n:
	$(EMACS) -Q --batch $(TEST_PROFILE) --eval '(setq native-comp-enable-subr-trampolines nil)' \
	  -L lisp $(LISPM_UI_LOAD) -L $(LISPM_KERNEL) -L $(LISPM_BROWSER) -L $(LISPM_AGENT) -l test/lispm-desktop-test.el \
	  -f lispm-desktop-test-report-catalogs

# A check: the .elc files are removed again, as they would shadow the
# sources of a checkout Emacs loads from.
compile:
	$(EMACS) -Q --batch --eval '(package-initialize)' --eval '(setq byte-compile-error-on-warn t)' -L lisp $(FINDER_LOAD) $(LISPM_UI_LOAD) -L $(LISPM_KERNEL) -L $(LISPM_BROWSER) -L $(LISPM_AGENT) -L $(LISPM_AUTH) \
	  -f batch-byte-compile lisp/*.el lisp/*/*.el $(FINDER_SOURCES) bench/*.el; \
	status=$$?; rm -f lisp/*.elc lisp/*/*.elc $(FINDER_ELCS) bench/*.elc $(LISPM_UI)/*.elc $(LISPM_BROWSER)/*.elc $(LISPM_AGENT)/*.elc; exit $$status

bench:
	python3 scripts/bench-frp-csp.py --emacs $(EMACS) --repeats $(BENCH_REPEATS) \
	  --ui $(LISPM_UI) --agent $(LISPM_AGENT) --output $(BENCH_OUTPUT)

# lispm-desktop-term's module: terminals emulated off Emacs's thread, in Rust.
# lispm-desktop downloads it, checked, unless lispm-desktop-term-module-source
# is `build': then it builds it itself at the first start, and again at a
# start that finds its sources changed.
native:
	cd native/lispm-desktop-term && cargo build --release

# The module's own tests, which need no Emacs.
native-test:
	cd native/lispm-desktop-term && cargo test --locked

# The SHA-256 of the modules the terminal module workflow published for the
# sources, written into lisp/lispm-desktop-term-sums.eld: a release of LispM
# pins its own sources, so its downloads are checked against them.
pin:
	EMACS=$(EMACS) python3 scripts/pin-term-module.py
