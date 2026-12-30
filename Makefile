EMACS ?= emacs
GPTEL_DIR ?= ../gptel
RUNNER_DIR ?= ../gptel-runner
EXTRA_LOAD_PATH ?=

ELFILES := $(filter-out %-autoloads.el %-pkg.el,$(wildcard gptel-*.el))
BATCH = $(EMACS) -Q --batch --eval '(setq load-prefer-newer t)' -L "$(GPTEL_DIR)" $(EXTRA_LOAD_PATH)

# Keep package discovery, skills, caches and sessions out of the user's home.
ISOLATE = set -eu; \
  home=$$(mktemp -d "$${TMPDIR:-/tmp}/gptel-agent.XXXXXXXX"); \
  trap 'rm -rf "$$home"' EXIT; \
  unset EMACSLOADPATH EMACSNATIVELOADPATH XDG_CONFIG_HOME XDG_CACHE_HOME XDG_DATA_HOME; \
  export HOME="$$home"
STAGE = mkdir "$$home/package"; cp -R agents skills canvas "$$home/package/"
SOURCES = $(STAGE); cp $(ELFILES) "$$home/package/"
TEST_SOURCES = $(SOURCES); mkdir "$$home/package/test"; cp test/*.el "$$home/package/test/"
ERT = -L "$$home/package/test" -l "$$home/package/test/run-tests.el"

.PHONY: check clean compile clean-build test integration-test

check: clean-build test

clean:
	$(RM) gptel-agent*.elc gptel-canvas*.elc gptel-ediff-prehook.elc test/gptel-agent*.elc test/gptel-canvas*.elc

compile: clean
	@$(ISOLATE); \
	  $(BATCH) -L . --eval '(setq byte-compile-error-on-warn t)' \
	    -f batch-byte-compile $(ELFILES)

clean-build: compile
	@$(ISOLATE); $(STAGE); \
	  cp $(ELFILES:.el=.elc) "$$home/package/"; \
	  $(BATCH) -L "$$home/package" -l test/clean-startup.el -f ert-run-tests-batch-and-exit

# Test doubles for inlined functions need interpreted callers.  Staging just
# the sources also lets these targets run in a checkout with stale bytecode.
test:
	@$(ISOLATE); $(TEST_SOURCES); \
	  $(BATCH) -L "$$home/package" $(ERT)

integration-test:
	@$(ISOLATE); $(TEST_SOURCES); \
	  $(BATCH) -L "$$home/package" -L "$(RUNNER_DIR)" \
	    --eval "(require 'gptel-runner)" $(ERT)
	@$(ISOLATE); $(SOURCES); \
	  $(BATCH) -L "$$home/package" -L "$(RUNNER_DIR)" -L "$(RUNNER_DIR)/test" \
	    -l gptel-runner-delegation-test -f ert-run-tests-batch-and-exit
