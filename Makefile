.PHONY: build check check-agent-emacs
# The view language comes from Hearth: installed on Guile's load path, or this checkout.
HEARTH_SCHEME ?= $(HOME)/src/hearth/scheme
# Resolve profile symlinks so linker RUNPATHs remain valid inside Bubblewrap.
export RUSTFLAGS := $(RUSTFLAGS) -C linker=$(shell readlink -f "$(shell command -v $(CC))")

build:
	cargo build --locked

check: build
	cargo test --locked
	guile --no-auto-compile -L modules tests/runtime.scm
	guile --no-auto-compile -L modules tests/namespaces.scm
	guile --no-auto-compile -L modules tests/state.scm
	guile --no-auto-compile -L modules tests/recovery.scm
	guile --no-auto-compile -L modules tests/ownership.scm
	guile --no-auto-compile -L modules tests/sessions.scm
	guile --no-auto-compile -L modules tests/discovery.scm
	guile --no-auto-compile -L modules tests/jobs.scm
	guile --no-auto-compile -L modules tests/emacs.scm
	guile --no-auto-compile -L modules tests/agents.scm
	guile --no-auto-compile -L modules tests/acp.scm
	guile --no-auto-compile -L modules tests/acp-attach.scm
	guile --no-auto-compile -L modules tests/conversation.scm
	guile --no-auto-compile -L modules tests/participant.scm
	guile --no-auto-compile -L modules tests/acp-transport.scm
	guile --no-auto-compile -L modules tests/orchestration.scm
	guile --no-auto-compile -L modules tests/daemon.scm
	guile --no-auto-compile -L modules tests/mcp.scm
	guile --no-auto-compile -L modules tests/stdio-transport.scm
	guile --no-auto-compile -L modules tests/transport-request.scm
	guile --no-auto-compile -L modules tests/isolated.scm
	guile --no-auto-compile -L modules tests/namespace-isolated.scm
	guile --no-auto-compile -L modules tests/cli.scm
	guile --no-auto-compile -L modules tests/stage.scm
	guile --no-auto-compile -L modules tests/stage-runtime.scm
	guile --no-auto-compile -L modules tests/guide.scm
	guile --no-auto-compile -L modules tests/stage-isolated.scm
	guile --no-auto-compile -L modules -L $(HEARTH_SCHEME) tests/views.scm
	guile --no-auto-compile -L modules tests/stage-integration.scm
	guile --no-auto-compile -L modules tests/effect-outcomes.scm
	guile --no-auto-compile -L modules tests/effect-integration.scm
	guile --no-auto-compile -L modules tests/console.scm
	guile --no-auto-compile -L modules tests/console-identity.scm
	guile --no-auto-compile -L modules tests/console-mcp.scm
	guile --no-auto-compile -L modules tests/console-cli.scm
	guile --no-auto-compile -L modules tests/console-e2e.scm

check-agent-emacs:
	emacsclient --eval '(progn (load "$(CURDIR)/elisp/weft-agent.el" nil t) (load "$(CURDIR)/tests/weft-agent-tests.el" nil t) (let ((stats (ert-run-tests-batch "^weft-agent-"))) (when (> (ert-stats-completed-unexpected stats) 0) (error "Weft agent ERT failures"))))'
