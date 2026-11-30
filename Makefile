.PHONY: build check check-agent-emacs
build:
	cargo build --locked

check: build
	cargo test --locked
	guile --no-auto-compile -L modules tests/runtime.scm
	guile --no-auto-compile -L modules tests/recovery.scm
	guile --no-auto-compile -L modules tests/sessions.scm
	guile --no-auto-compile -L modules tests/discovery.scm
	guile --no-auto-compile -L modules tests/jobs.scm
	guile --no-auto-compile -L modules tests/agents.scm
	guile --no-auto-compile -L modules tests/acp.scm
	guile --no-auto-compile -L modules tests/acp-transport.scm
	guile --no-auto-compile -L modules tests/orchestration.scm
	guile --no-auto-compile -L modules tests/daemon.scm
	guile --no-auto-compile -L modules tests/mcp.scm
	guile --no-auto-compile -L modules tests/stdio-transport.scm
	guile --no-auto-compile -L modules tests/isolated.scm
	guile --no-auto-compile -L modules tests/cli.scm

check-agent-emacs:
	emacsclient --eval '(progn (load "$(CURDIR)/elisp/weft-agent.el" nil t) (load "$(CURDIR)/tests/weft-agent-tests.el" nil t) (let ((stats (ert-run-tests-batch "^weft-agent-"))) (when (> (ert-stats-completed-unexpected stats) 0) (error "Weft agent ERT failures"))))'
