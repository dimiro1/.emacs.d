EMACS ?= emacs
BATCH = $(EMACS) -Q --batch --init-directory "$(CURDIR)" -l scripts/setup.el

.PHONY: bootstrap check test doctor

bootstrap:
	$(BATCH) -l scripts/bootstrap.el
	$(MAKE) doctor check

doctor:
	$(BATCH) -l scripts/doctor.el

check:
	$(BATCH) -l scripts/check.el

test:
	$(BATCH) -l scripts/load.el -l tests/miro-tests.el -f ert-run-tests-batch-and-exit
