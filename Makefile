EMACS ?= emacs
EL := project-workspaces.el
TEST_EL := test/project-workspaces-test.el
COVERAGE_FILE ?= coverage.lcov
BATCH := $(EMACS) -Q --batch -L . -L test
WITH_PKGS := $(BATCH) -f package-initialize

.PHONY: all compile checkdoc relint lint test coverage clean

all: compile checkdoc relint lint test

compile:
	$(BATCH) --eval '(setq byte-compile-error-on-warn t)' -f batch-byte-compile $(EL) $(TEST_EL)

checkdoc:
	$(BATCH) --eval "(progn (require 'checkdoc) \
	  (setq checkdoc-diagnostic-buffer \"*checkdoc*\") \
	  (with-current-buffer (find-file-noselect \"$(EL)\") \
	    (checkdoc-current-buffer t)) \
	  (with-current-buffer (get-buffer-create \"*checkdoc*\") \
	    (goto-char (point-min)) \
	    (when (re-search-forward \"^$(EL):\" nil t) \
	      (message \"%s\" (buffer-string)) (kill-emacs 1))))"

relint:
	$(WITH_PKGS) -l relint -f relint-batch $(EL)

# `project-workspaces-setup' intentionally uses `with-eval-after-load' for optional
# integrations; print those warnings without failing CI on them.
lint:
	$(WITH_PKGS) -l package-lint --eval '(setq package-lint-batch-fail-on-warnings nil)' -f package-lint-batch-and-exit $(EL)

test:
	$(BATCH) -l $(TEST_EL) -f ert-run-tests-batch-and-exit

coverage:
	rm -f $(EL:.el=.elc) $(TEST_EL:.el=.elc) $(COVERAGE_FILE)
	$(WITH_PKGS) -l undercover \
	  --eval '(progn (setq undercover-force-coverage t) (undercover "$(EL)" (:report-file "$(COVERAGE_FILE)") (:report-format (quote lcov)) (:merge-report nil) (:send-report nil)))' \
	  -l $(TEST_EL) \
	  --eval '(let ((r (ert-run-tests-batch))) (princ (format "\n%s\n" (undercover-text--create-report))) (kill-emacs (if (zerop (ert-stats-completed-unexpected r)) 0 1)))'

clean:
	rm -rf *.elc test/*.elc $(COVERAGE_FILE) coverage.txt
