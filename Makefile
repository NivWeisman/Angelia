EMACS    ?= emacs
EMACSCMD := $(EMACS) -Q --batch -L lisp -L tests

.PHONY: test test-unit test-transport test-files test-resilience test-remote compare clean

test:
	$(EMACSCMD) -l tests/run-all.el --eval '(angelia-tests-run-all)'

# Benchmark + correctness comparison against TRAMP (file ops + dired).
# Not part of `make test': it is the only thing that uses TRAMP, it is slow
# (real ssh round-trips), and it is meant to be read, not gated on.
compare:
	$(EMACSCMD) -l tests/compare-tramp.el --eval '(angelia-compare-run)'

test-unit:
	$(EMACSCMD) -l tests/run-all.el --eval '(angelia-tests-run-layer 0)'

test-transport:
	$(EMACSCMD) -l tests/run-all.el --eval '(angelia-tests-run-layer 1)'

test-files:
	$(EMACSCMD) -l tests/run-all.el --eval '(angelia-tests-run-layer 2)'

test-resilience:
	$(EMACSCMD) -l tests/run-all.el --eval '(angelia-tests-run-layer 3)'

# End-to-end tests on a real host: make test-remote HOST=myhost [DIR=/scratch/me]
# Everything happens in one new directory under DIR (default /tmp), removed after.
test-remote:
	$(if $(HOST),ANGELIA_TEST_HOST=$(HOST)) $(if $(DIR),ANGELIA_TEST_DIR=$(DIR)) \
	$(EMACSCMD) -l tests/run-all.el --eval '(angelia-tests-run-remote)'

clean:
	find lisp tests -name '*.elc' -delete
	rm -rf tests/tmp
