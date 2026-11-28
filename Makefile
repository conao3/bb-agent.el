## Makefile

PACKAGE_NAME := bb-agent
EMACS ?= emacs
VOW_URL := https://github.com/conao3/vow.el

.PHONY: all
all: help

.PHONY: help
help:
	$(info )
	$(info Commands)
	$(info ========)
	$(info   - make          # Show this help)
	$(info   - make deps     # Install vow from GitHub into .keg)
	$(info   - make build    # Compile Elisp files)
	$(info   - make lint     # Lint Elisp files)
	$(info   - make test     # Compile Elisp files and run the tests)
	$(info   - make check    # Run lint and test)
	$(info   - make clean    # Clean compiled files)
	$(info )

.PHONY: deps
deps:
	$(EMACS) -Q --batch --eval "(progn (setq user-emacs-directory (expand-file-name (format \".keg/%s/\" emacs-version)) package-user-dir (expand-file-name \"elpa\" user-emacs-directory)) (make-directory user-emacs-directory t) (package-initialize) (unless (package-installed-p (quote vow)) (package-vc-install \"$(VOW_URL)\")))"

.PHONY: build
build: deps
	keg build

.PHONY: lint
lint: deps
	keg lint

.PHONY: test
test: build
	keg exec $(EMACS) --batch -L . -l test/$(PACKAGE_NAME)-tests.el -f cort-test-run

.PHONY: check
check: lint test

.PHONY: clean
clean:
	keg clean
