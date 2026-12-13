.PHONY: test

AZDO_CORE_DIR ?= ../azdo-core

test:
	cask install
	cask exec buttercup -L test/ -L $(AZDO_CORE_DIR)
