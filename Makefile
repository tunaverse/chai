# kernel/ builds the program in its own folder, and takes SCHEME and CC.
PYTHON ?= python3
# The tests share one folder of fetched libraries, as building them takes long.
export CHAI_STORE ?= $(CURDIR)/build/store

.PHONY: exe test kill breaks

exe:
	$(MAKE) -C kernel exe NAME=chai TITLE=Chai PROGRAM=$(CURDIR)
	mkdir -p build && ln -sfn ../kernel/build/bin build/bin

test: exe
	build/bin/chai --test plugins/*
	$(PYTHON) tests/cases.py
	$(PYTHON) tests/tree_cases.py
	$(PYTHON) tests/commands.py
	$(PYTHON) tests/service.py
	$(PYTHON) tests/faults.py
	$(PYTHON) tests/conversation.py
	$(PYTHON) tests/chatgpt.py

# These take long, so they are not part of test.
SEED ?= 1
KILLS ?= 200
kill: exe
	$(PYTHON) tests/kill.py $(SEED) $(KILLS)

# Breaks one property at a time and expects a test to notice; Linux only.
breaks: exe
	$(PYTHON) tests/mutants.py
