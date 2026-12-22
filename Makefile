SCHEME ?= scheme
CAP ?=
AI_DIR ?= ../chez-ai
JSON_DIR ?= ../chez-json
SQLITE_DIR ?= ../chez-sqlite
DIGEST_DIR ?= ../chez-digest
HOST_DIR ?= ../chez-host
LIBCURL_DIR ?= ../chez-libcurl
TEST_DIR ?= ../chez-test
LEVEL ?= 2
OBJ := build/o$(LEVEL)
# The dependencies are compiled here from their sources, as building them
# in place would also build their tests, which have dependencies of their
# own. The generated libraries are those that their own Makefiles write.
SOURCES := $(foreach dir,$(AI_DIR) $(JSON_DIR) $(SQLITE_DIR) $(DIGEST_DIR) $(HOST_DIR) $(LIBCURL_DIR) $(TEST_DIR),$(dir)/src) \
  $(SQLITE_DIR)/build/gen $(LIBCURL_DIR)/build/gen
empty :=
space := $(empty) $(empty)
DEPENDENCIES := $(subst $(space),:,$(strip $(SOURCES:%=%::$(OBJ)/dependencies)))
LIBDIRS := src::$(OBJ)/src:tests/lib::$(OBJ)/tests/lib:$(DEPENDENCIES)
TESTS := $(sort $(wildcard tests/*-test.sps))
RUN = $(CAP) env SCHEME='$(SCHEME)' LIBDIRS='$(LIBDIRS)' OBJ='$(OBJ)' $(SCHEME) --libdirs '$(LIBDIRS)' --program

.PHONY: deps build test clean $(TESTS:%=run/%)

deps:
	$(MAKE) -C $(LIBCURL_DIR) SCHEME=$(SCHEME) CAP='$(CAP)' curl
	$(MAKE) -C $(SQLITE_DIR) SCHEME=$(SCHEME) CAP='$(CAP)' sqlite

# (host) includes this file from the working folder.
build/host/layout.ss: $(HOST_DIR)/src/host/layout.c
	$(MAKE) -C $(HOST_DIR) layout LAYOUT=$(abspath $@)

# Phony so that Chez, which tracks what each object was built against,
# decides what is stale.
build: build/host/layout.ss
	$(CAP) $(SCHEME) -q --libdirs '$(DEPENDENCIES)' --script build.ss $(LEVEL) $(OBJ)

test: $(TESTS:%=run/%)

# chez-test reports a failure on standard error and still exits 0, so a test
# file that writes there fails.
$(TESTS:%=run/%): run/%: build
	@err=$$(mktemp); \
	$(RUN) ./$(OBJ)/$(*:.sps=.so) 2> $$err; \
	status=$$?; cat $$err >&2; \
	if [ $$status -ne 0 ] || [ -s $$err ]; then rm -f $$err; echo "FAIL $*" >&2; exit 1; fi; \
	rm -f $$err

clean:
	rm -rf build
