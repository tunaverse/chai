SCHEME ?= scheme
PYTHON ?= python3
CAP ?=
AI_DIR ?= ../chez-ai
JSON_DIR ?= ../chez-json
SQLITE_DIR ?= ../chez-sqlite
DIGEST_DIR ?= ../chez-digest
HOST_DIR ?= ../chez-host
NET_DIR ?= ../chez-net
PROCESS_DIR ?= ../chez-process
LIBCURL_DIR ?= ../chez-libcurl
CURL_SOURCE ?= $(LIBCURL_DIR)/vendor/curl
TEST_DIR ?= ../chez-test
LEVEL ?= 2
DARWIN := $(filter Darwin,$(shell uname -s))
SHARED := $(if $(DARWIN),dylib,so)
comma := ,
OBJ := build/o$(LEVEL)
# The dependencies are compiled here from their sources, as building them
# in place would also build their tests, which have dependencies of their
# own. The generated libraries are those that their own Makefiles write.
SOURCES := $(foreach dir,$(AI_DIR) $(JSON_DIR) $(SQLITE_DIR) $(DIGEST_DIR) $(HOST_DIR) $(NET_DIR) $(PROCESS_DIR) $(LIBCURL_DIR) $(TEST_DIR),$(dir)/src)
GENERATED := $(SQLITE_DIR)/build/gen $(LIBCURL_DIR)/build/gen
empty :=
space := $(empty) $(empty)
compiled-to = $(subst $(space),:,$(strip $(1:%=%::$(2))))
DEPENDENCIES := $(call compiled-to,$(SOURCES) $(GENERATED),$(OBJ)/dependencies)
PLUGIN_SOURCES := $(sort $(wildcard plugins/*/src))
plugin-dirs = $(subst $(space),:,$(strip $(foreach dir,$(PLUGIN_SOURCES),$(dir)::$(1)/$(dir))))
LIBDIRS := src::$(OBJ)/src:program::$(OBJ)/program:$(call plugin-dirs,$(OBJ)):tests/lib::$(OBJ)/tests/lib:$(DEPENDENCIES)
TESTS := $(sort $(wildcard tests/*-test.sps))
RUN = $(CAP) env SCHEME='$(SCHEME)' LIBDIRS='$(LIBDIRS)' OBJ='$(OBJ)' $(SCHEME) --libdirs '$(LIBDIRS)' --program

.PHONY: deps build program test cases kill disk real clean $(TESTS:%=run/%)

deps:
	$(MAKE) -C $(LIBCURL_DIR) SCHEME=$(SCHEME) CAP='$(CAP)' curl
	$(MAKE) -C $(SQLITE_DIR) SCHEME=$(SCHEME) CAP='$(CAP)' sqlite

# (host) and (net) include these files from the working folder.
LAYOUTS := build/host/layout.ss build/net/layout.ss
build/host/layout.ss: $(HOST_DIR)/src/host/layout.c
	$(MAKE) -C $(HOST_DIR) layout LAYOUT=$(abspath $@)
build/net/layout.ss: $(NET_DIR)/src/net/layout.c
	$(MAKE) -C $(NET_DIR) layout LAYOUT=$(abspath $@)

PROCESS_SHIM := $(OBJ)/dependencies/process/libchez-process.so
PROCESS_SOURCES := $(PROCESS_DIR)/src/process/shim.c $(PROCESS_DIR)/src/process/system-$(if $(DARWIN),darwin,linux).c
$(PROCESS_SHIM): $(PROCESS_SOURCES) $(PROCESS_DIR)/src/process/system.h
	@mkdir -p $(@D)
	$(MAKE) -C $(PROCESS_DIR) OBJ=$(abspath build/process) $(abspath build/process)/src/process/libchez-process.so
	cp build/process/src/process/libchez-process.so $@

# Phony so that Chez, which tracks what each object was built against,
# decides what is stale.
build: $(LAYOUTS) $(PROCESS_SHIM)
	$(CAP) $(SCHEME) -q --libdirs '$(DEPENDENCIES)' --script build.ss $(LEVEL) $(OBJ)

# The program is one file. SQLite, libcurl and the process shim are linked
# into it, so the libraries that name their shared objects name none here,
# which is the program itself. OpenSSL stays the system's own, as
# chez-digest finds it there and one process should have one of it.
EXE := build/exe
EXE_DEPENDENCIES := $(call compiled-to,$(SOURCES) $(EXE)/gen,$(EXE)/dependencies)
EXE_LIBDIRS := src::$(EXE)/src:program::$(EXE)/program:$(call plugin-dirs,$(EXE)):$(EXE_DEPENDENCIES)
# make install puts scheme in PREFIX/bin, away from the archives that the
# program links, which go in PREFIX/lib/csvVERSION/MACHINE.
CHEZ_DIR = $(patsubst %/,%,$(dir $(firstword $(wildcard $(dir $(shell command -v $(SCHEME)))scheme.h $(dir $(shell command -v $(SCHEME)))../lib/csv$(shell $(SCHEME) --version 2>&1)/*/scheme.h))))

$(EXE)/gen/sqlite/shared-object.sls: $(SQLITE_DIR)/build/gen/sqlite/shared-object.sls
	@mkdir -p $(@D)
	sed 's/(define sqlite-shared-object "[^"]*")/(define sqlite-shared-object #f)/' $< > $@
	grep -q '(define sqlite-shared-object #f)' $@
$(EXE)/gen/libcurl/layout.sls: $(LIBCURL_DIR)/build/gen/libcurl/layout.sls
	@mkdir -p $(@D)
	sed 's/(define curl-shared-object "[^"]*")/(define curl-shared-object #f)/' $< > $@
	grep -q '(define curl-shared-object #f)' $@

$(EXE)/sqlite3.o: $(SQLITE_DIR)/build/sqlite/sqlite3.c
	@mkdir -p $(@D)
	$(CAP) $(CC) $(shell $(MAKE) -s -C $(SQLITE_DIR) -f Makefile -f $(abspath program/boot/print.mk) print-SQLITE_CFLAGS) -I$(SQLITE_DIR)/build/sqlite -c -o $@ $<

# As chez-libcurl builds it, but for the kind of library.
$(EXE)/curl/lib/libcurl.a: $(LIBCURL_DIR)/build/curl/options
	@mkdir -p $(EXE)/curl
	$(CAP) cmake -S $(CURL_SOURCE) -B $(EXE)/curl $$(cat $<) -DBUILD_SHARED_LIBS=OFF \
	  -DBUILD_STATIC_LIBS=ON -DBUILD_CURL_EXE=OFF > $(EXE)/curl/configure.log 2>&1 || \
	  { cat $(EXE)/curl/configure.log; exit 1; }
	env -u MAKEFLAGS -u MAKELEVEL -u MFLAGS $(CAP) cmake --build $(EXE)/curl --target libcurl_static

ARCHIVE_DIRS := $(foreach library,zlib libbrotlidec libbrotlicommon libzstd,$(shell pkg-config --variable=libdir $(library)))
archive = $(or $(firstword $(wildcard $(ARCHIVE_DIRS:%=%/lib$(1).a))),-l$(1))
# Homebrew keeps openssl@3 out of pkg-config's own path.
OPENSSL_LIBRARIES = $(shell $(if $(DARWIN),PKG_CONFIG_PATH=$$(brew --prefix openssl@3)/lib/pkgconfig )pkg-config --libs libssl libcrypto)
LINK_CURL := $(if $(DARWIN),-Wl$(comma)-force_load$(comma)$(EXE)/curl/lib/libcurl.a,-Wl$(comma)--whole-archive $(EXE)/curl/lib/libcurl.a -Wl$(comma)--no-whole-archive)
SYSTEM_LIBRARIES := $(if $(DARWIN),-liconv -lm -lncurses -framework CoreFoundation -framework CoreServices -framework SystemConfiguration -framework Security,-lm -ltinfo -ldl -lpthread)

program: $(LAYOUTS) $(PROCESS_SHIM) $(EXE)/gen/sqlite/shared-object.sls $(EXE)/gen/libcurl/layout.sls $(EXE)/sqlite3.o $(EXE)/curl/lib/libcurl.a
	@mkdir -p $(EXE)/boot build/bin
	$(CAP) $(SCHEME) -q --libdirs '$(EXE_DEPENDENCIES)' --script build.ss 2 $(EXE) program
	$(CAP) $(SCHEME) -q --libdirs '$(EXE_LIBDIRS)' --script program/boot/make-boot.ss $(CHEZ_DIR) $(EXE) $(EXE)/boot \
	  $(abspath $(PROCESS_SHIM)) $(wildcard $(abspath $(SQLITE_DIR))/build/sqlite/libsqlite3.$(SHARED)) \
	  $(wildcard $(abspath $(LIBCURL_DIR))/build/curl/cmake/lib/libcurl.$(SHARED))
	$(CC) -c -I $(EXE)/boot -o $(EXE)/boot-files.o program/boot/embed.S
	$(CAP) $(CC) -O2 -I$(CHEZ_DIR) -I$(PROCESS_DIR)/src/process -std=gnu11 $(if $(DARWIN),,-rdynamic) -o build/bin/chai program/boot/main.c \
	  $(EXE)/boot-files.o $(PROCESS_SOURCES) $(EXE)/sqlite3.o $(LINK_CURL) $(foreach name,brotlidec brotlicommon zstd,$(call archive,$(name))) \
	  $(CHEZ_DIR)/libkernel.a $(CHEZ_DIR)/liblz4.a $(CHEZ_DIR)/libz.a $(OPENSSL_LIBRARIES) $(SYSTEM_LIBRARIES)

test: $(TESTS:%=run/%)

build/tests/die.so: tests/program/die.c
	@mkdir -p $(@D)
	$(CC) -O2 -shared -fPIC -o $@ $< -ldl

# The program itself, through its socket. ONLY=text runs the cases whose
# name has it.
cases: program $(if $(DARWIN),,build/tests/die.so)
	$(CAP) $(PYTHON) tests/program/cases.py $(if $(ONLY),--only $(ONLY))

# These take long, or cost money, so they are not part of the tests.
SEED ?= 1
KILLS ?= 2000
ROUNDS ?= 40
kill: program build/tests/die.so
	$(CAP) $(PYTHON) tests/program/kill.py $(SEED) $(KILLS)
disk: program
	$(CAP) $(PYTHON) tests/program/disk.py $(ROUNDS) $(SEED)
real: program
	$(CAP) $(PYTHON) tests/program/real.py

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
