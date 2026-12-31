# Makefile -- Convenience targets for POSIX systems (GNU make).
#
# Override CC, CFLAGS, LDFLAGS, or LIBS on the command line, for example:
#
#   make CC=clang
#   make CC=musl-gcc LDFLAGS=-static      # fully static Linux build (FFI=0)
#   make FFI=0                            # without libffi (fixed signature table)
#   make JIT=0                            # interpreter only, without SLJIT

CC      ?= cc
EMCC    ?= emcc
CFLAGS  ?= -O2
STRICT  := -std=c11 -Wall -Wextra -pedantic-errors -Werror
SBCL    ?= sbcl

# The version that the build gives Miser, which miser --version prints:
# MISER_VERSION, from the command line or the environment, as in
# make MISER_VERSION=0.1.0 release, or else dev, a development build. The
# commands that build the world read it from the environment, to which make
# passes it. build/vm-config records it and the choice of JIT.
ifneq ($(MISER_VERSION),)
STRICT  += -DMISER_VERSION='"$(MISER_VERSION)"'
endif

# Emscripten uses neither the native compiler's flags nor the host libffi.
WASM_FLAGS := $(STRICT) -DMISER_NO_FFI -sENVIRONMENT=node -sNODERAWFS \
              -sALLOW_MEMORY_GROWTH -sSTACK_SIZE=2MB
WORKER_FLAGS := $(STRICT) -DMISER_NO_FFI -DMISER_WORKER -Isrc/vm --no-entry \
                -sENVIRONMENT=worker,node -sMODULARIZE -sEXPORT_NAME=createMiser \
                -sFORCE_FILESYSTEM -sEXPORTED_RUNTIME_METHODS=FS,HEAPU8 \
                -sEXPORTED_FUNCTIONS=_miser_boot,_miser_call,_miser_result,_miser_result_bytes,_malloc,_free \
                -sALLOW_MEMORY_GROWTH -sINITIAL_MEMORY=4MB -sSTACK_SIZE=2MB \
                --js-library src/worker/library.js --post-js src/worker/api.js
# Threads are web workers, which start before the VM does. The warning is that
# JavaScript looks for a grown memory at each access, which little of it makes.
WORKER_THREADS_FLAGS := -pthread -Wno-pthreads-mem-growth -sPTHREAD_POOL_SIZE_STRICT=2 \
                        '-sPTHREAD_POOL_SIZE=Module["threads"]??8' --pre-js src/worker/threads.js

# GCC 14 and later put a chain of bit tests in front of the interpreter's
# dispatch switch unless told not to, which costs every instruction.
STRICT  += $(shell $(CC) -fno-bit-tests -x c -c -o /dev/null /dev/null 2>/dev/null && echo -fno-bit-tests)

UNAME_S := $(shell uname -s)
ifeq ($(UNAME_S),Linux)
LIBS    ?= -ldl -lm -lpthread
else
LIBS    ?= -lm -lpthread
endif

# The FFI links libffi by default on dynamic builds; pass FFI=0 to use the
# built-in fixed signature table without libffi. Static builds default to FFI=0.
ifeq ($(filter -static,$(LDFLAGS)),)
FFI ?= 1
else
FFI ?= 0
endif

ifeq ($(FFI),1)
ifeq ($(shell pkg-config --exists libffi 2>/dev/null && echo yes),yes)
FFI_CFLAGS ?= $(shell pkg-config --cflags libffi)
FFI_LIBS   ?= $(shell pkg-config --libs libffi)
else ifeq ($(UNAME_S),Darwin)
FFI_CFLAGS ?= -isystem $(shell xcrun --show-sdk-path)/usr/include/ffi
FFI_LIBS   ?= -lffi
else
FFI_CFLAGS ?=
FFI_LIBS   ?= -lffi
endif
STRICT  += $(FFI_CFLAGS)
LIBS    += $(FFI_LIBS)
else
STRICT  += -DMISER_NO_FFI
endif

VM_SRC   := $(wildcard src/vm/*.c)
VM_HDR   := $(wildcard src/vm/*.h)
LIB_SRC  := $(filter-out src/vm/main.c,$(VM_SRC))
TEST_SRC := $(wildcard tests/vm/*.c)
TEST_HDR := $(wildcard tests/vm/*.h) tests/vm/tests.def

.PHONY: all wasm wasm-worker wasm-worker-threads worker-worlds test-wasm-worker test-wasm-worker-threads test bench headers check-headers rss-baseline clean

# The bare VM, build/miser-vm, which runs the world that its command line
# names. The miser executable, build/miser, is the bare VM with the release
# world in it (make release).
all: build/miser-vm

build:
	mkdir -p build

# On macOS the VM is linked with a segment __MISER before __LINKEDIT, which
# holds only a placeholder; an executable's world replaces it.
ifeq ($(UNAME_S),Darwin)
PLACEHOLDER := build/miser-placeholder
VM_LDFLAGS  := -Wl,-sectcreate,__MISER,__miser,$(PLACEHOLDER)
endif

build/miser-placeholder: | build
	printf 'No world is here.' > $@

# Probe the compiler target, not the build machine (in particular, -m32).
JIT_ARCH := $(shell $(CC) $(CFLAGS) -dM -E -x c /dev/null | \
	awk '$$2 == "__SIZEOF_POINTER__" { bytes = $$3 } \
	     $$2 == "__x86_64__" { arch = "x64" } \
	     $$2 == "__aarch64__" { arch = "arm64" } \
	     END { if (bytes == 8) print arch }')
JIT ?= $(if $(JIT_ARCH),1,0)
ifeq ($(JIT),1)
ifeq ($(JIT_ARCH),)
$(error JIT=1 requires a 64-bit x86-64 or ARM64 target)
endif
include tools/sljit.mk
SLJIT_DIR ?= build/sljit-$(SLJIT_REV)
# On Apple silicon use SLJIT's MAP_JIT allocator and per-thread write protection.
ifneq ($(UNAME_S)-$(JIT_ARCH),Darwin-arm64)
SLJIT_FLAGS += -DSLJIT_WX_EXECUTABLE_ALLOCATOR=1
endif
JIT_FLAGS := -DMISER_JIT -isystem $(SLJIT_DIR)/sljit_src $(SLJIT_FLAGS)
JIT_OBJ := build/sljit.o

build/sljit-$(SLJIT_REV)/sljit_src/sljitLir.c: | build
	curl -fsSL --retry 3 -o build/sljit.tar.gz https://codeload.github.com/zherczeg/sljit/tar.gz/$(SLJIT_REV)
	@printf '%s  %s\n' '$(SLJIT_SHA256)' build/sljit.tar.gz | \
	    if command -v sha256sum >/dev/null; then sha256sum -c -; else shasum -a 256 -c -; fi
	tar -xzf build/sljit.tar.gz -C build sljit-$(SLJIT_REV)/sljit_src sljit-$(SLJIT_REV)/LICENSE

build/sljit.o: $(SLJIT_DIR)/sljit_src/sljitLir.c Makefile tools/sljit.mk build/vm-config | build
	$(CC) $(CFLAGS) $(SLJIT_FLAGS) -c $< -o $@
else ifneq ($(JIT),0)
$(error JIT must be 0 or 1)
endif

.PHONY: FORCE
build/vm-config: FORCE | build
	@printf '%s\n' '$(MISER_VERSION)' '$(JIT_ARCH) $(JIT_FLAGS)' > $@.tmp
	@cmp -s $@.tmp $@ || cp $@.tmp $@
	@rm -f $@.tmp

build/miser-vm: $(VM_SRC) $(VM_HDR) $(PLACEHOLDER) build/vm-config $(JIT_OBJ) | build
	$(CC) $(STRICT) $(CFLAGS) $(JIT_FLAGS) -o $@ $(VM_SRC) $(JIT_OBJ) $(LDFLAGS) $(VM_LDFLAGS) $(LIBS)

# The bare VM for Node.js. Use LDFLAGS=-sMEMORY64=1 for wasm64.
wasm: | build
	$(EMCC) $(WASM_FLAGS) $(CFLAGS) $(VM_SRC) $(LDFLAGS) -o build/miser.js

# The VM for a web worker (wasm32), a module that keeps a world loaded and
# calls its functions: build/miser-worker.js and .wasm. src/worker/api.js
# describes its interface. Files are Emscripten's, in memory.
wasm-worker: | build
	$(EMCC) $(WORKER_FLAGS) $(CFLAGS) $(LIB_SRC) src/worker/worker.c $(LDFLAGS) \
	    -o build/miser-worker.js

# The same with threads, build/miser-worker-threads.js and .wasm, for a page
# that is cross-origin isolated.
wasm-worker-threads: | build
	$(EMCC) $(WORKER_FLAGS) $(WORKER_THREADS_FLAGS) $(CFLAGS) $(LIB_SRC) src/worker/worker.c \
	    $(LDFLAGS) -o build/miser-worker-threads.js

# Run the worker VMs under Node.js, on worlds that the native VM saves. The
# quotes have make leave finding node to the shell, since the directory of
# Emscripten's SDK, which is on PATH, has a subdirectory of that name.
NODE ?= node
WORKER_WORLDS := build/worker-0.mir build/worker-3.mir
worker-worlds: build/miser-vm
	./build/miser-vm build/miser.mir tests/worker/save.lisp build/worker-0.mir 0
	./build/miser-vm build/miser.mir tests/worker/save.lisp build/worker-3.mir 3

test-wasm-worker: wasm-worker worker-worlds
	"$(NODE)" tests/worker/run.js build/miser-worker.js $(WORKER_WORLDS)

test-wasm-worker-threads: wasm-worker-threads worker-worlds
	"$(NODE)" tests/worker/run.js --threads build/miser-worker-threads.js $(WORKER_WORLDS)

# The profiling VMs deliberately interpret every instruction.
build/miser-profile-vm: $(VM_SRC) $(VM_HDR) $(PLACEHOLDER) build/vm-config | build
	$(CC) $(STRICT) $(CFLAGS) -DMISER_PROFILE_IMAGE -o $@ $(VM_SRC) $(LDFLAGS) $(VM_LDFLAGS) $(LIBS)

# Count dispatches separately from timings. After make release:
#   make build/miser-dispatch-vm
#   build/miser-dispatch-vm build/miser.mir tools/benchmark-allocation.lisp expand 2>dispatch.csv
# Each dispatch,older,previous,current,count row counts three consecutive
# visits to the interpreter switch on the main thread, including startup.
# START fills missing history. Direct branches bypass the switch and do
# not count as dispatches. Use the ordinary VM for timings.
build/miser-dispatch-vm: $(VM_SRC) $(VM_HDR) $(PLACEHOLDER) build/vm-config | build
	$(CC) $(STRICT) $(CFLAGS) -DMISER_PROFILE_DISPATCH -o $@ $(VM_SRC) $(LDFLAGS) $(VM_LDFLAGS) $(LIBS)

build/miser-test: $(LIB_SRC) $(VM_HDR) $(TEST_SRC) $(TEST_HDR) build/vm-config $(JIT_OBJ) | build
	$(CC) $(STRICT) $(CFLAGS) $(JIT_FLAGS) -o $@ $(LIB_SRC) $(TEST_SRC) $(JIT_OBJ) $(LDFLAGS) $(LIBS)

test: build/miser-vm build/miser-test
	./build/miser-vm --version
	./build/miser-test

# Time a fixnum loop and recursive fib. Set MISER_JIT=0 to time the interpreter.
bench: build/miser-test
	./build/miser-test bench

# Regenerate src/vm/layout.h and src/vm/opcodes.h from src/layout.lisp, and
# src/vm/abi.h, their fingerprint.
headers:
	$(SBCL) --non-interactive --no-userinit --load src/layout.lisp --load tools/gen-headers.lisp

# Fail if the committed headers differ from what src/layout.lisp gives.
check-headers: headers
	git diff --exit-code -- src/vm/layout.h src/vm/opcodes.h src/vm/abi.h

.PHONY: world subset release-world release bench-lisp test-xc test-lisp test-examples test-stripping test-subsets test-libraries test-host test-loop test-format test-pprint ansi-test self-host

# Build the cold world, build/cold.mir, with the cross-compiler.
# The cross-compiled tapes go to build/xc/.
world:
	$(SBCL) --script tools/build-world.lisp

SUBSET ?= microcl
ifeq ($(UNAME_S),Linux)
subset: build/miser-profile-vm
SUBSET_LAYOUT := --relayout
endif
subset: build/miser-vm
	$(SBCL) --script tools/build-world.lisp --implementation-subset "$(SUBSET)" $(SUBSET_FLAGS) $(SUBSET_LAYOUT)

LISP_SRC := $(wildcard src/*.lisp src/*/*.lisp)

# Run cold initialization once and save the initialized REPL, build/miser.mir,
# again only if the VM or the Lisp sources changed. Then, on Linux, record
# which of its objects the REPL uses in the session that measures its memory,
# with tools/warm-repl.lisp in a pseudo-terminal, and lay those out first, so
# that an idle REPL has few pages of the world resident.
release-world: build/miser.mir

build/miser.mir: build/miser-vm build/miser-profile-vm $(LISP_SRC) tools/build-world.lisp tools/warm-repl.lisp tools/measure-rss.sh tools/relayout.sh
	$(SBCL) --script tools/build-world.lisp --release
	./build/miser-vm build/cold.mir
ifeq ($(UNAME_S),Linux)
	sh tools/relayout.sh build/miser.mir
endif

# The miser executable: the bare VM with the release world in it, as its
# default world, written as SAVE-EXECUTABLE writes an executable, plus the
# on-demand modules in build/modules/.
SOCKET_SRC      := src/ext/miser-socket.lisp src/sockets/conditions.lisp src/sockets/addresses.lisp src/sockets/sockets.lisp
TERM_SRC        := src/ext/miser-term.lisp src/term/term.lisp
CONCURRENCY_SRC := src/ext/miser-concurrency.lisp src/concurrency/mailbox.lisp
MODULES := build/modules/miser-gray.tape build/modules/miser-thread.tape \
           build/modules/miser-fiber.tape build/modules/miser-concurrency.tape \
           build/modules/miser-ffi.tape build/modules/miser-socket.tape \
           build/modules/miser-term.tape build/modules/miser-prof.tape \
           build/modules/miser-deflate.tape

release: build/miser $(MODULES) $(MODULES:.tape=.asd)

build/miser: build/miser-vm build/miser.mir tools/build-executable.lisp
	./build/miser-vm build/miser.mir tools/build-executable.lisp build/miser build/miser.mir build/miser-vm

build/modules/%.asd: modules/%.asd
	mkdir -p $(@D)
	cp $< $@

build/modules/miser-gray.tape: build/miser-vm build/miser.mir src/ext/miser-gray.lisp src/gray/streams.lisp tools/build-module.lisp
	./build/miser-vm build/miser.mir tools/build-module.lisp $@ src/ext/miser-gray.lisp src/gray/streams.lisp

build/modules/miser-thread.tape: build/miser-vm build/miser.mir src/ext/miser-thread.lisp src/threads/threads.lisp tools/build-module.lisp
	./build/miser-vm build/miser.mir tools/build-module.lisp $@ src/ext/miser-thread.lisp src/threads/threads.lisp

build/modules/miser-fiber.tape: build/miser-vm build/miser.mir build/modules/miser-thread.tape src/ext/miser-fiber.lisp src/threads/fibers.lisp tools/build-module.lisp
	./build/miser-vm build/miser.mir tools/build-module.lisp $@ src/ext/miser-fiber.lisp src/threads/fibers.lisp

build/modules/miser-concurrency.tape: build/miser-vm build/miser.mir build/modules/miser-thread.tape $(CONCURRENCY_SRC) tools/build-module.lisp
	./build/miser-vm build/miser.mir tools/build-module.lisp $@ $(CONCURRENCY_SRC)

build/modules/miser-ffi.tape: build/miser-vm build/miser.mir src/ext/miser-ffi.lisp src/ext/ffi.lisp tools/build-module.lisp
	./build/miser-vm build/miser.mir tools/build-module.lisp $@ src/ext/miser-ffi.lisp src/ext/ffi.lisp

build/modules/miser-socket.tape: build/miser-vm build/miser.mir $(SOCKET_SRC) tools/build-module.lisp
	./build/miser-vm build/miser.mir tools/build-module.lisp $@ $(SOCKET_SRC)

build/modules/miser-term.tape: build/miser-vm build/miser.mir $(TERM_SRC) tools/build-module.lisp
	./build/miser-vm build/miser.mir tools/build-module.lisp $@ $(TERM_SRC)

build/modules/miser-prof.tape: build/miser-vm build/miser.mir build/modules/miser-thread.tape modules/miser-prof.lisp tools/build-module.lisp
	./build/miser-vm build/miser.mir tools/build-module.lisp $@ modules/miser-prof.lisp

build/modules/miser-deflate.tape: build/miser-vm build/miser.mir modules/miser-deflate.lisp tools/build-module.lisp
	./build/miser-vm build/miser.mir tools/build-module.lisp $@ modules/miser-deflate.lisp

# The same original Lisp workloads, with reading and compilation untimed.
bench-lisp: release
	./build/miser tools/benchmark.lisp
	$(SBCL) --script tools/benchmark.lisp

# Test the reader, the cross-compiler, tapes, and genesis.
test-xc:
	$(SBCL) --script tests/xc/run.lisp

# Host checks of LOOP expansion, decimal formatting, and pretty-print layout.
test-loop:
	$(SBCL) --dynamic-space-size 256 --script tests/loop.lisp

test-format:
	$(SBCL) --dynamic-space-size 256 --script tests/format.lisp

test-pprint:
	$(SBCL) --dynamic-space-size 256 --script tests/pprint.lisp

# Build build/test.mir, the cold world with the tests of tests/lisp/, and run
# it on the VM, with a 16 MB stack so that the test of stack exhaustion stays
# small.
test-lisp: build/miser-vm
	$(SBCL) --script tests/lisp/build.lisp
	./build/miser-vm --control-stack-size 16 build/test.mir

# Smoke-check every example script with the release executable and modules.
test-examples: release
	@set -e; \
	for f in examples/*.lisp; do \
		[ -f "$$f" ] || { echo "No examples found." >&2; exit 1; }; \
		printf 'example %s\n' "$$f"; \
		./build/miser "$$f"; \
	done

# Save a program stripped at levels 1 and 2 as worlds, and at level 3 as an
# executable, and run what was saved.
test-stripping: build/miser-vm build/miser
	./build/miser tests/stripping.lisp 1 build/stripped-1.mir
	./build/miser-vm build/stripped-1.mir x --y
	./build/miser tests/stripping.lisp 2 build/stripped-2.mir
	./build/miser-vm build/stripped-2.mir x --y
	./build/miser tests/stripping.lisp 3 build/stripped-3 executable
	./build/stripped-3 x --y

test-subsets: build/miser-vm
	$(SBCL) --script tests/subsets/run.lisp

# The cross-compiler builds stage 1, which builds stage 2, which builds
# stage 3. All three worlds must be identical. Each stage's tapes go to
# a directory named after it.
self-host: build/miser-vm
	$(SBCL) --script tools/self-host.lisp build/stage1.mir
	./build/miser-vm build/stage1.mir tools/self-host.lisp build/stage2.mir
	./build/miser-vm build/stage2.mir tools/self-host.lisp build/stage3.mir
	cmp build/stage1.mir build/stage2.mir
	cmp build/stage2.mir build/stage3.mir

# Fetch pinned versions of de facto standard libraries, and of what Coalton
# needs, into build/libraries/, and load them on the VM through ASDF; select
# systems with SYSTEMS="alexandria cl-ppcre". Then check UIOP's interface
# to the system.
test-libraries: release
	$(SBCL) --script tools/libraries.lisp
	./build/miser tools/libraries.lisp $(SYSTEMS)
	./build/miser tools/uiop-check.lisp

# Run the pinned upstream suite; optionally select files with ANSI_FILES=numbers/.
ansi-test: build/miser-vm
	$(SBCL) --script tools/ansi-test.lisp $(ANSI_FILES)

# Test the array and sequence functions in the host against its own.
test-host:
	$(SBCL) --script tests/host/run.lisp

build/rss-probe: tools/rss-probe.c | build
	$(CC) $(STRICT) $(CFLAGS) -o $@ tools/rss-probe.c $(LDFLAGS) $(LIBS)

# Resident memory of a trivial C program linked like the VM: the C
# runtime's share of the REPL's memory.
rss-baseline: build/rss-probe
	sh tools/measure-rss.sh build/rss-probe

clean:
	rm -rf build
