SCHEME ?= scheme
CAP ?=
JOBS ?= 4
CACHE_HOME ?= $(or $(XDG_CACHE_HOME),$(HOME)/.cache)
FUTO_SWIPE_MODELS ?= $(CACHE_HOME)/chez-futo-swipe/models
OBJ := build/obj
GEN := build/gen
LIBDIRS := src::$(OBJ)/src:$(GEN)::$(OBJ)/$(GEN):tests/lib::$(OBJ)/tests/lib
RUN := $(SCHEME) --libdirs $(LIBDIRS) --script tests/run.ss
BUILD_TIMEOUT ?= 3600
TEST_TIMEOUT ?= 900
TESTS := $(sort $(wildcard tests/*-test.sps))

SOURCE := build/source
VENV := build/venv
EXECUTORCH := $(SOURCE)/third_party/executorch/cmake-out-host
LIBSWIPE := $(SOURCE)/build/libswipe_decoder.a
LIB := build/lib
SHIM := $(LIB)/libchez-futo-swipe.so

# The libraries swipe-library's own cmake/executorch.cmake links, in its
# order; the first three register operators and the XNNPACK backend from
# static constructors, which only a whole archive keeps.
EXECUTORCH_WHOLE := $(EXECUTORCH)/libexecutorch.a $(EXECUTORCH)/libexecutorch_selected_kernels.a \
  $(EXECUTORCH)/backends/xnnpack/libxnnpack_backend.a
EXECUTORCH_REST := $(addprefix $(EXECUTORCH)/, \
  extension/module/libextension_module_static.a extension/tensor/libextension_tensor.a \
  extension/data_loader/libextension_data_loader.a extension/flat_tensor/libextension_flat_tensor.a \
  extension/named_data_map/libextension_named_data_map.a extension/threadpool/libextension_threadpool.a \
  libexecutorch_core.a kernels/portable/libportable_kernels.a \
  backends/xnnpack/third-party/XNNPACK/libXNNPACK.a \
  backends/xnnpack/third-party/XNNPACK/libxnnpack-microkernels-prod.a \
  backends/xnnpack/third-party/pthreadpool/libpthreadpool.a \
  backends/xnnpack/third-party/cpuinfo/libcpuinfo.a) \
  $(wildcard $(EXECUTORCH)/third-party/flatcc_ep/lib/libflatccrt.a $(EXECUTORCH)/kleidiai/libkleidiai.a)

export FUTO_SWIPE_MODELS

.PHONY: build native models check-models test test-asan bench clean $(TESTS:%=run/%) run/consumer

# Phony so that Chez, which tracks what each object was built against,
# decides what is stale.
build: native
	$(CAP) timeout $(BUILD_TIMEOUT) $(SCHEME) -q --script build.ss

# swipe-library's own make decides what is stale in it and in ExecuTorch.
# Its make would otherwise join this make's job server and warn. The venv
# comes first on PATH so that the pinned cmake builds swipe-library too,
# where upstream takes whichever cmake is installed.
native:
	@mkdir -p build $(LIB) $(GEN)/futo-swipe
	@$(CAP) timeout $(BUILD_TIMEOUT) scripts/export-source vendor/swipe-library $(SOURCE)
	@$(CAP) timeout $(BUILD_TIMEOUT) scripts/make-venv $(VENV)
	@env -u MAKEFLAGS -u MAKELEVEL -u MFLAGS PATH="$(abspath $(VENV))/bin:$$PATH" \
	  $(CAP) timeout $(BUILD_TIMEOUT) \
	  $(MAKE) -C $(SOURCE) host JOBS=$(JOBS) VENV=$(abspath $(VENV)) > build/native.log 2>&1 || \
	  { tail -50 build/native.log; exit 1; }
	@$(MAKE) -s --no-print-directory $(SHIM) $(GEN)/futo-swipe/shim.sls build/tests/reference

# The static libraries' symbols stay inside the shim, so a library loaded
# beside it that bundles its own XNNPACK or cpuinfo keeps its own copy.
$(SHIM): src/futo-swipe/shim.cpp $(LIBSWIPE)
	c++ -std=c++17 -O2 -Wall -Wextra -Werror -fno-rtti -shared -fPIC \
	  -I$(SOURCE)/include -o $@ $< $(LIBSWIPE) \
	  -Wl,--whole-archive $(EXECUTORCH_WHOLE) -Wl,--no-whole-archive $(EXECUTORCH_REST) \
	  -Wl,--exclude-libs,ALL -Wl,--no-undefined -lpthread -ldl

build/tests/reference: tests/reference.cpp $(LIBSWIPE)
	@mkdir -p build/tests
	c++ -std=c++17 -O2 -Wall -Wextra -Werror -fno-rtti -I$(SOURCE)/include -o $@ $< $(LIBSWIPE) \
	  -Wl,--whole-archive $(EXECUTORCH_WHOLE) -Wl,--no-whole-archive $(EXECUTORCH_REST) -lpthread -ldl

$(GEN)/futo-swipe/shim.sls: $(SHIM)
	printf '(library (futo-swipe shim)\n  (export shim-path)\n  (import (chezscheme))\n  (define shim-path "%s"))\n' \
	  '$(abspath $(SHIM))' > $@

models:
	scripts/fetch-models $(FUTO_SWIPE_MODELS)

check-models:
	@scripts/fetch-models $(FUTO_SWIPE_MODELS) --check

# One process per test file, so a crash or leaked global state stays inside
# its file.
test: $(TESTS:%=run/%) run/consumer

$(TESTS:%=run/%): run/%: build check-models
	@$(CAP) timeout $(TEST_TIMEOUT) $(RUN) ./$(OBJ)/$(*:.sps=.so)

# Run from / with only library directories, as a program using the library
# would be, so that nothing resolves against the checkout.
run/consumer: build
	@cd / && $(CAP) timeout $(TEST_TIMEOUT) $(SCHEME) \
	  --libdirs $(abspath src)::$(abspath $(OBJ)/src):$(abspath $(GEN))::$(abspath $(OBJ)/$(GEN)) \
	  --program $(abspath $(OBJ)/tests/consumer.so)

# The tests again with AddressSanitizer's allocator, so a free of the wrong
# pointer or a double free stops the run. libstdc++ is preloaded with it, as
# the sanitizer needs it to catch C++ exceptions in a program that is not C++.
ASAN_PRELOAD = $(shell cc -print-file-name=libasan.so) $(shell c++ -print-file-name=libstdc++.so.6)

test-asan: build check-models
	@for test in $(TESTS:.sps=.so); do \
	  LD_PRELOAD="$(ASAN_PRELOAD)" ASAN_OPTIONS=detect_leaks=0:halt_on_error=1 \
	    $(CAP) timeout $(TEST_TIMEOUT) $(RUN) ./$(OBJ)/$$test || exit 1; \
	done

bench: build check-models
	@$(CAP) timeout $(TEST_TIMEOUT) $(RUN) ./$(OBJ)/bench/bench.so 2> /dev/null

clean:
	rm -rf build
