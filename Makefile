LGE ?= ../lisp-game-engine-v2
export LGE_FASL_DIR := $(CURDIR)/build/fasl
export ASDF_OUTPUT_TRANSLATIONS := /:$(LGE_FASL_DIR)/
LGE_LISP_CMD = $(if $(wildcard $(LGE)/lge),./lge lisp,sh native/lisp)
SBCL = CL_SOURCE_REGISTRY="$(CURDIR)/" sbcl --noinform --no-userinit --non-interactive --eval '(require :asdf)' --eval '(asdf:load-asd (truename "keyway.asd"))'
.PHONY: check ui-test test
ui-test:
	export CL_SOURCE_REGISTRY="$(CURDIR)/"; cd "$(LGE)" && $(LGE_LISP_CMD) --non-interactive --eval '(asdf:test-system "keyway-client")'
check:
	$(SBCL) --eval '(asdf:test-system "keyway")'
test: check ui-test

.PHONY: mac-source-check
mac-source-check:
	mkdir -p build
	$(SBCL) --eval '(asdf:load-system "keyway")' --eval '(assert (not (nth-value 2 (compile-file "src/focus-macos.lisp" :output-file "build/focus-mac-check.fasl"))))' --eval '(assert (not (nth-value 2 (compile-file "src/macos.lisp" :output-file "build/mac-check.fasl"))))' --eval '(assert (not (nth-value 2 (compile-file "src/hid-macos.lisp" :output-file "build/hid-check.fasl"))))'

.PHONY: guest-test
guest-test:
	python3 tests/guest.py

.PHONY: benchmark
benchmark:
	$(SBCL) --eval '(asdf:load-system "keyway")' --load tests/benchmark.lisp

DK_DIR = build/driverkit
DK_SDK = $(DK_DIR)/sdk
DK_CXX ?= clang++
DK_FLAGS = -std=c++23 -Wall -Wextra -O2 -I$(DK_SDK)/include -I$(DK_SDK)/vendor/vendor/include
.PHONY: driverkit driverkit-test driverkit-headers
driverkit-headers:
	python3 native/driverkit-headers.py
driverkit: driverkit-headers
ifeq ($(shell uname -s),Darwin)
	$(DK_CXX) $(DK_FLAGS) native/keyway-vhid.cpp -framework IOKit -framework CoreFoundation -o $(DK_DIR)/keyway-vhid
else
	$(DK_CXX) $(DK_FLAGS) -pthread native/keyway-vhid.cpp -o $(DK_DIR)/keyway-vhid-linux-link-check
endif
driverkit-test: driverkit
	$(DK_CXX) $(DK_FLAGS) -DKEYWAY_TEST_SINK native/keyway-vhid.cpp -o $(DK_DIR)/test-sink
ifeq ($(shell uname -s),Linux)
	$(DK_CXX) -std=c++23 -shared -fPIC tests/iokit-fixture.cpp -o $(DK_DIR)/iokit-fixture.so
	$(SBCL) --eval '(asdf:load-system "keyway")' --load tests/bridge.lisp --load tests/capture.lisp
else
	$(SBCL) --eval '(asdf:load-system "keyway")' --load tests/bridge.lisp
endif

.PHONY: artwork
artwork:
	rsvg-convert -w 512 assets/clef.svg -o assets/clef.png
	rsvg-convert -z 3 assets/tap-hold.svg -o assets/tap-hold.png
