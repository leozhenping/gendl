# Copyright 2026 Genworks International
#
# This file is part of the General-purpose Declarative Language
# project (Gendl), free software under the GNU Affero General Public
# License, version 3 or (at your option) any later version.
# Distributed WITHOUT ANY WARRANTY; see
# <https://www.gnu.org/licenses/agpl-3.0.html>.

# smlib64.so: the geometry kernel library Gendl's smlib system loads.
#
# The kernel is SMLib 10 from NVIDIA's open-source usd-brep (Apache
# License 2.0; see ../NOTICE).  This Makefile compiles the kernel from
# its source together with the extern-C wrappers of this directory into
# one library.  Get the source at the release named in SMLIB_ORIGIN below
# (its large test files are not needed):
#
#   GIT_LFS_SKIP_SMUDGE=1 git clone --depth 1 --branch v2.0.0 \
#       https://github.com/NVIDIA-Omniverse/usd-brep.git
#
#   make SMLIB_SRC=<usd-brep>/source/SMLib
#   make SMLIB_SRC=<usd-brep>/source/SMLib OUT=/tmp/smlib -j8
#   make SMLIB_SRC=<usd-brep>/source/SMLib check
#
# The checkout must be at the release SMLIB_ORIGIN names (below): a build
# from another is refused, unless SMLIB_ORIGIN on the command line says
# what the source is.
#
# The library is left at $(OUT)/smlib64.so; with the default OUT, Gendl's
# smlib system finds it there in a source checkout (smlib::library-path
# lists the other places it looks).
#
# The kernel is built here, rather than linked from the library usd-brep's
# own build makes, so that the result is one self-contained file: the C++
# runtime is linked in, the interface is extern "C" only, and the library
# needs nothing but libc and libm.  It is built without TBB: the kernel's
# TBB paths sit behind SM_USE_TBB and SM_USE_TBB_SCALABLE.
#
# More sources can be compiled into the same library:
#
#   EXTRA_SRCS   C++ source files, by path
#   EXTRA_FLAGS  compiler flags for them, after the kernel's own
#   EXTRA_LIBS   libraries to link

SMLIB_SRC ?= ../../../usd-brep/source/SMLib
OUT ?= out
CXX ?= g++
STRIP ?= strip
EXTRA_SRCS ?=
EXTRA_FLAGS ?=
EXTRA_LIBS ?=

ARCH := $(shell uname -m)

# The kernel's own release flags (usd-brep premake5.lua, linux release).
KERNEL_FLAGS = -std=c++17 -O2 -fPIC -DNDEBUG -DNOMINMAX -DSM_GRAPHICS_CALLBACKS=1 \
               -D_GLIBCXX_USE_CXX11_ABI=1 -I$(SMLIB_SRC)/inc -w
WRAP_FLAGS = -std=c++17 -O2 -fPIC -Wall -I. -I$(SMLIB_SRC)/inc
# As usd-brep builds on aarch64: no fused multiply-add, so results match x86-64.
ifeq ($(ARCH),aarch64)
KERNEL_FLAGS += -ffp-contract=off
WRAP_FLAGS += -ffp-contract=off
endif

LINK_FLAGS = -shared -Wl,--no-undefined -static-libstdc++ -static-libgcc

KERNEL_SRCS := $(wildcard $(SMLIB_SRC)/src/*.cpp)
KERNEL_OBJS := $(patsubst $(SMLIB_SRC)/src/%.cpp,$(OUT)/kernel/%.o,$(KERNEL_SRCS))
WRAP_OBJS := $(addprefix $(OUT)/wrap/,c++-wrappers.o tesselation.o lisp-wrappers.o nlib-compat.o usd-brep-export.o usd-brep-import.o)
EXTRA_OBJS := $(foreach s,$(EXTRA_SRCS),$(OUT)/extra/$(basename $(notdir $(s))).o)

all: $(OUT)/smlib64.so

ifeq ($(KERNEL_SRCS),)
$(OUT)/smlib64-unstripped.so:
	@echo "No kernel source at SMLIB_SRC=$(SMLIB_SRC): see the head of this Makefile." >&2
	@false
else
$(OUT)/smlib64-unstripped.so: $(KERNEL_OBJS) $(WRAP_OBJS) $(EXTRA_OBJS)
	$(CXX) $(LINK_FLAGS) -o $@ $^ $(EXTRA_LIBS)
endif

$(OUT)/kernel/%.o: $(SMLIB_SRC)/src/%.cpp
	@mkdir -p $(@D)
	$(CXX) $(KERNEL_FLAGS) -c $< -o $@

$(OUT)/wrap/lisp-wrappers.o: lisp-wrappers.cpp lisp-wrappers.h
	@mkdir -p $(@D)
	$(CXX) $(WRAP_FLAGS) -c $< -o $@

$(OUT)/wrap/%.o: %.cpp
	@mkdir -p $(@D)
	$(CXX) $(WRAP_FLAGS) -c $< -o $@

define extra_rule
$(OUT)/extra/$(basename $(notdir $(1))).o: $(1)
	@mkdir -p $$(@D)
	$$(CXX) $$(KERNEL_FLAGS) -I. $$(EXTRA_FLAGS) -c $$< -o $$@
endef
$(foreach s,$(EXTRA_SRCS),$(eval $(call extra_rule,$(s))))

$(OUT)/smlib64.so: $(OUT)/smlib64-unstripped.so
	$(STRIP) --strip-unneeded -o $@ $<

# Every foreign name the Lisp side binds must be exported by the library, or
# be listed in known-absent.txt (check-exports says more).
check: $(OUT)/smlib64.so
	@./check-upstream
	./check-exports $< ../source known-absent.txt

# Whether upstream has tagged a release newer than the one named in
# SMLIB_ORIGIN (check-upstream says more).  It reports and never fails:
# run it before a new batch of kernel tests and before reporting anything
# upstream, and test on the newest release first.
upstream:
	@./check-upstream

# nlib-compat.cpp is generated from the kernel source: the NLib routines the
# kernel keeps inside conditionals on NLIB_UNUSED, does not compile, and the
# Lisp side still calls.  Regenerate it when SMLIB_SRC moves to another
# release, naming that release in SMLIB_ORIGIN (any Common Lisp will do):
#
#   make nlib-compat SMLIB_SRC=<usd-brep>/source/SMLib SMLIB_ORIGIN="..."
LISP ?= sbcl --non-interactive
SMLIB_ORIGIN ?= NVIDIA usd-brep v2.0.0 (commit f5aa90de99424f9beaec02f78cdcabbada3d2167)

# The source at SMLIB_SRC must be the release SMLIB_ORIGIN names: nlib-compat
# stamps that name into the library and check-upstream reads it, and nothing
# else says what was built.  When the source is in a git checkout, as a
# clone of usd-brep is, its HEAD must be the commit SMLIB_ORIGIN names, or
# the build is refused; a checkout git cannot read is refused too.  A source
# with no git, such as a release archive, builds as it is.  SMLIB_ORIGIN
# given on the command line or in the environment is the caller's statement
# of what the source is, and is not checked.  The checkout's root is
# resolved, and git is told to trust that one directory for the one
# question: a clone mounted into a container belongs to another user, and
# git otherwise refuses to read it.
SMLIB_ORIGIN_COMMIT := $(shell echo '$(SMLIB_ORIGIN)' | grep -oE '[0-9a-f]{40}')
SMLIB_ROOT := $(realpath $(SMLIB_SRC)/../..)
SMLIB_HEAD := $(shell test -n "$(SMLIB_ROOT)" && test -e "$(SMLIB_ROOT)/.git" && (git -c safe.directory="$(SMLIB_ROOT)" -C "$(SMLIB_ROOT)" rev-parse HEAD 2>/dev/null || echo unreadable))
ifeq ($(origin SMLIB_ORIGIN),file)
ifneq ($(SMLIB_HEAD),)
ifneq ($(SMLIB_HEAD),$(SMLIB_ORIGIN_COMMIT))
ifneq ($(filter-out clean upstream,$(or $(MAKECMDGOALS),all)),)
ifeq ($(SMLIB_HEAD),unreadable)
$(error The source at SMLIB_SRC=$(SMLIB_SRC) is in a git checkout ($(SMLIB_ROOT)) that git could not read here: git is missing, or the checkout belongs to another user and git refuses it.  So whether it is the release SMLIB_ORIGIN names ($(SMLIB_ORIGIN)) is not known.  Install git, or give SMLIB_ORIGIN on the command line to say what this source is)
else
$(error The source at SMLIB_SRC=$(SMLIB_SRC) is at commit $(SMLIB_HEAD), not at $(SMLIB_ORIGIN_COMMIT), which SMLIB_ORIGIN names ($(SMLIB_ORIGIN)).  Check out that commit, or give SMLIB_ORIGIN on the command line to say what this source is)
endif
endif
endif
endif
endif

nlib-compat:
	$(LISP) --load tools/nlib-compat.lisp \
	  --eval '(nlib-compat:generate "$(SMLIB_SRC)/" "nlib-compat.cpp" :origin "$(SMLIB_ORIGIN)")'

clean:
	rm -rf $(OUT)

.PHONY: all check clean nlib-compat upstream
