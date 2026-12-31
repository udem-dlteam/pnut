# Disable built-in suffix rules.
.SUFFIXES:

.PHONY: \
	pnut-sh pnut-sh.sh pnut-sh-bootstrapped.sh \
	pnut-awk pnut-awk.awk pnut-awk-bootstrapped.awk \
	pnut-exe pnut-exe.sh pnut-exe.awk pnut-exe-bootstrapped \
	install install-pnut-awk install-pnut-exe \
	uninstall clean \
	test-sh test-awk test-i386-linux test-x86_64-linux test-x86_64-mac \
	pnut-artifact-x86 pnut-artifact-arm \
	bootstrap-pnut-sh bootstrap-pnut-exe-from-pnut-shell bootstrap-pnut-exe-from-shell \
	bootstrap-pnut-awk bootstrap-pnut-exe-from-pnut-awk bootstrap-pnut-exe-from-awk \
	bootstrap-pnut-exe bootstrap-pnut-exe-from-min bootstrap-pnut-sh-with-pnut-exe \
  bootstrap-pnut-sh-from-annotations bootstrap-pnut-exe-from-annotations \
	bootstrap-pnut-exe-from-c4 bootstrap-pnut-sh-from-c4 bootstrap-pnut-awk-from-c4

BUILD_DIR = build
export LC_ALL=C

# PNUT_BUILD_OPT can be used to pass additional compilation flags to pnut
ifeq ($(CFLAGS),)
	CFLAGS = -std=c99 -Wall
endif

# Default: use 'env time -p' to measure time
ifeq ($(TIMEC),)
	TIMEC = env time -p
endif

# Bootstrap targets with integrated options
BOOTSTRAP_SHELL ?= /bin/sh
BOOTSTRAP_AWK ?= awk

# Targets for pnut-exe: auto, Linux.i386, Linux.x86_64, Darwin.x86_64, Darwin.arm64
TARGET ?= auto

BUILD_OPT_EXE.Linux.i386 = 	 	-Dtarget_i386_linux
BUILD_OPT_EXE.Linux.x86_64 = 	-Dtarget_x86_64_linux
BUILD_OPT_EXE.Darwin.x86_64 = -Dtarget_x86_64_mac
BUILD_OPT_EXE.Darwin.arm64 = 	-Dtarget_x86_64_mac # no arm64 backend yet, x86 is emulated on ARM Macs

# Handle custom target selection
ifeq ($(TARGET),auto)
  # Detect the operating system and architecture
  UNAME_S := $(shell uname -s)
  UNAME_M := $(shell uname -m)
	TARGET := $(UNAME_S).$(UNAME_M)
endif

# Set the build options for the current operating system and architecture
BUILD_OPT_EXE = $(BUILD_OPT_EXE.$(TARGET))
# Error if unknown target
ifeq ($(BUILD_OPT_EXE),)
$(error Unknown target specified: $(TARGET). Supported targets are: Linux.i386, Linux.x86_64, Darwin.x86_64, Darwin.arm64)
endif

############################### General options ################################
# Bootstrap script options that can be passed via make variables
# Examples:
#		make pnut-sh.sh  MINIMAL=1 							 # Build minimal pnut-sh.sh
#		make pnut-sh.sh  MINIMAL=1 ANNOTATE_C_CODE=1 # Build minimal annotated pnut-sh.sh
#		make pnut-exe TARGET=Linux.x86_64 EXE_ONE_PASS=1 # Build exe for Linux x86_64 with one-pass generator

# Include only features used to bootstrap pnut
MINIMAL 				?= 0
# Better error messages and more complete command line options
NICE_UX 				?= 0
# Allow reading input from stdin when no input file is specified
STDIN_INPUT 		?= 0

############################# Development options ##############################
# Enables safe mode with additional runtime checks
SAFE 					  ?= 0
# Print memory usage statistics after execution
STATS 					?= 0

########################### pnut-sh specific options ###########################
# Generate faster shell code that's less readable
SH_FAST 			 	?= 0
# Annotate generated shell code with comments
ANNOTATE_C_CODE ?= 0
# Use compact runtime library in shell scripts
SH_COMPACT_RT  	?= 0
# Shell scripts count memory usage (for development/debugging)
SH_PROFILE_MEM 	?= 0
# Minimal printf support in pnut-sh
SH_MIN_PRINTF   ?= 0

########################## pnut-exe specific options ###########################
# Use one-pass code generator (default enabled)
EXE_ONE_PASS 		?= 1

############################## c4 specific options #############################
# c4 sources from the kit/bootstrap-C4 submodule, and the c4 interpreter built
# from them.
C4_DIR    ?= kit/bootstrap-C4/c4-pnut
C4         = $(BUILD_DIR)/c4
# Options for the cpp.c pass: c4 has no preprocessor of its own, and so the
# preprocessing must be done by a separate tool that is compatible with c4.
# Options:
# -	DPNUT_CC: define PNUT_CC to enable pnut-specific features in c4
# - NO_CONST_SUPPORT: remove const type specifier
# - PUTCHAR_WITH_PRINTF: use printf instead of putchar
# - NO_SUPPORT_TENTATIVE_DECLS: remove tentative declarations
# - DISABLE_INTEGER_OVERFLOW_CHECK: disable integer overflow checks to remove large integer literal
# - NO_COLOR: remove color, don't use isatty which c4 doesn't provide
C4_COMPAT ?= -DPNUT_CC -DNO_CONST_SUPPORT -DPUTCHAR_WITH_PRINTF \
             -DNO_SUPPORT_TENTATIVE_DECLS -DDISABLE_INTEGER_OVERFLOW_CHECK \
             -DNO_COLOR

# Bootstrap flags
BOOTSTRAP_FLAGS =
ifeq ($(MINIMAL),1)
  BOOTSTRAP_FLAGS += -DPNUT_BOOTSTRAP
else
# Default is NICE_UX enabled
	NICE_UX = 1
endif
ifeq ($(NICE_UX),1)
  BOOTSTRAP_FLAGS += -DNICE_UX
endif
ifeq ($(STDIN_INPUT),1)
	BOOTSTRAP_FLAGS += -DSUPPORT_STDIN_INPUT
endif

ifeq ($(SAFE),1)
  BOOTSTRAP_FLAGS += -DSAFE_MODE
endif
ifeq ($(STATS),1)
  BOOTSTRAP_FLAGS += -DPRINT_MEMORY_STATS
endif

ifeq ($(SH_FAST),1)
  BOOTSTRAP_FLAGS += -DSH_SAVE_VARS_WITH_SET
endif
ifeq ($(ANNOTATE_C_CODE),1)
	BOOTSTRAP_FLAGS += -DANNOTATE_WITH_C_CODE
endif
ifeq ($(SH_COMPACT_RT),1)
	BOOTSTRAP_FLAGS += -DRT_COMPACT
endif
ifeq ($(SH_PROFILE_MEM),1)
	BOOTSTRAP_FLAGS += -DSH_PROFILE_MEMORY
endif
ifeq ($(SH_MIN_PRINTF),1)
	BOOTSTRAP_FLAGS += -DSH_MINIMAL_PRINTF
endif

ifeq ($(EXE_ONE_PASS),1)
  BOOTSTRAP_FLAGS += -DONE_PASS_GENERATOR
endif

BUILD_OPT_SH = -Dtarget_sh $(PNUT_BUILD_OPT) $(BOOTSTRAP_FLAGS)
BUILD_OPT_AWK = -Dtarget_awk $(PNUT_BUILD_OPT) $(BOOTSTRAP_FLAGS)
BUILD_OPT_EXE += $(BOOTSTRAP_FLAGS)

build:
	@mkdir -p $(BUILD_DIR)

pnut-sh: build pnut.c sh.c sh-runtime.c
	$(CC) $(CFLAGS) $(BUILD_OPT_SH) pnut.c -o $(BUILD_DIR)/pnut-sh

pnut-sh.sh: pnut-sh
	./$(BUILD_DIR)/pnut-sh $(BUILD_OPT_SH) pnut.c > $(BUILD_DIR)/pnut-sh.sh
	@chmod +x $(BUILD_DIR)/pnut-sh.sh

pnut-sh-bootstrapped.sh: pnut-sh.sh
	$(BOOTSTRAP_SHELL) $(BUILD_DIR)/pnut-sh.sh $(BUILD_OPT_SH) pnut.c > $(BUILD_DIR)/pnut-sh-bootstrapped.sh
	@chmod +x $(BUILD_DIR)/pnut-sh-bootstrapped.sh
	diff $(BUILD_DIR)/pnut-sh.sh $(BUILD_DIR)/pnut-sh-bootstrapped.sh

pnut-awk: build pnut.c awk.c
	$(CC) $(CFLAGS) $(BUILD_OPT_AWK) pnut.c -o $(BUILD_DIR)/pnut-awk

pnut-awk.awk: pnut-awk
	./$(BUILD_DIR)/pnut-awk $(BUILD_OPT_AWK) pnut.c > $(BUILD_DIR)/pnut-awk.awk
	@chmod +x $(BUILD_DIR)/pnut-awk.awk

pnut-awk-bootstrapped.awk: pnut-awk.awk
	$(BOOTSTRAP_AWK) -f $(BUILD_DIR)/pnut-awk.awk -- $(BUILD_OPT_AWK) pnut.c > $(BUILD_DIR)/pnut-awk-bootstrapped.awk
	@chmod +x $(BUILD_DIR)/pnut-awk-bootstrapped.awk
	diff $(BUILD_DIR)/pnut-awk.awk $(BUILD_DIR)/pnut-awk-bootstrapped.awk

pnut-exe: build pnut.c x86.c exe.c elf.c mach-o.c
	$(CC) $(CFLAGS) $(BUILD_OPT_EXE) pnut.c -o $(BUILD_DIR)/pnut-exe

pnut-exe.sh: pnut-sh pnut.c x86.c exe.c elf.c mach-o.c
	./$(BUILD_DIR)/pnut-sh $(BUILD_OPT_EXE) pnut.c > $(BUILD_DIR)/pnut-exe.sh
	@chmod +x $(BUILD_DIR)/pnut-exe.sh

pnut-exe.awk: pnut-awk pnut.c x86.c exe.c elf.c mach-o.c
	./$(BUILD_DIR)/pnut-awk $(BUILD_OPT_EXE) pnut.c > $(BUILD_DIR)/pnut-exe.awk
	@chmod +x $(BUILD_DIR)/pnut-exe.awk

pnut-exe-bootstrapped: pnut-exe
	$(BUILD_DIR)/pnut-exe $(BUILD_OPT_EXE) pnut.c -o $(BUILD_DIR)/pnut-exe-bootstrapped
	@chmod +x $(BUILD_DIR)/pnut-exe-bootstrapped

# Generated .sh/.awk files produced by the targets above. All the other .sh/.awk
# files the makefile can create (bootstrapped/annotated variants) are diffed
# against these, so checking these is sufficient.
NO_EVAL_TARGETS = pnut-sh.sh pnut-awk.awk pnut-exe.sh pnut-exe.awk
NO_EVAL_FILES = $(addprefix $(BUILD_DIR)/,$(NO_EVAL_TARGETS))

# Fail if a generated .sh/.awk file contains the string "eval".
check-no-eval: $(NO_EVAL_TARGETS)
	@echo "Checking that generated .sh/.awk files do not contain 'eval'..."
	@if grep -n "eval" $(NO_EVAL_FILES) >/dev/null; then \
		echo "ERROR: 'eval' found in generated files:"; \
		grep -n "eval" $(NO_EVAL_FILES); \
		exit 1; \
	fi
	@echo "Success: no 'eval' in generated .sh/.awk files"

kit/bintools.c:
	./utils/process-includes.sh kit/bintools/bintools-base.c > kit/bintools.c

install: pnut-sh pnut-sh.sh
	cp $(BUILD_DIR)/pnut-sh $(DESTDIR)$(PREFIX)/bin/pnut
	cp $(BUILD_DIR)/pnut-sh.sh $(DESTDIR)$(PREFIX)/bin/pnut-sh.sh

install-pnut-awk: pnut-awk pnut-awk.awk
	cp $(BUILD_DIR)/pnut-awk $(DESTDIR)$(PREFIX)/bin/pnut-awk
	cp $(BUILD_DIR)/pnut-awk.awk $(DESTDIR)$(PREFIX)/bin/pnut-awk.awk

install-pnut-exe: pnut-exe pnut-exe.sh pnut-exe.awk
	cp $(BUILD_DIR)/pnut-exe $(DESTDIR)$(PREFIX)/bin/pnut-exe
	cp $(BUILD_DIR)/pnut-exe.sh $(DESTDIR)$(PREFIX)/bin/pnut-exe.sh
	cp $(BUILD_DIR)/pnut-exe.awk $(DESTDIR)$(PREFIX)/bin/pnut-exe.awk

uninstall:
	$(RM) $(DESTDIR)$(PREFIX)/bin/pnut
	$(RM) $(DESTDIR)$(PREFIX)/bin/pnut-sh.sh
	$(RM) $(DESTDIR)$(PREFIX)/bin/pnut-exe
	$(RM) $(DESTDIR)$(PREFIX)/bin/pnut-exe.sh
	$(RM) $(DESTDIR)$(PREFIX)/bin/pnut-exe.awk

clean:
	$(RM) -r $(BUILD_DIR)
	# Recursively remove .exe files from the tests directory
	find tests -name "*.exe" -exec $(RM) {} \;
	find tests -name "*.sh" -exec $(RM) {} \;
	find tests -name "*.err" -exec $(RM) {} \;
	find tests -name "*.output" -exec $(RM) {} \;

test-sh:
	./run-tests.sh "sh"

test-awk:
	./run-tests.sh "awk"

test-i386-linux:
	./run-tests.sh "i386_linux"

test-x86_64-linux:
	./run-tests.sh "x86_64_linux"

test-x86_64-mac:
	./run-tests.sh "x86_64_mac"

pnut-artifact-x86:
	docker build -t pnut-artifact-x86 . --build-arg PNUT_SOURCE=clone --platform linux/amd64

pnut-artifact-arm:
	docker build -t pnut-artifact-arm . --build-arg PNUT_SOURCE=clone --platform linux/arm64

define BOOTSTRAP_HELP
The following recipes perform parts of the complete pnut bootstrap process to
allow each part to be tested individually. The **bootstrap test** is used to
verify that the step output is functional enough to recompile and reproduce
itself bit-for-bit. To speed up testing, the expected output of each step is
obtained using the system C compiler (gcc/clang) rather than the output of the
previous step. Because each step compares its output to the output obtained
using the system compiler, this ensures that the output and input of consecutive
steps are equivalent, and that the bootstrap process is correct.

The shell bootstrap steps are:
1) pnut-sh.sh from pnut-sh.sh:     make bootstrap-pnut-sh
2) pnut-exe.sh from pnut-sh.sh:    make bootstrap-pnut-exe-from-pnut-shell
3) pnut-exe from pnut-exe.sh:      make bootstrap-pnut-exe-from-shell
4) pnut-exe from pnut-exe:         make bootstrap-pnut-exe

The minimal pnut-exe can also bootstrap the complete variant:
1) pnut-exe (complete) from pnut-exe (min): make bootstrap-pnut-exe-from-min

The AWK bootstrap steps are:
1) pnut-awk.awk from pnut-awk.awk: make bootstrap-pnut-awk
2) pnut-exe.awk from pnut-awk.awk: make bootstrap-pnut-exe-from-pnut-awk
3) pnut-exe from pnut-exe.awk:     make bootstrap-pnut-exe-from-awk

For completeness, pnut-sh and pnut-awk can be bootstrapped from pnut-exe:
1) pnut-sh from pnut-exe:          make bootstrap-pnut-sh-with-pnut-exe
2) pnut-awk from pnut-exe:         make bootstrap-pnut-awk-with-pnut-exe

Pnut can also be bootstrapped from an even smaller compiler: c4 and its
companion preprocessor cpp.c. All variants of pnut are supported by c4:

1) pnut-exe from c4:               make bootstrap-pnut-exe-from-c4
2) pnut-sh from c4:                make bootstrap-pnut-sh-from-c4
3) pnut-awk from c4:               make bootstrap-pnut-awk-from-c4
endef

export BOOTSTRAP_HELP
bootstrap-help:
	@echo "$$BOOTSTRAP_HELP"

# Bootstrap pnut-sh with pnut-sh.sh (obtained using $(CC)).
bootstrap-pnut-sh: pnut-sh.sh
	@echo "Bootstrapping pnut-sh.sh from pnut-sh.sh..."
	$(TIMEC) $(BOOTSTRAP_SHELL) $(BUILD_DIR)/pnut-sh.sh $(BUILD_OPT_SH) pnut.c > $(BUILD_DIR)/pnut-sh-bootstrapped.sh
	@if ! diff $(BUILD_DIR)/pnut-sh.sh $(BUILD_DIR)/pnut-sh-bootstrapped.sh >/dev/null 2>&1; then \
		echo "FAILURE: Bootstrap scripts differ"; \
		exit 1; \
	fi
	@echo "Success!"

# Bootstrap pnut-sh with pnut-sh.sh (obtained using $(CC)).
bootstrap-pnut-awk: pnut-awk.awk
	@echo "Bootstrapping pnut-awk.awk from pnut-awk.awk..."
	$(TIMEC) $(BOOTSTRAP_AWK) -f $(BUILD_DIR)/pnut-awk.awk -- $(BUILD_OPT_AWK) pnut.c > $(BUILD_DIR)/pnut-awk-bootstrapped.awk
	@if ! diff $(BUILD_DIR)/pnut-awk.awk $(BUILD_DIR)/pnut-awk-bootstrapped.awk >/dev/null 2>&1; then \
		echo "FAILURE: Bootstrap scripts differ"; \
		exit 1; \
	fi
	@echo "Success!"

# Bootstrap pnut-exe.sh with pnut-sh.sh (obtained using $(CC)).
bootstrap-pnut-exe-from-pnut-shell: pnut-sh.sh pnut-exe.sh
	@echo "Bootstrapping pnut-exe.sh from pnut-sh.sh..."
	$(TIMEC) $(BOOTSTRAP_SHELL) $(BUILD_DIR)/pnut-sh.sh $(BUILD_OPT_EXE) pnut.c > $(BUILD_DIR)/pnut-exe-bootstrapped.sh
	@if ! diff $(BUILD_DIR)/pnut-exe.sh $(BUILD_DIR)/pnut-exe-bootstrapped.sh >/dev/null 2>&1; then \
		echo "FAILURE: Bootstrap scripts differ"; \
		exit 1; \
	fi
	@echo "Success!"

# Bootstrap pnut-exe.awk with pnut-sh.awk (obtained using $(CC)).
bootstrap-pnut-exe-from-pnut-awk: pnut-awk.awk pnut-exe.awk
	@echo "Bootstrapping pnut-exe.awk from pnut-awk.awk..."
	$(TIMEC) $(BOOTSTRAP_AWK) -f $(BUILD_DIR)/pnut-awk.awk -- $(BUILD_OPT_EXE) pnut.c > $(BUILD_DIR)/pnut-exe-bootstrapped.awk
	@if ! diff $(BUILD_DIR)/pnut-exe.awk $(BUILD_DIR)/pnut-exe-bootstrapped.awk >/dev/null 2>&1; then \
		echo "FAILURE: Bootstrap scripts differ"; \
		exit 1; \
	fi
	@echo "Success!"

# Bootstrap pnut-exe from pnut-exe.sh
bootstrap-pnut-exe-from-shell: pnut-exe.sh pnut-exe-bootstrapped
	@echo "Bootstrapping pnut-exe from pnut-exe.sh..."
	$(TIMEC) $(BOOTSTRAP_SHELL) $(BUILD_DIR)/pnut-exe.sh $(BUILD_OPT_EXE) pnut.c -o $(BUILD_DIR)/pnut-exe-bootstrapped-again
	@if ! diff $(BUILD_DIR)/pnut-exe-bootstrapped $(BUILD_DIR)/pnut-exe-bootstrapped-again >/dev/null 2>&1; then \
		echo "FAILURE: Bootstrap executables differ"; \
		exit 1; \
	fi
	@echo "Success!"

# Bootstrap pnut-exe from pnut-exe.awk
bootstrap-pnut-exe-from-awk: pnut-exe.awk pnut-exe-bootstrapped
	@echo "Bootstrapping pnut-exe from pnut-exe.awk..."
	$(TIMEC) $(BOOTSTRAP_AWK) -f $(BUILD_DIR)/pnut-exe.awk -- $(BUILD_OPT_EXE) pnut.c -o $(BUILD_DIR)/pnut-exe-bootstrapped-again
	@if ! diff $(BUILD_DIR)/pnut-exe-bootstrapped $(BUILD_DIR)/pnut-exe-bootstrapped-again >/dev/null 2>&1; then \
		echo "FAILURE: Bootstrap executables differ"; \
		exit 1; \
	fi
	@echo "Success!"

# Bootstrap the complete pnut-exe from the minimal pnut-exe.
# Unlike the other bootstrap-* targets, this one is recursive. It calls both
# pnut-exe MINIMAL=1 and pnut-exe-bootstrapped MINIMAL=0 targets so that the
# variable interpolation can take effect.
bootstrap-pnut-exe-from-min:
	@if [ "$(MINIMAL)" != "0" ]; then echo "Error: This target selects MINIMAL itself. Run without MINIMAL=1."; exit 1; fi
	@echo "Bootstrapping pnut-exe (complete) from pnut-exe (min)..."
	$(MAKE) pnut-exe MINIMAL=1
	cp $(BUILD_DIR)/pnut-exe $(BUILD_DIR)/pnut-exe-min
	$(MAKE) pnut-exe-bootstrapped MINIMAL=0
	@$(RM) $(BUILD_DIR)/pnut-exe-from-min $(BUILD_DIR)/pnut-exe-from-min-again # MacOS behaves differently if the files exist
	$(TIMEC) $(BUILD_DIR)/pnut-exe-min $(BUILD_OPT_EXE) pnut.c -o $(BUILD_DIR)/pnut-exe-from-min
	$(TIMEC) $(BUILD_DIR)/pnut-exe-from-min $(BUILD_OPT_EXE) pnut.c -o $(BUILD_DIR)/pnut-exe-from-min-again
	@if ! diff $(BUILD_DIR)/pnut-exe-bootstrapped $(BUILD_DIR)/pnut-exe-from-min-again >/dev/null 2>&1; then \
		echo "FAILURE: Bootstrap executables differ"; \
		exit 1; \
	fi
	@echo "Success!"

bootstrap-pnut-exe: pnut-exe-bootstrapped
	@echo "Bootstrapping pnut-exe from pnut-exe..."
	@$(RM) $(BUILD_DIR)/pnut-exe-bootstrapped-again # MacOS behaves differently if the file exists
	$(TIMEC) $(BUILD_DIR)/pnut-exe-bootstrapped $(BUILD_OPT_EXE) pnut.c -o $(BUILD_DIR)/pnut-exe-bootstrapped-again
	@if ! diff $(BUILD_DIR)/pnut-exe-bootstrapped $(BUILD_DIR)/pnut-exe-bootstrapped-again >/dev/null 2>&1; then \
		echo "FAILURE: Bootstrap executables differ"; \
		exit 1; \
	fi
	@echo "Success!"

# Bootstrap pnut-sh from the C annotations embedded in pnut-sh.sh. This verifies
# that the embedded C annotations are correct and can reproduce pnut-sh.sh.
bootstrap-pnut-sh-from-annotations: pnut-sh.sh
	@if [ "$(ANNOTATE_C_CODE)" != "1" ]; then echo "Error: This target requires ANNOTATE_C_CODE=1. Run: make $@ ANNOTATE_C_CODE=1"; exit 1; fi
	@echo "Bootstrapping pnut-sh.sh from C annotations..."
	$(BOOTSTRAP_SHELL) $(BUILD_DIR)/pnut-sh.sh -C $(BUILD_DIR)/pnut-sh.sh > $(BUILD_DIR)/pnut-sh-extracted.c
	$(TIMEC) $(BOOTSTRAP_SHELL) $(BUILD_DIR)/pnut-sh.sh $(BUILD_DIR)/pnut-sh-extracted.c > $(BUILD_DIR)/pnut-sh-from-annotations.sh
	@if ! diff $(BUILD_DIR)/pnut-sh.sh $(BUILD_DIR)/pnut-sh-from-annotations.sh >/dev/null 2>&1; then \
		echo "FAILURE: Bootstrap scripts differ"; \
		exit 1; \
	fi
	@echo "Success!"

# Bootstrap pnut-exe from the C annotations embedded in pnut-exe.sh. This verifies
# that the embedded C annotations are correct and can be used to bootstrap
# pnut-exe.
bootstrap-pnut-exe-from-annotations: pnut-exe.sh
	@if [ "$(ANNOTATE_C_CODE)" != "1" ]; then echo "Error: This target requires ANNOTATE_C_CODE=1. Run: make $@ ANNOTATE_C_CODE=1"; exit 1; fi
	@echo "Extracting C source from annotated pnut-exe.sh..."
	$(BOOTSTRAP_SHELL) $(BUILD_DIR)/pnut-exe.sh -C $(BUILD_DIR)/pnut-exe.sh > $(BUILD_DIR)/pnut-exe-extracted.c
	@echo "Compiling extracted C to executable using pnut-exe.sh..."
	@$(RM) $(BUILD_DIR)/pnut-exe-from-annotations
	$(TIMEC) $(BOOTSTRAP_SHELL) $(BUILD_DIR)/pnut-exe.sh $(BUILD_OPT_EXE) $(BUILD_DIR)/pnut-exe-extracted.c -o $(BUILD_DIR)/pnut-exe-from-annotations
	@chmod +x $(BUILD_DIR)/pnut-exe-from-annotations
	@echo "Recompiling with itself to check fixed point..."
	@$(RM) $(BUILD_DIR)/pnut-exe-from-annotations-again
	$(TIMEC) $(BUILD_DIR)/pnut-exe-from-annotations $(BUILD_OPT_EXE) $(BUILD_DIR)/pnut-exe-extracted.c -o $(BUILD_DIR)/pnut-exe-from-annotations-again
	@if ! diff $(BUILD_DIR)/pnut-exe-from-annotations $(BUILD_DIR)/pnut-exe-from-annotations-again >/dev/null 2>&1; then \
		echo "FAILURE: Bootstrap executables differ"; \
		exit 1; \
	fi
	@echo "Success!"

# For completeness, bootstrap pnut-sh from pnut-exe, then recompile pnut-sh from
# the bootstrapped pnut-sh.
bootstrap-pnut-sh-with-pnut-exe: pnut-exe-bootstrapped pnut-sh.sh
	@echo "Bootstrapping pnut-sh from pnut-exe..."
	@$(RM) $(BUILD_DIR)/pnut-sh-from-pnut-exe # MacOS behaves differently if the file exists
	$(TIMEC) $(BUILD_DIR)/pnut-exe $(BUILD_OPT_SH) pnut.c -o $(BUILD_DIR)/pnut-sh-from-pnut-exe
	@chmod +x $(BUILD_DIR)/pnut-sh-from-pnut-exe
	$(BUILD_DIR)/pnut-sh-from-pnut-exe $(BUILD_OPT_SH) pnut.c > $(BUILD_DIR)/pnut-sh-from-pnut-exe-again.sh
	@if ! diff $(BUILD_DIR)/pnut-sh.sh $(BUILD_DIR)/pnut-sh-from-pnut-exe-again.sh >/dev/null 2>&1; then \
		echo "FAILURE: Bootstrap scripts differ"; \
		exit 1; \
	fi
	@echo "Success!"

# For completeness, bootstrap pnut-sh from pnut-exe, then recompile pnut-sh from
# the bootstrapped pnut-sh.
bootstrap-pnut-awk-with-pnut-exe: pnut-exe-bootstrapped pnut-awk.awk
	@echo "Bootstrapping pnut-awk from pnut-exe..."
	@$(RM) $(BUILD_DIR)/pnut-awk-from-pnut-exe # MacOS behaves differently if the file exists
	$(TIMEC) $(BUILD_DIR)/pnut-exe $(BUILD_OPT_AWK) pnut.c -o $(BUILD_DIR)/pnut-awk-from-pnut-exe
	@chmod +x $(BUILD_DIR)/pnut-awk-from-pnut-exe
	$(BUILD_DIR)/pnut-awk-from-pnut-exe $(BUILD_OPT_AWK) pnut.c > $(BUILD_DIR)/pnut-awk-from-pnut-exe-again.awk
	@if ! diff $(BUILD_DIR)/pnut-awk.awk $(BUILD_DIR)/pnut-awk-from-pnut-exe-again.awk >/dev/null 2>&1; then \
		echo "FAILURE: Bootstrap scripts differ"; \
		exit 1; \
	fi
	@echo "Success!"

# Bootstrap pnut-exe from c4 ("C in four functions"), a tiny C interpreter, and
# cpp.c, a preprocessor written in the same restricted C. Both come from the
# kit/bootstrap-C4 submodule.
#
#   c4 + cpp.c --> pnut-exe.c --runs on c4--> compiles pnut.c into pnut-exe
#
# https://github.com/laurenthuberdeau/bootstrap-C4

# Give a hint instead of a confusing error when the submodule is not checked out.
$(C4_DIR)/c4.c:
	@echo "Error: $(C4_DIR)/c4.c is missing. Fetch the c4 submodule with:"; \
	echo "  git submodule update --init kit/bootstrap-C4"; \
	exit 1

$(C4): $(C4_DIR)/c4.c | build
	$(CC) -w -o $(C4) $(C4_DIR)/c4.c

bootstrap-pnut-exe-from-c4: build $(C4) pnut-exe-bootstrapped
	@echo "Bootstrapping pnut-exe for $(TARGET) from c4..."
	$(TIMEC) $(C4) $(C4_DIR)/cpp.c pnut.c $(BUILD_OPT_EXE) $(C4_COMPAT) > $(BUILD_DIR)/pnut-exe.c
	@$(RM) $(BUILD_DIR)/pnut-exe-by-c4 # pnut leaves the tail of a preexisting output file
	$(TIMEC) $(C4) $(BUILD_DIR)/pnut-exe.c pnut.c $(BUILD_OPT_EXE) -o $(BUILD_DIR)/pnut-exe-by-c4
	@chmod +x $(BUILD_DIR)/pnut-exe-by-c4
	@if ! diff -q $(BUILD_DIR)/pnut-exe-by-c4 $(BUILD_DIR)/pnut-exe-bootstrapped >/dev/null 2>&1; then \
		echo "FAILURE: pnut-exe compiled by c4 differs from the bootstrapped pnut-exe"; \
		exit 1; \
	fi
	@echo "Success!"

bootstrap-pnut-sh-from-c4: build $(C4) pnut-sh.sh
	@echo "Bootstrapping pnut-sh from c4..."
	$(TIMEC) $(C4) $(C4_DIR)/cpp.c pnut.c $(BUILD_OPT_SH) $(C4_COMPAT) > $(BUILD_DIR)/pnut-sh.c
	$(TIMEC) $(C4) $(BUILD_DIR)/pnut-sh.c pnut.c $(BUILD_OPT_SH) > $(BUILD_DIR)/pnut-sh-by-c4.sh
	@chmod +x $(BUILD_DIR)/pnut-sh-by-c4.sh
	@if ! diff -q $(BUILD_DIR)/pnut-sh-by-c4.sh $(BUILD_DIR)/pnut-sh.sh >/dev/null 2>&1; then \
		echo "FAILURE: pnut-sh generated by c4 differs from pnut-sh.sh"; \
		exit 1; \
	fi
	@echo "Success!"

bootstrap-pnut-awk-from-c4: build $(C4) pnut-awk.awk
	@echo "Bootstrapping pnut-awk from c4..."
	$(TIMEC) $(C4) $(C4_DIR)/cpp.c pnut.c $(BUILD_OPT_AWK) $(C4_COMPAT) > $(BUILD_DIR)/pnut-awk.c
	$(TIMEC) $(C4) $(BUILD_DIR)/pnut-awk.c pnut.c $(BUILD_OPT_AWK) > $(BUILD_DIR)/pnut-awk-by-c4.awk
	@chmod +x $(BUILD_DIR)/pnut-awk-by-c4.awk
	@if ! diff -q $(BUILD_DIR)/pnut-awk-by-c4.awk $(BUILD_DIR)/pnut-awk.awk >/dev/null 2>&1; then \
		echo "FAILURE: pnut-awk generated by c4 differs from pnut-awk.awk"; \
		exit 1; \
	fi
	@echo "Success!"
