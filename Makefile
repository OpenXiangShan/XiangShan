#***************************************************************************************
# Copyright (c) 2024 Beijing Institute of Open Source Chip (BOSC)
# Copyright (c) 2020-2024 Institute of Computing Technology, Chinese Academy of Sciences
# Copyright (c) 2020-2021 Peng Cheng Laboratory
#
# XiangShan is licensed under Mulan PSL v2.
# You can use this software according to the terms and conditions of the Mulan PSL v2.
# You may obtain a copy of Mulan PSL v2 at:
#          http://license.coscl.org.cn/MulanPSL2
#
# THIS SOFTWARE IS PROVIDED ON AN "AS IS" BASIS, WITHOUT WARRANTIES OF ANY KIND,
# EITHER EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO NON-INFRINGEMENT,
# MERCHANTABILITY OR FIT FOR A PARTICULAR PURPOSE.
#
# See the Mulan PSL v2 for more details.
#***************************************************************************************

BUILD_DIR = ./build
RTL_DIR = $(BUILD_DIR)/rtl
NOOP_HOME ?= $(CURDIR)
export NOOP_HOME

# import docker support
include scripts/Makefile.docker

# import pdb support
include scripts/Makefile.pdb

# if XSTopPrefix is specified in yaml, use it.
ifneq ($(YAML_CONFIG),)
HAS_PREFIX_FROM_YAML = $(shell grep 'XSTopPrefix *:' $(YAML_CONFIG))
ifneq ($(HAS_PREFIX_FROM_YAML),)
XSTOP_PREFIX_YAML = $(shell grep 'XSTopPrefix *:' $(YAML_CONFIG) | sed 's/XSTopPrefix *: *//' | tr -d \"\')
override XSTOP_PREFIX = $(XSTOP_PREFIX_YAML)
endif
endif

TOP = $(XSTOP_PREFIX)XSTop
SIM_TOP = SimTop

FPGATOP = top.TopMain
SIMTOP  = top.XiangShanSim

RTL_SUFFIX ?= sv
TOP_V = $(RTL_DIR)/$(TOP).$(RTL_SUFFIX)
SIM_TOP_V = $(RTL_DIR)/$(SIM_TOP).$(RTL_SUFFIX)
JAR = $(BUILD_DIR)/xsgen.jar

# Chisel Version: xiangshan (default if empty) or upstream
CHISEL_VERSION ?=

SCALA_FILE = $(shell find ./src/main/scala -name '*.scala')
TEST_FILE = $(shell find ./src/test/scala -name '*.scala')

CONFIG ?= DefaultConfig
NUM_CORES ?= 1
ISSUE ?= E.b
LLC ?= OpenLLC

SUPPORT_CHI_ISSUE = B C E.b
ifeq ($(findstring $(ISSUE), $(SUPPORT_CHI_ISSUE)),)
$(error "Unsupported CHI issue: $(ISSUE)")
endif
SUPPORT_LLC = OpenLLC ZhuJiang
ifeq ($(findstring $(LLC), $(SUPPORT_LLC)),)
$(error "Unknown LLC: $(LLC)")
endif
ifeq ($(LLC),ZhuJiang)
ifneq ($(ISSUE),E.b)
$(error "LLC=ZhuJiang only supports ISSUE=E.b or newer")
endif
endif

ifneq ($(shell echo "$(MAKECMDGOALS)" | grep ' '),)
$(error At most one target can be specified)
endif

ifeq ($(MAKECMDGOALS),)
GOALS = verilog
else
GOALS = $(MAKECMDGOALS)
endif

IOMMU_ENABLED := $(WITH_IOMMU)

# GSIM reads CHIRRTL directly, so Verilog is not needed for these goals.
# An explicit CHISEL_TARGET on the command line still takes precedence.
ifneq ($(filter sim-chirrtl gsim,$(GOALS)),)
CHISEL_TARGET ?= chirrtl
ifeq ($(WITH_IOMMU),1)
$(info WITH_IOMMU=1 is ignored for GSIM/CHIRRTL)
endif
IOMMU_ENABLED := 0
endif
CHISEL_TARGET ?= systemverilog

# The RTL emitted by the simulation top depends on the chisel target:
# CHIRRTL stops right after elaboration, the other targets run firtool and convert to SV
ifeq ($(CHISEL_TARGET),chirrtl)
SIM_TOP_OUT = $(RTL_DIR)/$(SIM_TOP).fir
else
SIM_TOP_OUT = $(SIM_TOP_V)
endif

# JVM memory configurations
# LOW_MEM=1: aggressive preset targeting hosts with <16 GiB RAM.
#            8G for elaboration, 4G for mill etc..
# LOW_MEM=2: moderate preset targeting hosts with <32 GiB RAM.
#            12G for elaboration, 6G for mill etc..
# NOTE: these options does not affect verilator/gsim compilation, it doesn't even have a noticeable effect on JVM performance.
# More memory or swap space might be still necessary.
LOW_MEM ?= 0
ifeq ($(LOW_MEM),1)
JVM_XMX ?= 8G
LOW_MEM_JAVA_OPTIONS = -Xmx4g -XX:MinHeapFreeRatio=10 -XX:MaxHeapFreeRatio=20
else ifeq ($(LOW_MEM),2)
JVM_XMX ?= 12G
LOW_MEM_JAVA_OPTIONS = -Xmx6g -XX:MinHeapFreeRatio=20 -XX:MaxHeapFreeRatio=40
else ifneq ($(strip $(filter-out 0,$(LOW_MEM))),)
$(error Unsupported LOW_MEM '$(LOW_MEM)': use 0 (default), 1 (aggressive), or 2 (moderate))
endif

ifneq ($(filter 1 2,$(LOW_MEM)),)
override JAVA_TOOL_OPTIONS := $(strip $(JAVA_TOOL_OPTIONS) $(LOW_MEM_JAVA_OPTIONS)) \
                             -XX:+UseSerialGC -XX:NewRatio=4 -XX:-ShrinkHeapInSteps
export JAVA_TOOL_OPTIONS
endif

JVM_XMX ?= 40G
JVM_XSS ?= 256m

# mill arguments for build.sc
MILL_BUILD_ARGS = -Djvm-xmx=$(JVM_XMX) -Djvm-xss=$(JVM_XSS)
JAVA_BIN := $(shell command -v java 2>/dev/null)
JAVA_HOME_VALID := $(shell if [ -n "$(JAVA_HOME)" ] && [ -x "$(JAVA_HOME)/bin/java" ]; then echo yes; fi)
ifeq ($(JAVA_HOME_VALID),yes)
RESOLVED_JAVA_HOME := $(JAVA_HOME)
else
RESOLVED_JAVA_HOME := $(shell if [ -n "$(JAVA_BIN)" ]; then dirname "$$(dirname "$$(readlink -f "$(JAVA_BIN)")")"; fi)
endif
MILL_ENV = $(if $(strip $(RESOLVED_JAVA_HOME)),JAVA_HOME=$(RESOLVED_JAVA_HOME))
MILL = $(MILL_ENV) mill

# NOTE: ccache is intentionally disabled by default, as:
#   1. it does not help XiangShan's build performance in most cases, as slight change in chisel result in significant change in cpp code
#   2. it introduces too much IO overhead
# NOTE: use `make emu OBJCACHE=ccache` to enable it
OBJCACHE ?=

# common chisel args
MFC_ARGS = --target $(CHISEL_TARGET) \
           --firtool-opt "-O=release --disable-annotation-unknown --lowering-options=explicitBitcast,disallowLocalVariables,disallowPortDeclSharing,locationInfoStyle=none"
RTL_INCLUDE ?=

ifeq ($(CHISEL_TARGET),systemverilog)
MFC_ARGS += --split-verilog --dump-fir
endif

ifneq ($(FIRTOOL),)
MFC_ARGS += --firtool-binary-path $(abspath $(FIRTOOL))
endif

# prefix of XSTop or XSNoCTop
ifneq ($(XSTOP_PREFIX),)
COMMON_EXTRA_ARGS += --xstop-prefix $(XSTOP_PREFIX)
endif

# IMSIC bus type (AXI, TL or NONE)
ifneq ($(IMSIC_BUS_TYPE),)
COMMON_EXTRA_ARGS += --imsic-bus-type $(IMSIC_BUS_TYPE)
endif

# enable or disable dfx manually
ifeq ($(DFX),1)
COMMON_EXTRA_ARGS += --dfx true
else
ifeq ($(DFX),0)
COMMON_EXTRA_ARGS += --dfx false
endif
endif

# enable or disable sram ctl manually
ifeq ($(SRAM_WITH_CTL),1)
COMMON_EXTRA_ARGS += --sram-with-ctl
endif

# enable non-secure access or not
# CHI requests are secure as default by now
ifeq ($(ENABLE_NS),1)
COMMON_EXTRA_ARGS += --enable-ns
endif

# CHI physical address width
ifneq ($(CHI_ADDR_WIDTH),)
COMMON_EXTRA_ARGS += --chi-addr-width $(CHI_ADDR_WIDTH)
endif

# LLC backend selection
COMMON_EXTRA_ARGS += --llc $(LLC)

# L2 cache size in KB
ifneq ($(L2_CACHE_SIZE),)
COMMON_EXTRA_ARGS += --l2-cache-size $(L2_CACHE_SIZE)
endif

# L3 cache size in KB
ifneq ($(L3_CACHE_SIZE),)
COMMON_EXTRA_ARGS += --l3-cache-size $(L3_CACHE_SIZE)
endif

# hart id bits
ifneq ($(HART_ID_BITS),)
COMMON_EXTRA_ARGS += --hartidbits $(HART_ID_BITS)
endif

# disable xmr
ifeq ($(DISABLE_XMR),1)
COMMON_EXTRA_ARGS += --disable-xmr
endif

ifeq ($(CACHED_PARAM_DISABLE),1)
COMMON_EXTRA_ARGS += --disable-cached-parameters
endif

# configuration from yaml file
ifneq ($(YAML_CONFIG),)
COMMON_EXTRA_ARGS += --yaml-config $(YAML_CONFIG)
endif

# public args sumup
RELEASE_ARGS += $(MFC_ARGS) $(COMMON_EXTRA_ARGS)
override DEBUG_ARGS += $(MFC_ARGS) $(COMMON_EXTRA_ARGS)

EMU_BACKEND_DEPS :=
EMU_BACKEND_ARGS :=

# External memory backends are mutually exclusive.
MEMORY_BACKEND_COUNT := $(words $(filter 1,$(WITH_DRAMSIM3) $(WITH_MCSIM) $(WITH_YUQUAN)))
ifneq ($(filter-out 0 1,$(MEMORY_BACKEND_COUNT)),)
$(error WITH_DRAMSIM3, WITH_MCSIM, and WITH_YUQUAN are mutually exclusive)
endif

# co-simulation with DRAMsim3
ifeq ($(WITH_DRAMSIM3),1)
ifndef DRAMSIM3_HOME
$(error DRAMSIM3_HOME is not set)
endif
override SIM_ARGS += --with-dramsim3
endif

# co-simulation with MCSim
ifeq ($(WITH_MCSIM),1)
ifndef MCSIM_HOME
$(error MCSIM_HOME is not set; source xs-env/env.sh or pass MCSIM_HOME=/path/to/MCSim)
endif
MCSIM_CPU_FREQ_MHZ ?= 3000
MCSIM_CXX ?= clang++
override SIM_ARGS += --with-mcsim
EMU_BACKEND_DEPS += mcsim-verilator-lib
EMU_BACKEND_ARGS += WITH_MCSIM=1 MCSIM_HOME=$(MCSIM_HOME) MCSIM_CPU_FREQ_MHZ=$(MCSIM_CPU_FREQ_MHZ)
endif

# co-simulation with YuQuan (Chisel-integrated for Verilator and GSIM)
ifeq ($(WITH_YUQUAN),1)
override SIM_ARGS += --with-yuquan
EMU_BACKEND_ARGS += WITH_EXTERNAL_MEMORY_BACKEND=1
EMU_BACKEND_ARGS += EXTERNAL_MEMORY_BACKEND_MK=$(abspath ./YuQuan/simulation/Makefile.difftest.mk)
endif

# OpenIOMMU is enabled only for the configuration that provides the BOSC
# lightweight integration. GSIM forces the effective option off above.
ifeq ($(IOMMU_ENABLED),1)
ifeq ($(CONFIG),DefaultConfig)
override SIM_ARGS += --with-iommu
else
$(error WITH_IOMMU=1 requires CONFIG=DefaultConfig)
endif
endif

# SimAXIMem size in GB (for sim-verilog only)
ifneq ($(SIM_MEM_SIZE),)
override SIM_ARGS += --sim-mem-size $(SIM_MEM_SIZE)
endif

# run emu with chisel-db
ifeq ($(WITH_CHISELDB),1)
override SIM_ARGS += --with-chiseldb
endif

# run emu with chisel-db
ifeq ($(WITH_ROLLINGDB),1)
override SIM_ARGS += --with-rollingdb
endif

# enable ResetGen
ifeq ($(WITH_RESETGEN),1)
override SIM_ARGS += --reset-gen
endif

# run with disable all perf
ifeq ($(DISABLE_PERF),1)
override SIM_ARGS += --disable-perf
endif

# run with disable all db
ifeq ($(DISABLE_ALWAYSDB),1)
override SIM_ARGS += --disable-alwaysdb
endif

# dynamic switch CONSTANTIN
ifeq ($(WITH_CONSTANTIN),1)
override SIM_ARGS += --with-constantin
endif

# run with sim frontend(ideal frontend)
ifeq ($(ENABLE_SIMFRONTEND),1)
override SIM_ARGS += --enable-simfrontend
endif

ifneq ($(filter gsim,$(GOALS))$(filter 1,$(GSIM)),)
override SIM_ARGS += --difftest-config G
endif

# emu for the release version
RELEASE_ARGS += --fpga-platform --reset-gen --firtool-opt --ignore-read-enable-mem --firtool-opt "--default-layer-specialization=disable"
ifeq ($(FPGA), 1)
override DEBUG_ARGS	+= --fpga-platform --firtool-opt "--default-layer-specialization=disable"
else
override DEBUG_ARGS	+= --enable-difftest --firtool-opt "--default-layer-specialization=enable"
endif
ifeq ($(RELEASE),1)
override SIM_ARGS += $(RELEASE_ARGS)
else
override SIM_ARGS += $(DEBUG_ARGS)
endif

# Coverage support
ifneq ($(FIRRTL_COVER),)
comma := ,
splitcomma = $(foreach w,$(subst $(comma), ,$1),$(if $(strip $w),$w))
override SIM_ARGS += $(foreach c,$(call splitcomma,$(FIRRTL_COVER)),--extract-$(c)-cover)
endif

# use RELEASE_ARGS for TopMain by default
ifeq ($(or $(PLDM),$(FPGA)), 1)
TOPMAIN_ARGS += $(DEBUG_ARGS)
else
TOPMAIN_ARGS += $(RELEASE_ARGS)
endif

ifeq ($(DUMP_CSR),1)
TOPMAIN_ARGS += --dump-csr
endif

TIMELOG = $(BUILD_DIR)/time.log
TIME_CMD = time -avp -o $(TIMELOG)

ifeq ($(PLDM),1)
SED_IFNDEF = `ifndef SYNTHESIS	// src/main/scala/device/RocketDebugWrapper.scala
SED_ENDIF  = `endif // not def SYNTHESIS
endif

.DEFAULT_GOAL = verilog

help:
	$(MILL) -i 'xiangshan[$(CHISEL_VERSION)].runMain' $(FPGATOP) --help

version:
	$(MILL) -i 'xiangshan[$(CHISEL_VERSION)].runMain' $(FPGATOP) --version

jar:
	$(MILL) -i 'xiangshan[$(CHISEL_VERSION)].assembly'

$(JAR): FORCE
	$(MILL) -i 'xiangshan[$(CHISEL_VERSION)].test.assembly'
	@mkdir -p $(@D); \
	JAR_REF=$(shell $(MILL) -i show 'xiangshan[$(CHISEL_VERSION)].test.assembly' 2> /dev/null); \
	[ ! -z $${JAR_REF} ] && echo $${JAR_REF} | sed 's/"//g' | awk -F: '{print $$4}' \
		| xargs -I{} cp {} $@
test-jar: $(call docker-deps,$(JAR))

comp:
	$(MILL) -i 'xiangshan[$(CHISEL_VERSION)].compile'
	$(MILL) -i 'xiangshan[$(CHISEL_VERSION)].test.compile'

$(TOP_V): $(SCALA_FILE)
	mkdir -p $(@D) $(dir $(TIMELOG))
	$(MILL_ENV) $(TIME_CMD) mill -i $(MILL_BUILD_ARGS) 'xiangshan[$(CHISEL_VERSION)].runMain' $(FPGATOP) \
		--target-dir $(@D) --config $(CONFIG) --issue $(ISSUE) \
		--num-cores $(NUM_CORES) $(TOPMAIN_ARGS)
ifeq ($(CHISEL_TARGET),systemverilog)
	@{ git log -n 1; git diff; } | sed 's/^/\/\/ | /' > $(dir $@).__diff__
	@cat $(dir $@).__diff__ $@ > $(dir $@).__out__ && mv $(dir $@).__out__ $@
endif

FRONTEND_BUILD_DIR = ./build-frontend
FRONTEND_RTL_DIR   = $(FRONTEND_BUILD_DIR)/rtl
FRONTEND_BUILD_LOCK = $(abspath $(FRONTEND_BUILD_DIR)/.frontend-build.lock)
FRONTEND_BUILD_MANIFEST = $(FRONTEND_BUILD_DIR)/frontend_build_manifest.$(FRONTEND_SIM).json
FRONTEND_PYLIB_ROOT = $(FRONTEND_BUILD_DIR)/pylib-$(FRONTEND_SIM)
FRONTEND_PYLIB_DIR = $(FRONTEND_PYLIB_ROOT)/Frontend
FRONTEND_PYLIB     = $(FRONTEND_PYLIB_DIR)/libUTFrontend.so
FRONTEND_SIGNAL_INVENTORY = $(FRONTEND_PYLIB_DIR)/Frontend_offset.yaml
FRONTEND_VCS_INVENTORY_EXPORTER = src/test/python/Frontend/tools/export_vcs_signal_inventory.py
FRONTEND_SIM ?= verilator
FRONTEND_WAVEFORM_FORMAT ?=
FRONTEND_WAVEFORM_FORMAT_DEFAULT := $(if $(filter vcs,$(FRONTEND_SIM)),fsdb,fst)
FRONTEND_WAVEFORM_FORMAT_FILE = $(FRONTEND_BUILD_DIR)/.waveform_format.$(FRONTEND_SIM)
FRONTEND_CONFIG_FILE = $(FRONTEND_BUILD_DIR)/.frontend_config.$(FRONTEND_SIM)
FRONTEND_FUNCOV_SV_DIR = src/test/python/Frontend/env/funcov/sv
FRONTEND_CCACHE_DIR ?= $(abspath $(FRONTEND_BUILD_DIR)/.ccache)
FRONTEND_CCACHE_TMP ?= $(abspath $(FRONTEND_BUILD_DIR)/.ccache-tmp)
FRONTEND_BUILD_JOBS ?= 32
FRONTEND_LOCAL_CONFIG ?=
FRONTEND_VCS_HOME ?= $(VCS_HOME)
FRONTEND_VERDI_HOME ?= $(VERDI_HOME)
FRONTEND_VCS_HOST ?=
FRONTEND_PICKER ?= picker
FRONTEND_TOOL_PATH ?=
FRONTEND_SWIG_LIB ?=
FRONTEND_VCS_XSPCOMM_PYTHON ?=
FRONTEND_VCS_XSPCOMM_LIB ?=
FRONTEND_VCS_PICKER_LIB ?=
ifeq ($(FRONTEND_SIM),vcs)
ifneq ($(FRONTEND_LOCAL_CONFIG),)
-include $(FRONTEND_LOCAL_CONFIG)
endif
endif
FRONTEND_SIM_ENV =

ifeq ($(FRONTEND_SIM),verilator)
FRONTEND_ACCESS_MODE ?= MEM_DIRECT
else ifeq ($(FRONTEND_SIM),vcs)
FRONTEND_ACCESS_MODE ?= dpi
FRONTEND_FUNCOV_FILELIST = $(FRONTEND_BUILD_DIR)/frontend-funcov.f
FRONTEND_CM_HIER = $(FRONTEND_BUILD_DIR)/frontend-cm-hier.cfg
FRONTEND_PICKER_SIM_ARGS = --vpi --vflag '-f $(abspath $(FRONTEND_FUNCOV_FILELIST)) -cm_hier $(abspath $(FRONTEND_CM_HIER))'
FRONTEND_SIM_ENV = VCS_HOME=$(FRONTEND_VCS_HOME) VERDI_HOME=$(FRONTEND_VERDI_HOME)
FRONTEND_FUNCOV_SV_FILES = $(shell find $(FRONTEND_FUNCOV_SV_DIR) -type f -name '*.sv' -print 2>/dev/null | sort)
else
$(error FRONTEND_SIM must be one of: verilator vcs)
endif

ifneq ($(FRONTEND_WAVEFORM_FORMAT),)
ifeq ($(filter $(FRONTEND_WAVEFORM_FORMAT),fst vcd fsdb),)
$(error FRONTEND_WAVEFORM_FORMAT must be one of: fst vcd fsdb)
endif
endif

ifeq ($(FRONTEND_SIM),vcs)
ifneq ($(FRONTEND_WAVEFORM_FORMAT),)
ifneq ($(FRONTEND_WAVEFORM_FORMAT),fsdb)
$(error FRONTEND_WAVEFORM_FORMAT must be fsdb when FRONTEND_SIM=vcs)
endif
endif
else ifeq ($(FRONTEND_SIM),verilator)
ifeq ($(FRONTEND_WAVEFORM_FORMAT),fsdb)
$(error FRONTEND_WAVEFORM_FORMAT must be fst or vcd when FRONTEND_SIM=verilator)
endif
endif

$(FRONTEND_WAVEFORM_FORMAT_FILE): FORCE
	@mkdir -p $(dir $@)
	@desired_format="$(FRONTEND_WAVEFORM_FORMAT)"; \
	if [ -z "$$desired_format" ]; then \
		if [ -f "$@" ]; then \
			desired_format="$$(cat "$@")"; \
		else \
			desired_format="$(FRONTEND_WAVEFORM_FORMAT_DEFAULT)"; \
		fi; \
	fi; \
	if [ ! -f "$@" ] || [ "$$(cat "$@")" != "$$desired_format" ]; then \
		printf '%s\n' "$$desired_format" > "$@"; \
	fi

$(FRONTEND_CONFIG_FILE): FORCE
	@mkdir -p $(dir $@)
	@desired_config="sim=$(FRONTEND_SIM) access=$(FRONTEND_ACCESS_MODE) picker=$(FRONTEND_PICKER) picker_args=$(FRONTEND_PICKER_SIM_ARGS)"; \
	if [ "$(FRONTEND_SIM)" = "vcs" ]; then \
		desired_config="$$desired_config vcs_home=$(FRONTEND_VCS_HOME) verdi_home=$(FRONTEND_VERDI_HOME) picker_lib=$(FRONTEND_VCS_PICKER_LIB) xspcomm_lib=$(FRONTEND_VCS_XSPCOMM_LIB)"; \
	fi; \
	if [ ! -f "$@" ] || [ "$$(cat "$@")" != "$$desired_config" ]; then \
		printf '%s\n' "$$desired_config" > "$@"; \
	fi

frontend:
	@mkdir -p "$(FRONTEND_BUILD_DIR)"
	@flock "$(FRONTEND_BUILD_LOCK)" "$(MAKE)" --no-print-directory frontend-locked
.PHONY: frontend

frontend-locked:
	@if [ -L "$(FRONTEND_RTL_DIR)" ]; then rm -f "$(FRONTEND_RTL_DIR)"; fi
	$(MAKE) verilog BUILD_DIR=$(FRONTEND_BUILD_DIR)
	$(MAKE) frontend-full-rtl-picker BUILD_DIR=$(FRONTEND_BUILD_DIR)
.PHONY: frontend-locked

frontend-verilator:
	$(MAKE) frontend FRONTEND_SIM=verilator
.PHONY: frontend-verilator

frontend-vcs:
	$(MAKE) frontend FRONTEND_SIM=vcs FRONTEND_WAVEFORM_FORMAT=fsdb
.PHONY: frontend-vcs

FRONTEND_FULL_RTL_PICKER_BUILD_DIR = $(FRONTEND_BUILD_DIR)
FRONTEND_FULL_RTL_PICKER_RTL_DIR = $(FRONTEND_FULL_RTL_PICKER_BUILD_DIR)/rtl
FRONTEND_FULL_RTL_PICKER_TOP_V = $(FRONTEND_FULL_RTL_PICKER_RTL_DIR)/$(TOP).$(RTL_SUFFIX)
FRONTEND_FULL_RTL_PICKER_FILELIST = $(FRONTEND_BUILD_DIR)/full-rtl-picker.f
FRONTEND_FULL_RTL_PICKER_PYLIB_ROOT = $(FRONTEND_PYLIB_ROOT)
FRONTEND_FULL_RTL_PICKER_PYLIB_DIR = $(FRONTEND_PYLIB_DIR)
FRONTEND_FULL_RTL_PICKER_PYLIB = $(FRONTEND_PYLIB)
FRONTEND_FULL_RTL_PICKER_MANIFEST = $(FRONTEND_BUILD_MANIFEST)
FRONTEND_FULL_RTL_PICKER_BUILD_TARGET = $(if $(filter vcs,$(FRONTEND_SIM)),frontend-vcs,frontend)
FRONTEND_FULL_RTL_PICKER_EXTRA_TARGETS =
FRONTEND_FULL_RTL_PICKER_CCACHE_DIR = $(FRONTEND_CCACHE_DIR)
FRONTEND_FULL_RTL_PICKER_CCACHE_TMP = $(FRONTEND_CCACHE_TMP)
FRONTEND_FULL_RTL_PICKER_TMP = $(abspath $(FRONTEND_FULL_RTL_PICKER_BUILD_DIR)/.tmp)
FRONTEND_FULL_RTL_PICKER_CACHE = $(abspath $(FRONTEND_FULL_RTL_PICKER_BUILD_DIR)/.cache)
# VCS FSDB paths are selected per testcase at runtime; -w would embed one shared startup file.
FRONTEND_FULL_RTL_PICKER_WAVEFORM_ARG = $(if $(filter vcs,$(FRONTEND_SIM)),,-w $(abspath $(FRONTEND_FULL_RTL_PICKER_BUILD_DIR))/frontend.$$frontend_waveform_format)
FRONTEND_FULL_RTL_PICKER_BUILD_ENV = CCACHE_DIR=$(FRONTEND_FULL_RTL_PICKER_CCACHE_DIR) CCACHE_TEMPDIR=$(FRONTEND_FULL_RTL_PICKER_CCACHE_TMP) TMPDIR=$(FRONTEND_FULL_RTL_PICKER_TMP) XDG_CACHE_HOME=$(FRONTEND_FULL_RTL_PICKER_CACHE) NPROC=$(FRONTEND_BUILD_JOBS) MAKEFLAGS=-e $(if $(FRONTEND_TOOL_PATH),PATH=$(FRONTEND_TOOL_PATH)$$PATH) $(if $(FRONTEND_SWIG_LIB),SWIG_LIB=$(FRONTEND_SWIG_LIB)) $(FRONTEND_SIM_ENV)

$(FRONTEND_FULL_RTL_PICKER_FILELIST): Makefile $(FRONTEND_FULL_RTL_PICKER_TOP_V) $(FRONTEND_FULL_RTL_PICKER_RTL_DIR)/Frontend.sv $(FRONTEND_FULL_RTL_PICKER_RTL_DIR)/filelist.f
	@sed 's|^|rtl/|' $(FRONTEND_FULL_RTL_PICKER_RTL_DIR)/filelist.f > $@

ifeq ($(FRONTEND_SIM),vcs)
$(FRONTEND_FUNCOV_FILELIST): FORCE $(FRONTEND_FUNCOV_SV_FILES)
	@test -n "$(strip $(FRONTEND_FUNCOV_SV_FILES))" || { echo "No Frontend funcov sources in $(FRONTEND_FUNCOV_SV_DIR)" >&2; exit 1; }
	@mkdir -p "$(dir $@)"
	@tmp="$@.tmp"; \
	printf '%s\n' $(abspath $(FRONTEND_FUNCOV_SV_FILES)) > "$$tmp"; \
	if ! cmp -s "$$tmp" "$@"; then mv "$$tmp" "$@"; else rm -f "$$tmp"; fi

# Scope exclusions to code metrics so bind modules still collect covergroups.
# The late fault checker also instantiates an RTL RvcExpander. Exclude only its checker subtree.
$(FRONTEND_CM_HIER): $(FRONTEND_FUNCOV_FILELIST) $(FRONTEND_FUNCOV_SV_FILES) Makefile
	@awk 'BEGIN { print "begin line+cond+fsm+tgl+branch" } \
		$$1 == "module" { sub(/[#(;].*/, "", $$2); print "-module", $$2; modules++ } \
		END { if (!modules) { print "No Frontend funcov modules to exclude" > "/dev/stderr"; exit 1 } \
			print "-tree Frontend_top.Frontend.u_ifu_late_cacheline_fault_funcov 0"; print "end" }' \
		$(FRONTEND_FUNCOV_SV_FILES) > "$@.tmp" && mv "$@.tmp" "$@"
endif

$(FRONTEND_FULL_RTL_PICKER_PYLIB): $(FRONTEND_FULL_RTL_PICKER_FILELIST) $(FRONTEND_WAVEFORM_FORMAT_FILE) $(FRONTEND_CONFIG_FILE) $(FRONTEND_CM_HIER)
	@if [ "$(FRONTEND_SIM)" = "vcs" ] && [ -n "$(FRONTEND_VCS_HOST)" ] && [ "$$(hostname -s)" != "$(FRONTEND_VCS_HOST)" ]; then \
		echo "frontend VCS build must run on $(FRONTEND_VCS_HOST)"; \
		echo "run this target on $(FRONTEND_VCS_HOST), or unset FRONTEND_VCS_HOST for an unrestricted build host"; \
		exit 2; \
	fi
	@if [ "$(FRONTEND_SIM)" = "vcs" ] && { [ -z "$(FRONTEND_VCS_HOME)" ] || [ -z "$(FRONTEND_VERDI_HOME)" ]; }; then \
		echo "frontend VCS build requires FRONTEND_VCS_HOME and FRONTEND_VERDI_HOME"; \
		echo "example: make frontend-vcs FRONTEND_VCS_HOME=/path/to/vcs FRONTEND_VERDI_HOME=/path/to/verdi"; \
		exit 2; \
	fi
	@if [ "$(FRONTEND_SIM)" = "vcs" ] && { [ ! -d "$(FRONTEND_VCS_HOME)" ] || [ ! -d "$(FRONTEND_VERDI_HOME)" ]; }; then \
		echo "frontend VCS build requires existing tool directories"; \
		echo "FRONTEND_VCS_HOME=$(FRONTEND_VCS_HOME)"; \
		echo "FRONTEND_VERDI_HOME=$(FRONTEND_VERDI_HOME)"; \
		exit 2; \
	fi
ifeq ($(FRONTEND_SIM),vcs)
	@vdb="$(FRONTEND_FULL_RTL_PICKER_PYLIB_DIR)/Frontend.vdb"; \
	if [ -d "$$vdb" ]; then \
		backup=$$(mktemp -d "$(FRONTEND_BUILD_DIR)/frontend-vdb-backup.XXXXXXXX") || exit 1; \
		cp -a "$$vdb" "$$backup/" || exit 1; \
		echo "Saved previous Frontend coverage in $$backup/Frontend.vdb"; \
	fi
endif
	rm -rf $(FRONTEND_FULL_RTL_PICKER_PYLIB_DIR)
	mkdir -p $(FRONTEND_FULL_RTL_PICKER_CCACHE_DIR) \
		$(FRONTEND_FULL_RTL_PICKER_CCACHE_TMP) \
		$(FRONTEND_FULL_RTL_PICKER_TMP) \
		$(FRONTEND_FULL_RTL_PICKER_CACHE)
	@frontend_waveform_format="$$(cat "$(FRONTEND_WAVEFORM_FORMAT_FILE)")"; \
	cd $(FRONTEND_FULL_RTL_PICKER_BUILD_DIR) && \
		$(FRONTEND_FULL_RTL_PICKER_BUILD_ENV) time $(FRONTEND_PICKER) export \
			$(abspath $(FRONTEND_FULL_RTL_PICKER_RTL_DIR))/Frontend.sv \
			--filelist $(abspath $(FRONTEND_FULL_RTL_PICKER_FILELIST)) \
			--sname Frontend --tname Frontend \
			--lang python --autobuild false --cp_lib true \
			--sim $(FRONTEND_SIM) --access-mode $(FRONTEND_ACCESS_MODE) \
			--tdir $(abspath $(FRONTEND_FULL_RTL_PICKER_PYLIB_DIR)) \
			$(FRONTEND_FULL_RTL_PICKER_WAVEFORM_ARG) \
			--coverage $(FRONTEND_PICKER_SIM_ARGS)
	@if [ "$(FRONTEND_SIM)" = "vcs" ]; then \
		smoke_makefile="$(FRONTEND_FULL_RTL_PICKER_PYLIB_DIR)/python/Makefile"; \
		xspcomm_python="$(FRONTEND_VCS_XSPCOMM_PYTHON)"; \
		xspcomm_lib="$(FRONTEND_VCS_XSPCOMM_LIB)"; \
		picker_lib="$(FRONTEND_VCS_PICKER_LIB)"; \
		test -f "$$xspcomm_python/xspcomm/_pyxspcomm.so" || { \
			echo "VCS build requires a compatible FRONTEND_VCS_XSPCOMM_PYTHON"; exit 2; \
		}; \
		if [ -n "$$xspcomm_lib" ] && [ -n "$$picker_lib" ]; then \
			test -f "$$xspcomm_lib/libxspcomm.so" || { \
				echo "VCS build requires a compatible FRONTEND_VCS_XSPCOMM_LIB"; exit 2; \
			}; \
			sed -i "s|$$picker_lib|$$xspcomm_lib|g" "$(FRONTEND_FULL_RTL_PICKER_PYLIB_DIR)/python/cmake/vcs.cmake"; \
		fi; \
		sed -i "/@cp -r .*\/xspcomm xspcomm/c\\\t@cp -r $$xspcomm_python/xspcomm xspcomm" "$$smoke_makefile"; \
		sed -i "/python3 example.py/s|PYTHONPATH=|LD_PRELOAD=$(abspath $(FRONTEND_FULL_RTL_PICKER_PYLIB_DIR))/UT_Frontend/libUTFrontend.so PYTHONPATH=$$xspcomm_python:|" "$$smoke_makefile"; \
	fi
	@$(FRONTEND_FULL_RTL_PICKER_BUILD_ENV) $(MAKE) -C $(FRONTEND_FULL_RTL_PICKER_PYLIB_DIR) NPROC=$(FRONTEND_BUILD_JOBS)

ifeq ($(FRONTEND_SIM),vcs)
$(FRONTEND_SIGNAL_INVENTORY): $(FRONTEND_FULL_RTL_PICKER_PYLIB) $(FRONTEND_VCS_INVENTORY_EXPORTER)
	@LD_PRELOAD="$(abspath $(FRONTEND_FULL_RTL_PICKER_PYLIB))$${LD_PRELOAD:+:$$LD_PRELOAD}" \
		$(if $(PYTHON),$(PYTHON),python3) $(FRONTEND_VCS_INVENTORY_EXPORTER) \
		--pylib $(FRONTEND_FULL_RTL_PICKER_PYLIB_ROOT) --output $@

FRONTEND_FULL_RTL_PICKER_EXTRA_TARGETS += $(FRONTEND_SIGNAL_INVENTORY)
endif

frontend-full-rtl-picker: $(FRONTEND_FULL_RTL_PICKER_PYLIB) $(FRONTEND_FULL_RTL_PICKER_FILELIST) $(FRONTEND_FULL_RTL_PICKER_EXTRA_TARGETS)
ifeq ($(FRONTEND_SIM),vcs)
	@rebuild="$(FRONTEND_FULL_RTL_PICKER_PYLIB_DIR)/libDPIFrontend.so.daidir/vcs_rebuild"; \
		grep -Fq -- '-cm_hier' "$$rebuild" && grep -Fq -- "$(abspath $(FRONTEND_CM_HIER))" "$$rebuild" || { \
			echo "VCS did not receive the Frontend funcov exclusions in $(FRONTEND_CM_HIER)" >&2; exit 1; \
		}
endif
	@frontend_waveform_format="$$(cat "$(FRONTEND_WAVEFORM_FORMAT_FILE)")"; \
	python3 src/test/python/Frontend/tools/write_frontend_build_manifest.py \
		--repo-root . \
		--build-root $(FRONTEND_FULL_RTL_PICKER_BUILD_DIR) \
		--output $(FRONTEND_FULL_RTL_PICKER_MANIFEST) \
		--sim $(FRONTEND_SIM) \
		--build-config "CONFIG=$(CONFIG);ISSUE=$(ISSUE);NUM_CORES=$(NUM_CORES);CHISEL_TARGET=$(CHISEL_TARGET);WAVEFORM=$$frontend_waveform_format;PROFILE=full-rtl-picker" \
		--build-command "make $(FRONTEND_FULL_RTL_PICKER_BUILD_TARGET) CONFIG=$(CONFIG) ISSUE=$(ISSUE) NUM_CORES=$(NUM_CORES) CHISEL_TARGET=$(CHISEL_TARGET) FRONTEND_WAVEFORM_FORMAT=$$frontend_waveform_format"
.PHONY: frontend-full-rtl-picker

verilog: $(FRONTEND_WAVEFORM_FORMAT_FILE) $(call docker-deps,$(TOP_V))

$(SIM_TOP_OUT): $(SCALA_FILE) $(TEST_FILE)
	mkdir -p $(@D)
	@echo -e "\n[mill] Generating $(CHISEL_TARGET) files..." > $(TIMELOG)
	@date -R | tee -a $(TIMELOG)
	$(MILL_ENV) $(TIME_CMD) mill -i $(MILL_BUILD_ARGS) 'xiangshan[$(CHISEL_VERSION)].test.runMain' $(SIMTOP) \
		--target-dir $(@D) --config $(CONFIG) --issue $(ISSUE) \
		--num-cores $(NUM_CORES) $(SIM_ARGS) --full-stacktrace
ifeq ($(CHISEL_TARGET),systemverilog)
	@{ git log -n 1; git diff; } | sed 's/^/\/\/ | /' > $(dir $@).__diff__
	@cat $(dir $@).__diff__ $@ > $(dir $@).__out__ && mv $(dir $@).__out__ $@
ifeq ($(PLDM),1)
	sed -i -e 's/$$fatal/$$finish/g' $(RTL_DIR)/*.$(RTL_SUFFIX)
	sed -i -e '/sed/! { \|$(SED_IFNDEF)|, \|$(SED_ENDIF)| { \|$(SED_IFNDEF)|d; \|$(SED_ENDIF)|d; } }' $(RTL_DIR)/*.$(RTL_SUFFIX)
else
ifeq ($(ENABLE_XPROP),1)
	sed -i -e "s/\$$fatal/assert(1\'b0)/g" $(RTL_DIR)/*.$(RTL_SUFFIX)
else
	sed -i -e 's/$$fatal/xs_assert_v2(`__FILE__, `__LINE__)/g' $(RTL_DIR)/*.$(RTL_SUFFIX)
endif
endif
	sed -i -e "s/\$$error(/\$$fwrite(32\'h80000002, /g" $(RTL_DIR)/*.$(RTL_SUFFIX)
endif

sim-verilog: $(call docker-deps,$(SIM_TOP_OUT))

# elaboration only, stopping at CHIRRTL without generating Verilog
sim-chirrtl: $(call docker-deps,$(SIM_TOP_OUT))

clean:
	$(MAKE) -C ./difftest clean
	rm -rf $(BUILD_DIR)

GIT_FORCE_FLAG := $(if $(GIT_FORCE_INIT),--force)

# Initialize necessary submodules
init:
	git submodule update --init $(GIT_FORCE_FLAG)
	cd rocket-chip && git submodule update --init $(GIT_FORCE_FLAG) cde hardfloat
	cd XSCache && git submodule update --init $(GIT_FORCE_FLAG) OpenNCB ZhuJiang

# Initialize necessary submodules (force)
#   This ensure that all submodules files are checked out to the correct commit. Good for CI.
init-force:
	$(MAKE) init GIT_FORCE_INIT=1

bump:
	git submodule foreach "git fetch origin&&git checkout master&&git reset --hard origin/master"

deps:
	$(MILL) -i __.prepareOffline
	$(MILL) -i 'xiangshan[$(CHISEL_VERSION)].resolveFirtoolDeps'

bsp:
	$(MILL) -i mill.bsp.BSP/install

idea:
	$(MILL) -i mill.idea.GenIdea/idea

check-format:
	$(MILL) 'xiangshan[$(CHISEL_VERSION)].checkFormat'

reformat:
	$(MILL) 'xiangshan[$(CHISEL_VERSION)].reformat'

# verilator and gsim simulation
ifeq ($(WITH_MCSIM),1)
mcsim-verilator-lib:
	$(MAKE) -C $(MCSIM_HOME) verilator-lib CXX=$(MCSIM_CXX)

.PHONY: mcsim-verilator-lib
endif

emu-mk: sim-verilog $(EMU_BACKEND_DEPS)
	$(MAKE) -C ./difftest emu-mk NUM_CORES=$(NUM_CORES) RTL_SUFFIX=$(RTL_SUFFIX) RTL_INCLUDE="$(RTL_INCLUDE)" $(EMU_BACKEND_ARGS)

emu: $(call docker-deps,emu-mk)
	$(MAKE) -C ./difftest emu NUM_CORES=$(NUM_CORES) RTL_SUFFIX=$(RTL_SUFFIX) OBJCACHE=$(OBJCACHE) $(EMU_BACKEND_ARGS)

emu-tracertl:
	@echo "emu-tracertl: warning: raw SIM_ARGS is not forwarded; pass build options as individual variables (e.g. WITH_ROLLINGDB=1 SIM_MEM_SIZE=64)" >&2
	$(MAKE) -C ./TraceRTL MODE=xiangshan emu

gsim: sim-chirrtl $(EMU_BACKEND_DEPS)
	$(MAKE) -C ./difftest emu GSIM=1 SIM_TOP=SimTop DESIGN_DIR=$(NOOP_HOME) NUM_CORES=$(NUM_CORES) RTL_SUFFIX=$(RTL_SUFFIX) $(EMU_BACKEND_ARGS)

# vcs simulation
simv: sim-verilog
	$(MAKE) -C ./difftest simv NUM_CORES=$(NUM_CORES) RTL_SUFFIX=$(RTL_SUFFIX) RTL_INCLUDE="$(RTL_INCLUDE)"

simv-run:
	$(MAKE) -C ./difftest simv-run NUM_CORES=$(NUM_CORES) RTL_SUFFIX=$(RTL_SUFFIX)

# galaxsim simulation
xsim: sim-verilog
	$(MAKE) -C ./difftest xsim NUM_CORES=$(NUM_CORES) RTL_SUFFIX=$(RTL_SUFFIX)

xsim-run:
	$(MAKE) -C ./difftest xsim-run NUM_CORES=$(NUM_CORES) RTL_SUFFIX=$(RTL_SUFFIX)

# palladium simulation
pldm-build: sim-verilog
	$(MAKE) -C ./difftest pldm-build NUM_CORES=$(NUM_CORES) RTL_SUFFIX=$(RTL_SUFFIX)

pldm-run:
	$(MAKE) -C ./difftest pldm-run NUM_CORES=$(NUM_CORES) RTL_SUFFIX=$(RTL_SUFFIX)

pldm-debug:
	$(MAKE) -C ./difftest pldm-debug NUM_CORES=$(NUM_CORES) RTL_SUFFIX=$(RTL_SUFFIX)

include Makefile.test

include src/main/scala/device/standalone/standalone_device.mk

.PHONY: FORCE verilog sim-verilog sim-chirrtl gsim emu clean help init init-force bump bsp $(REF_SO)
