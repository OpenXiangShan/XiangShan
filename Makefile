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
include scripts/rlp/defaults.mk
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
	mill -i 'xiangshan[$(CHISEL_VERSION)].runMain' $(FPGATOP) --help

version:
	mill -i 'xiangshan[$(CHISEL_VERSION)].runMain' $(FPGATOP) --version

jar:
	mill -i 'xiangshan[$(CHISEL_VERSION)].assembly'

$(JAR): FORCE
	mill -i 'xiangshan[$(CHISEL_VERSION)].test.assembly'
	@mkdir -p $(@D); \
	JAR_REF=$(shell mill -i show 'xiangshan[$(CHISEL_VERSION)].test.assembly' 2> /dev/null); \
	[ ! -z $${JAR_REF} ] && echo $${JAR_REF} | sed 's/"//g' | awk -F: '{print $$4}' \
		| xargs -I{} cp {} $@
test-jar: $(call docker-deps,$(JAR))

comp:
	mill -i 'xiangshan[$(CHISEL_VERSION)].compile'
	mill -i 'xiangshan[$(CHISEL_VERSION)].test.compile'

# QoS is an elaboration-time parameter. Rebuild when switching modes.
XS_RLP_QOS ?= 0
export XS_RLP_QOS
ifeq ($(filter 0 tag 1,$(XS_RLP_QOS)),)
$(error XS_RLP_QOS must be 0, tag or 1)
endif
ifeq ($(XS_RLP_QOS),1)
ifeq ($(WITH_MCSIM),1)
$(error RLP-QoS requires WITH_DRAMSIM3=1 or WITH_YUQUAN=1, not MCSim)
endif
ifeq ($(WITH_DRAMSIM3),1)
ifeq ($(shell grep -l 'define XS_COSIM_RLP ' $(DRAMSIM3_HOME)/src/cosimulation.h 2>/dev/null),)
$(error XS_RLP_QOS=1 needs the RLP-enabled DRAMsim3 worktree)
endif
endif
endif
RLP_BACKEND := $(if $(filter 1,$(WITH_DRAMSIM3)),dram,$(if $(filter 1,$(WITH_YUQUAN)),yuquan,$(if $(filter 1,$(WITH_MCSIM)),mcsim,static)))
ifneq ($(strip $(XS_RLP_EXPECT)),)
ifneq ($(CONFIG):$(LLC):$(RLP_BACKEND):$(XS_RLP_QOS),DefaultConfig:ZhuJiang:yuquan:$(XS_RLP_EXPECT))
$(error RLP experiment requires DefaultConfig, ZhuJiang, YuQuan and XS_RLP_QOS=$(XS_RLP_EXPECT))
endif
export XS_RLP_EXPECT
endif
ifeq ($(CONFIG):$(LLC):$(RLP_BACKEND),DefaultConfig:ZhuJiang:yuquan)
ifneq ($(filter 0 1,$(XS_RLP_QOS)),)
EMU_BACKEND_ARGS += XS_RLP_EXPECT=$(XS_RLP_QOS)
endif
endif
RLP_STAMP := $(RTL_DIR)/.rlp-qos-$(CONFIG)-$(XS_RLP_QOS)-$(LLC)-$(RLP_BACKEND)-$(XS_RLP_EXPECT)
$(RLP_STAMP):
	@mkdir -p $(@D)
	@rm -f $(@D)/.rlp-qos-*
	@touch $@

RLP_SOURCES := XSCache/src/test/scala/ZhuJiangBridge.scala $(shell find XSCache/src/main/scala YuQuan/src/main/scala XSCache/ZhuJiang/src/main/scala XSCache/ZhuJiang/xs-utils/src/main/scala -name '*.scala' 2>/dev/null)
$(TOP_V): $(SCALA_FILE) $(RLP_STAMP) $(RLP_SOURCES)
	mkdir -p $(@D)
	$(TIME_CMD) mill -i $(MILL_BUILD_ARGS) 'xiangshan[$(CHISEL_VERSION)].runMain' $(FPGATOP) \
		--target-dir $(@D) --config $(CONFIG) --issue $(ISSUE) \
		--num-cores $(NUM_CORES) $(TOPMAIN_ARGS)
ifeq ($(CHISEL_TARGET),systemverilog)
	@{ git log -n 1; git diff; } | sed 's/^/\/\/ | /' > $(dir $@).__diff__
	@cat $(dir $@).__diff__ $@ > $(dir $@).__out__ && mv $(dir $@).__out__ $@
endif

verilog: $(call docker-deps,$(TOP_V))

$(SIM_TOP_OUT): scripts/rlp/defaults.mk scripts/rlp/experiment.mode $(SCALA_FILE) $(TEST_FILE) $(RLP_STAMP) $(RLP_SOURCES)
	@echo "[memory] CONFIG=$(CONFIG) LLC=$(LLC) backend=$(RLP_BACKEND) XS_RLP_QOS=$(XS_RLP_QOS)"
	mkdir -p $(@D)
	@echo -e "\n[mill] Generating $(CHISEL_TARGET) files..." > $(TIMELOG)
	@date -R | tee -a $(TIMELOG)
	$(TIME_CMD) mill -i $(MILL_BUILD_ARGS) 'xiangshan[$(CHISEL_VERSION)].test.runMain' $(SIMTOP) \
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
	mill -i __.prepareOffline
	mill -i 'xiangshan[$(CHISEL_VERSION)].resolveFirtoolDeps'

bsp:
	mill -i mill.bsp.BSP/install

idea:
	mill -i mill.idea.GenIdea/idea

check-format:
	mill 'xiangshan[$(CHISEL_VERSION)].checkFormat'

reformat:
	mill 'xiangshan[$(CHISEL_VERSION)].reformat'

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
