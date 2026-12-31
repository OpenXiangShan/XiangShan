# DefaultConfig simulation profile. Select the backend in Make so RTL generation
# and the difftest host build always use the same memory model.
ifeq ($(CONFIG),DefaultConfig)
ifneq ($(filter sim-chirrtl sim-verilog emu-mk emu gsim,$(MAKECMDGOALS)),)
ifeq ($(ISSUE),E.b)
LLC ?= ZhuJiang
endif
ifeq ($(filter 1,$(WITH_DRAMSIM3) $(WITH_MCSIM)),)
WITH_YUQUAN ?= 1
ifeq ($(WITH_YUQUAN),1)
WITH_CONSTANTIN ?= 1
XS_RLP_QOS ?= $(strip $(file <scripts/rlp/experiment.mode))
endif
endif
endif
endif
