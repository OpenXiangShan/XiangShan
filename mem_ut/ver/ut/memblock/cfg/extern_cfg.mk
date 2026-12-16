ifeq ($(SIM_TOOLS),vcs)
# V2 的 URG 行覆盖率范围。设为 0 可恢复异常缓冲区的向量反馈分支。
line_exclude_vector ?= 1
line_scope = $(if $(filter 1,$(line_exclude_vector)),scalar,shared)
line_exclusions = -elfilelist ../cfg/vcs_mk/line_$(line_scope).list
COV_TXT_CMD += $(line_exclusions)
COV_TXT_SUM_CMD += $(COV_EX_OPTION) $(line_exclusions)

# 允许通过 COV_ADD_MERGE 追加失败用例的 VDB，保留其实际命中。
line_vdb ?= $(mode)/cov/simv.vdb/vcs_cov/*.vdb
line_report ?= urgReport
.PHONY: cov_line
cov_line:
	urg -full64 -dir $(line_vdb) $(COV_ADD_MERGE) $(COV_EX_OPTION) $(line_exclusions) \
	    -metric line -format both -show ratios -report "$(line_report)"
endif
