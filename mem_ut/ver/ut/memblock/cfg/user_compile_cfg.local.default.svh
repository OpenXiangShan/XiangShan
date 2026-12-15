// 本地编译配置模板：默认不定义任何功能覆盖率开关。
// 此文件复制为 user_compile_cfg.local.svh；个人文件不提交。
// 取消所需行的注释并使用 fcov=on 重新编译即可启用。
// 定义即开启，不要写成 `define <宏名> 0。
// `define MEMBLOCK_FCOV_VECTOR_US_EN
// `define MEMBLOCK_FCOV_LOAD_UNIT_EN
// `define MEMBLOCK_FCOV_STORE_UNIT_EN
// `define MEMBLOCK_FCOV_DTLB_EN

// 局部 DTLB RM 默认关闭，与上述功能覆盖率开关独立，不要求 fcov=on。
// 仅在需要局部模型和标量提交异常检查时取消注释，并重新编译。
// `define MEMBLOCK_RM_DTLB_EN
