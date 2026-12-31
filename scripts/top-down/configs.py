import re


stats_dir = ''

CSV_BASE = 'results/results_base.csv'
CSV_REF = 'results/results_ref.csv'
JSON_FILE = 'resources/spec06_rv64gcb_o2_20m.json'
OUT_BASE = 'results/results-weighted_base.csv'
OUT_REF = 'results/results-weighted_ref.csv'

INT_ONLY = False
FP_ONLY = False

# Legacy analysis switches; metadata-based plots are selected with --draw.
TOTAL_ANALYSE = True
BACKEND_ANALYSE = True
FRONTEND_ANALYSE = True
MEM_ANALYSE = True
CUSTOM_ANALYSE = True
INTEL_TOPDOWN_ANALYSE = True
ROBHEAD_ANALYSE = True

# Not benchmark_list canbe add here to specify benchmark to draw, use like:
# benchmark_list = {'libquantum','h264ref','namd', 'gamess'}

xs_custom_rename_map = {
    'IntIQFullStallAlu': 'MergeIQFullStall',
    'IntIQFullStallBrh': 'MergeIQFullStall',
    'IntIQFullStallOther': 'MergeIQFullStall',
    'FpIQFullStall': 'MergeIQFullStall',
    'VecIQFullStall': 'MergeIQFullStall',
    'LoadIQFullStall': 'MergeIQFullStallLoad',
    'StoreIQFullStall': 'MergeIQFullStallStore',
    'OtherIQFullStall': 'MergeIQFullStall',
    'RobHeadNotIssued': 'MergeRobHeadNotIssued',

    'IQEnqPolicyStallIssued': 'MergeIQpolicyStall',
    'IQEnqPolicyStall': 'MergeIQpolicyStall',

    'LoadDispatchPolicyStall' : 'MergeDispatchPolicyBandwidth',
    'StoreDispatchPolicyStall': 'MergeDispatchPolicyBandwidth',
    'OtherDispatchPolicyStall': 'MergeDispatchPolicyBandwidth',

    'BalanceDispatchPolicyStallAlu':  'MergeDispatchPolicyBalance',
    'BalanceDispatchPolicyStallBrh':  'MergeDispatchPolicyBalance',
    'BalanceDispatchPolicyStallInt':  'MergeDispatchPolicyBalance',
    'BalanceDispatchPolicyStallFp':   'MergeDispatchPolicyBalance',
    'BalanceDispatchPolicyStallVec':  'MergeDispatchPolicyBalance',
    'BalanceDispatchPolicyStallLoad': 'MergeDispatchPolicyBalance',
    'BalanceDispatchPolicyStallStore':'MergeDispatchPolicyBalance',
    'OtherBalanceDispatchPolicyStall':'MergeDispatchPolicyBalance',

    'NoStall': 'MergeBase',
    'commitInstr': 'Insts',
    'total_cycles': 'Cycles',
}

xs_frontend_rename_map = {
    'OverrideBubble': 'MergeOverrideBubble',
    'FtqFullStall': 'MergeFtqFullStall',
    'FtqUpdateBubble': 'MergeFtqUpdateBubble',
    'TAGEMissBubble': 'MergeTAGEMissBubble',
    'SCMissBubble': 'MergeSCMissBubble',
    'ITTAGEMissBubble': 'MergeITTAGEMissBubble',
    'RASMissBubble': 'MergeRASMissBubble',
    'PTAGEMissBubble': 'MergePTAGEMissBubble',
    'ICacheMissBubble': 'MergeICacheMissBubble',
    'ITLBMissBubble': 'MergeITLBMissBubble',
    'BTBMissBubble': 'MergeBTBMissBubble',
    'FetchFragBubble': 'MergeFetchFragBubble',
    'FrontendOtherCoreStall': "MergeCoreOther",

    'FlushedInsts': 'MergeBadSpecInst',

    'ControlRedirectStall': 'MergeBadSpec',

    'OtherRedirectStall': 'MergeBadSpec',
    'OtherRedirectBubble': 'MergeMisc',


    'NoStall': 'MergeBase',
    'commitInstr': 'Insts',
    'total_cycles': 'Cycles',
}

xs_backend_rename_map = {

    'IssueCancelStallOg0': 'MergeCancelStall',
    'IssueCancelStallOg1': 'MergeCancelStall',
    'IssueCancelStallOther': 'MergeCancelStall',
    'IssueDelayStall': 'MergeIssueDelayStall',
    'DivStall': 'MergeExecStall',
    'IntNotReadyStall': 'MergeExecStall',
    'FPNotReadyStall': 'MergeExecStall',
    'OtherNotReadyStall': 'MergeExecStall',

    'RobStall': 'MergeRobStall',

    'FusionBubble' : 'MergeFusion',

    'LoadDispatchPolicyStall':  'MergeDispatchPolicy',
    'StoreDispatchPolicyStall': 'MergeDispatchPolicy',
    'OtherDispatchPolicyStall': 'MergeDispatchPolicy',

    'BalanceDispatchPolicyStallAlu':  'MergeDispatchPolicy',
    'BalanceDispatchPolicyStallBrh':  'MergeDispatchPolicy',
    'BalanceDispatchPolicyStallInt':  'MergeDispatchPolicy',
    'BalanceDispatchPolicyStallFp':   'MergeDispatchPolicy',
    'BalanceDispatchPolicyStallVec':  'MergeDispatchPolicy',
    'BalanceDispatchPolicyStallLoad': 'MergeDispatchPolicy',
    'BalanceDispatchPolicyStallStore':'MergeDispatchPolicy',
    'OtherBalanceDispatchPolicyStall':'MergeDispatchPolicy',

    'IQEnqPolicyStallIssued': 'MergeIQpolicyStall',
    'IQEnqPolicyStall': 'MergeIQpolicyStall',

    'IntIQFullStallAlu': 'MergeIQFullStall',
    'IntIQFullStallBrh': 'MergeIQFullStall',
    'IntIQFullStallOther': 'MergeIQFullStall',
    'FpIQFullStall': 'MergeIQFullStall',
    'VecIQFullStall': 'MergeIQFullStall',
    'LoadIQFullStall': 'MergeIQFullStall',
    'StoreIQFullStall': 'MergeIQFullStall',
    'OtherIQFullStall': 'MergeIQFullStall',
    'RobHeadNotIssued': 'MergeIQpolicyStall',

    'ControlRecoveryStall': 'MergeRabWalkStall',
    'MemVioRecoveryStall': 'MergeRabWalkStall',
    'OtherRecoveryStall': 'MergeRabWalkStall',


    'BackendOtherCoreStall': 'MergeCoreOther',

    'IntFlStall': 'MergeFreelistStall',
    'FpFlStall': 'MergeFreelistStall',
    'VecFlStall': 'MergeFreelistStall',
    'V0FlStall': 'MergeFreelistStall',
    'VlFlStall': 'MergeFreelistStall',
    'MultiFlStall': 'MergeFreelistStall',


    'SpecialInsts': 'MergePrivileged',

    'NoStall': 'MergeBase',
    'commitInstr': 'Insts',
    'total_cycles': 'Cycles',
}

xs_mem_rename_map = {
    'IssueCancelStallLd': 'MergeCancelStall',
    'IssueCancelStallSt': 'MergeCancelStall',
    'MemNotReadyStall': 'MergeMemNotReadyStall',

    'LoadTLBStall': 'MergeLoadTLBStall',
    'LoadL1Stall': 'MergeLoadL1Stall',
    'LoadL2Stall': 'MergeLoadL2Stall',
    'LoadL3Stall': 'MergeLoadL3Stall',
    'LoadMemStall': 'MergeLoadMemStall',

    'StoreStall': 'MergeStore',
    'SqStall': 'MergeSqStall',
    'LqStall': 'MergeLqStall',


    'AtomicStall': 'MergeAtomicStall',

    'LoadMSHRReplayStall': 'MergeMSHRReplayStall',
    'LoadVioReplayStall': 'MergeLoadVioReplay',

    'MemVioRedirectStall': 'MergeMemVioRedirect',
    'MemVioRedirectBubble': 'MergeMemVioRedirect',

    'NoStall': 'MergeBase',
    'commitInstr': 'Insts',
    'total_cycles': 'Cycles',

}

xs_coarse_rename_map = {
    'OverrideBubble': 'MergeFrontend',
    'FtqFullStall': 'MergeFrontend',
    'FtqUpdateBubble': 'MergeBadSpec',
    'TAGEMissBubble': 'MergeBadSpec',
    'SCMissBubble': 'MergeBadSpec',
    'ITTAGEMissBubble': 'MergeBadSpec',
    'RASMissBubble': 'MergeBadSpec',
    'PTAGEMissBubble': 'MergeBadSpec',
    'ICacheMissBubble': 'MergeFrontend',
    'ITLBMissBubble': 'MergeFrontend',
    'BTBMissBubble': 'MergeBadSpec',
    'FetchFragBubble': 'MergeFrontend',
    'FrontendOtherCoreStall': "MergeCoreOther",

    'IssueCancelStallOg0': 'MergeCore',
    'IssueCancelStallOg1': 'MergeCore',
    'IssueCancelStallLd': 'MergeLoad',
    'IssueCancelStallSt': 'MergeStore',
    'IssueCancelStallOther': 'MergeCore',
    'IssueDelayStall': 'MergeCore',
    'DivStall': 'MergeCore',
    'IntNotReadyStall': 'MergeCore',
    'FPNotReadyStall': 'MergeCore',
    'OtherNotReadyStall': 'MergeCore',

    'MemNotReadyStall': 'MergeLoad',

    'RobStall': 'MergeCore',
    'LqStall': 'MergeLoad',
    'SqStall': 'MergeStore',

    'IntFlStall': 'MergeFreelistStall',
    'FpFlStall': 'MergeFreelistStall',
    'VecFlStall': 'MergeFreelistStall',
    'V0FlStall': 'MergeFreelistStall',
    'VlFlStall': 'MergeFreelistStall',
    'MultiFlStall': 'MergeFreelistStall',

    'FusionBubble' : 'MergeCore',

    'LoadDispatchPolicyStall':  'MergeCore',
    'StoreDispatchPolicyStall': 'MergeCore',
    'OtherDispatchPolicyStall': 'MergeCore',

    'BalanceDispatchPolicyStallAlu':  'MergeCore',
    'BalanceDispatchPolicyStallBrh':  'MergeCore',
    'BalanceDispatchPolicyStallInt':  'MergeCore',
    'BalanceDispatchPolicyStallFp':   'MergeCore',
    'BalanceDispatchPolicyStallVec':  'MergeCore',
    'BalanceDispatchPolicyStallLoad': 'MergeCore',
    'BalanceDispatchPolicyStallStore':'MergeCore',
    'OtherBalanceDispatchPolicyStall':'MergeCore',

    'IQEnqPolicyStallIssued': 'MergeCore',
    'IQEnqPolicyStall': 'MergeCore',

    'IntIQFullStallAlu': 'MergeCore',
    'IntIQFullStallBrh': 'MergeCore',
    'IntIQFullStallOther': 'MergeCore',
    'FpIQFullStall': 'MergeCore',
    'VecIQFullStall': 'MergeCore',
    'LoadIQFullStall': 'MergeCore',
    'StoreIQFullStall': 'MergeCore',
    'OtherIQFullStall': 'MergeCore',
    'RobHeadNotIssued': 'MergeCore',

    'LoadTLBStall': 'MergeLoad',
    'LoadL1Stall': 'MergeLoad',
    'LoadL2Stall': 'MergeLoad',
    'LoadL3Stall': 'MergeLoad',
    'LoadMemStall': 'MergeLoad',
    'StoreStall': 'MergeStore',

    'AtomicStall': 'MergeMisc',

    'FlushedInsts': 'MergeBadSpecInst',
    'LoadVioReplayStall': 'MergeBadSpec',

    'LoadMSHRReplayStall': 'MergeLoad',

    'ControlRedirectStall': 'MergeBadSpec',
    'MemVioRedirectStall': 'MergeBadSpec',
    'OtherRedirectStall': 'MergeBadSpec',

    'ControlRecoveryStall': 'MergeCore',
    'MemVioRecoveryStall': 'MergeCore',
    'OtherRecoveryStall': 'MergeCore',

    'SpecialInsts': 'MergePrivileged',

    'BackendOtherCoreStall': 'MergeCoreOther',
    'NoStall': 'MergeBase',

    'MemVioRedirectBubble': 'MergeBadSpec',
    'OtherRedirectBubble': 'MergeMisc',

    'commitInstr': 'Insts',
    'total_cycles': 'Cycles',
}

xs_fine_grain_rename_map = {
    'OverrideBubble': 'MergeOtherFrontend',
    'FtqFullStall': 'MergeOtherFrontend',
    'FtqUpdateBubble': 'MergeBadSpecBubble',
    'TAGEMissBubble': 'MergeBadSpecBubble',
    'SCMissBubble': 'MergeBadSpecBubble',
    'ITTAGEMissBubble': 'MergeBadSpecBubble',
    'RASMissBubble': 'MergeBadSpecBubble',
    'PTAGEMissBubble': 'MergeBadSpecBubble',
    'ICacheMissBubble': 'ICacheBubble',
    'ITLBMissBubble': 'ITlbBubble',
    'BTBMissBubble': 'MergeBadSpecBubble',
    'FetchFragBubble': 'FragmentBubble',

    'DivStall': 'LongExecute',
    'IntNotReadyStall': 'MergeInstNotReady',
    'FPNotReadyStall': 'MergeInstNotReady',

    'MemNotReadyStall': 'MemNotReady',

    'IntFlStall': 'MergeFreelistStall',
    'FpFlStall': 'MergeFreelistStall',

    'LoadTLBStall': 'DTlbStall',
    'LoadL1Stall': 'LoadL1Bound',
    'LoadL2Stall': 'LoadL2Bound',
    'LoadL3Stall': 'LoadL3Bound',
    'LoadMemStall': 'LoadMemBound',
    'StoreStall': 'MergeStoreBound',

    'AtomicStall': 'SerializeStall',

    'FlushedInsts': 'BadSpecInst',
    'LoadVioReplayStall': None,

    'LoadMSHRReplayStall': None,

    'ControlRecoveryStall': 'MergeBadSpecWalking',
    'MemVioRecoveryStall': 'MergeBadSpecWalking',
    'OtherRecoveryStall': 'MergeBadSpecWalking',

    'OtherCoreStall': 'MergeMisc',
    'NoStall': None,

    'MemVioRedirectBubble': 'MergeBadSpecBubble',
    'OtherRedirectBubble': 'MergeMisc',

    'commitInstr': 'Insts',
    'total_cycles': 'Cycles',
}

XS_CORE_PREFIX = r'\[PERF\s*\]\[time=\s*\d+\].*?\.core'

auxiliary_targets = {
    'if_fetch_bubble': fr'{XS_CORE_PREFIX}.frontend.*?ibuffer: if_fetch_bubble,\s+(\d+)',
    'if_fetch_bubble_eq_max': fr'{XS_CORE_PREFIX}.frontend.*?ibuffer: if_fetch_bubble_eq_max,\s+(\d+)',

    'inst_spec': fr'{XS_CORE_PREFIX}.backend.*?ctrlBlock\.decode: inst_spec,\s+(\d+)',
    'recovery_bubble': fr'{XS_CORE_PREFIX}.backend.*?ctrlBlock\.decode: recovery_bubble,\s+(\d+)',
    'br_mis_pred': fr'{XS_CORE_PREFIX}.backend.*?ctrlBlock.rob: br_mis_pred,\s+(\d+)',
    'total_flush': fr'{XS_CORE_PREFIX}.backend.*?ctrlBlock.rob: total_flush,\s+(\d+)',
    'exec_stall_cycle': fr'{XS_CORE_PREFIX}.backend.*?topDownMod: exec_stall_cycle,\s+(\d+)',
    'mem_stall_store': fr'{XS_CORE_PREFIX}.backend.*?topDownMod: mem_stall_store,\s+(\d+)',
    'mem_stall_l1miss': fr'{XS_CORE_PREFIX}.backend.*?topDownMod: mem_stall_l1miss,\s+(\d+)',
    'mem_stall_l2miss': fr'{XS_CORE_PREFIX}.backend.*?topDownMod: mem_stall_l2miss,\s+(\d+)',
    'mem_stall_l3miss': fr'{XS_CORE_PREFIX}.backend.*?topDownMod: mem_stall_l3miss,\s+(\d+)',
    'mem_stall_anyload': fr'{XS_CORE_PREFIX}.backend.*?topDownMod: mem_stall_anyload,\s+(\d+)',

    'waitAluCycle': fr'{XS_CORE_PREFIX}.backend.*?ctrlBlock.rob: waitAluCycle,\s+(\d+)',
    'waitMulCycle': fr'{XS_CORE_PREFIX}.backend.*?ctrlBlock.rob: waitMulCycle,\s+(\d+)',
    'waitDivCycle': fr'{XS_CORE_PREFIX}.backend.*?ctrlBlock.rob: waitDivCycle,\s+(\d+)',
    'waitBrhCycle': fr'{XS_CORE_PREFIX}.backend.*?ctrlBlock.rob: waitBrhCycle,\s+(\d+)',
    'waitJmpCycle': fr'{XS_CORE_PREFIX}.backend.*?ctrlBlock.rob: waitJmpCycle,\s+(\d+)',
    'waitCsrCycle': fr'{XS_CORE_PREFIX}.backend.*?ctrlBlock.rob: waitCsrCycle,\s+(\d+)',
    'waitFenCycle': fr'{XS_CORE_PREFIX}.backend.*?ctrlBlock.rob: waitFenCycle,\s+(\d+)',
    'waitBkuCycle': fr'{XS_CORE_PREFIX}.backend.*?ctrlBlock.rob: waitBkuCycle,\s+(\d+)',
    'waitLduCycle': fr'{XS_CORE_PREFIX}.backend.*?ctrlBlock.rob: waitLduCycle,\s+(\d+)',
    'waitStuCycle': fr'{XS_CORE_PREFIX}.backend.*?ctrlBlock.rob: waitStuCycle,\s+(\d+)',
    'waitAtmCycle': fr'{XS_CORE_PREFIX}.backend.*?ctrlBlock.rob: waitAtmCycle,\s+(\d+)',
    'waitfaluCycle': fr'{XS_CORE_PREFIX}.backend.*?ctrlBlock.rob: waitfaluCycle,\s+(\d+)',
    'waitfmacCycle': fr'{XS_CORE_PREFIX}.backend.*?ctrlBlock.rob: waitfmacCycle,\s+(\d+)',
    'waitfcvtCycle': fr'{XS_CORE_PREFIX}.backend.*?ctrlBlock.rob: waitfcvtCycle,\s+(\d+)',
    'waitfDivSqrtCycle': fr'{XS_CORE_PREFIX}.backend.*?ctrlBlock.rob: waitfDivSqrtCycle,\s+(\d+)',
    'waitfcmpCycle': fr'{XS_CORE_PREFIX}.backend.*?ctrlBlock.rob: waitfcmpCycle,\s+(\d+)',

    "commitInstr": fr'{XS_CORE_PREFIX}.backend.*?ctrlBlock.rob: commitInstr,\s+(\d+)',
    "total_cycles": fr'{XS_CORE_PREFIX}.backend.*?ctrlBlock.rob: clock_cycle,\s+(\d+)'
}


def get_metadata_counters(metadata: dict) -> list:
    # This script only guarantees compatibility with the SchemaVersion 1 format.
    if not isinstance(metadata, dict) or type(metadata.get('version')) is not int or metadata['version'] != 1:
        raise ValueError('TopDown metadata must use version 1')
    counters = metadata.get('counters')
    if not isinstance(counters, list) or not counters:
        raise ValueError('TopDown metadata must contain a non-empty counters list')

    names = set()
    priorities = set()
    reserved = set(auxiliary_targets) | {'ipc', 'cpi', 'coverage', 'bmk', 'point', 'workload'}
    for item in counters:
        if not isinstance(item, dict):
            raise ValueError('TopDown counters must be objects')
        if not isinstance(item.get('name'), str) or not item['name'].strip():
            raise ValueError('TopDown counter requires a non-empty name')
        name = item['name']
        priority = item.get('priority')
        if name == 'NumStallReasons' or name in reserved:
            raise ValueError(f'Reserved TopDown counter name: {name}')
        if name in names:
            raise ValueError(f'Duplicate TopDown counter name: {name}')
        if type(priority) is not int or priority < 0 or priority in priorities:
            raise ValueError(f'Invalid or duplicate TopDown priority for {name}: {priority}')
        names.add(name)
        priorities.add(priority)
    return sorted(counters, key=lambda item: item['priority'])


def build_targets(metadata: dict) -> dict:
    targets = {}
    for item in get_metadata_counters(metadata):
        name = re.escape(item['name'])
        targets[item['name']] = fr'{XS_CORE_PREFIX}.backend.*?ctrlBlock\.dispatch: {name},\s+(\d+)'
    targets.update(auxiliary_targets)
    return targets


def build_rename_maps(metadata: dict, requested=None) -> list:
    """Build (plot name, rename map) pairs for the existing drawing pipeline."""
    total_map = {}
    l1_maps = {}
    l2_groups = {}
    l1_names = {}
    for item in get_metadata_counters(metadata):
        name = item['name']
        for field in ('l1_group', 'l2_group'):
            group = item.get(field)
            if not isinstance(group, str) or not group.strip():
                raise ValueError(f'TopDown counter {name}: missing or invalid {field}')
        l1, l2 = item['l1_group'], item['l2_group']
        tag = l1.lower()
        # L1 tags are used as CLI names and filenames.
        if not re.fullmatch(r'[a-z0-9][a-z0-9_-]*', tag) or tag in ('total', 'custom', 'intel_topdown', 'robhead'):
            raise ValueError(f'TopDown counter {name}: invalid or reserved l1_group {l1!r}')
        if tag in l1_names and l1_names[tag] != l1:
            raise ValueError(f'TopDown counter {name}: ambiguous l1_group {l1!r}')
        l1_names[tag] = l1
        total_map[name] = 'Merge' + l1
        l1_maps.setdefault(tag, {})[name] = 'Merge' + l2
        l2_groups.setdefault(tag, set()).add(l2)

    jobs = {'total': total_map}
    for tag, rename_map in l1_maps.items():
        if len(l2_groups[tag]) > 1:
            jobs[tag] = rename_map
    if requested is None:
        return list(jobs.items())

    jobs['custom'] = xs_custom_rename_map.copy()
    selected = []
    seen = set()
    for name in requested:
        tag = name.lower()
        if tag in seen:
            continue
        seen.add(tag)
        if tag in jobs:
            selected.append((tag, jobs[tag]))
        elif tag in l1_maps:
            print(f'[INFO] Skip plot {name}: L1 group has only one L2 group')
        else:
            print(f'[WARN] Unknown plot {name}; skipping')
    return selected


spec_bmks = {
    '06': {
        'int': [
            'perlbench',
            'bzip2',
            'gcc',
            'mcf',
            'gobmk',
            'hmmer',
            'sjeng',
            'libquantum',
            'h264ref',
            'omnetpp',
            'astar',
            'xalancbmk',
        ],
        'float': [
            'bwaves', 'gamess', 'milc', 'zeusmp', 'gromacs',
            'cactusADM', 'leslie3d', 'namd', 'dealII', 'soplex',
            'povray', 'calculix', 'GemsFDTD', 'tonto', 'lbm',
            'wrf', 'sphinx3',
        ],
        'high_squash': ['astar', 'bzip2', 'gobmk', 'sjeng'],
    },
    '17': {},
}
