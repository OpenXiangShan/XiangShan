package xiangshan.mem.prefetch.temporal

import chisel3.util.log2Ceil

/** TP geometry, fixed-point training policy and pipeline queue capacities. */
private[prefetch] object TemporalPolicy {
  val producerRole = 1
  val consumerRole = 2
  val bothRoles = producerRole | consumerRole
  val replacementBits = 2
  val oldestPriority = (1 << replacementBits) - 1
  val insertionPriority = oldestPriority - 1
  val lowReplacementUsefulness = 16
  val lowReplacementTimeliness = 16

  val defaultMetaReqQueueDepth = 16
  val maxPendingTrainingPerSet = 8
  val pendingQueryQueueDepth = 4
  val samplerRequestQueueDepth = 4
  val RoleBits = 2
  val KindBits = 2

  val FilterSets = 32
  val FilterWays = 8
  val CountBits = 6
  val EpochBits = 4
  val EpochIntervalBits = 15
  val SampleCountBits = EpochBits + EpochIntervalBits
  val RecordThreshold = (1 << (CountBits - 1)) - 1
  val StabilityBits = 3

  val ConfSets = 64
  val RoleSets = 256
  val ScoreBits = 6
  val InitialScore = 1 << (ScoreBits - 1)
  val ProbeCounterBits = 6
  val EvidenceBits = 4
  val BypassEvidence = 12
  val BypassUsefulness = 56
  val BypassTimeliness = 40
  val IssueCostShift = 2
  val IssueCostDivisor = 1 << IssueCostShift
  val MetaCostNumerator = 2
  val MetaCostDivisor = 5
  val UsefulReward = 2

  val MetaSets = 1536
  val MetaWays = 16
  val CompactSlots = 18432
  val FullSlots = 4608
  val DirectorySlotBits = log2Ceil(MetaSets * MetaWays)
  val RecordGenerationBits = 15
  val WrapEpochBits = 32
  val MinimumRecordLength = 9
  val CompactOffsetBits = 16
  val CompactOffsetMin = -(1 << (CompactOffsetBits - 1))
  val CompactOffsetMax = -CompactOffsetMin - 1

  val LoadQueueDepth = 16
  val CandidateQueueDepth = 16
  val EventQueueDepth = 4
  val ResultQueueDepth = 2
}
