package xiangshan.mem.prefetch.temporal

import chisel3.util.log2Ceil

/** Geometry and fixed-point policy shared by the v3.4.2 training and replay paths. */
private[xiangshan] object TPPolicy {
  val producerRole = 1
  val consumerRole = 2
  val bothRoles = producerRole | consumerRole
  val roleBits = log2Ceil(bothRoles + 1)
  val kindBits = 2
  val filterSets = 32
  val filterWays = 8
  val countBits = 6
  val epochBits = 4
  val epochIntervalBits = 15
  val sampleCountBits = epochBits + epochIntervalBits
  val recordThreshold = (1 << (countBits - 1)) - 1
  val stabilityBits = 3

  val scoreBits = 6
  val initialScore = 1 << (scoreBits - 1)
  val probeCounterBits = 6
  val evidenceBits = 4
  val bypassEvidence = 12
  val bypassUsefulness = 56
  val bypassTimeliness = 40
  val lowReplacementUsefulness = 16
  val lowReplacementTimeliness = 16
  val roleTableSets = 256
  val issueCostDivisor = 4
  val metaCostNumerator = 2
  val metaCostDivisor = 5
  val usefulReward = 2

  val defaultMetaSets = 1536
  val defaultMetaWays = 16
  val defaultCompactSlots = 18432
  val defaultFullSlots = 4608
  val directorySlotBits = log2Ceil(defaultMetaSets * defaultMetaWays)
  val generationBits = 15
  val wrapEpochBits = 32
  val replacementBits = 2
  val oldestPriority = (1 << replacementBits) - 1
  val insertionPriority = oldestPriority - 1
  val minimumRecordLength = 9
  val compactOffsetBits = 16
  val compactOffsetMin = -(1 << (compactOffsetBits - 1))
  val compactOffsetMax = -compactOffsetMin - 1

  val loadQueueDepth = 16
  val candidateQueueDepth = 16
  val defaultMetaReqQueueDepth = 16
  val maxPendingTrainingPerSet = 8
  val pendingQueryQueueDepth = 4
  val samplerRequestQueueDepth = 4
  val eventQueueDepth = 4
  val resultQueueDepth = 2
}
