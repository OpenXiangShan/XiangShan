package xiangshan.mem.prefetch.lldp

import chisel3.util.log2Ceil

private[prefetch] object LldpAddressPolicy {
  val DefaultSets = 256
  val DefaultIndexBits = log2Ceil(DefaultSets)
  val GenerationBits = 32
  val BatchBits = 4
  val ScanIntervalBits = 12
  val EpochBits = BatchBits + ScanIntervalBits
  val AgeBatches = 8
  val TokenBits = 4
  val PromotionThreshold = 2
  val TrainThreshold = 3
  val QualityThreshold = 2
  val InitialQuality = 4
  val InitialTokens = 2
  val QualityStep = 2
  val UsefulTokens = 4
  val TrainPenalty = 2

  val AddressQueueDepth = 64
  val PhysicalQueueDepth = 8
  val PromotionQueueDepth = 4
  val TrainRetryBudget = 68
  val TrainRetryBits = log2Ceil(TrainRetryBudget + 1)
}
