package xiangshan.mem.prefetch.lldp

import chisel3.util.log2Ceil

private[xiangshan] object LLDPPolicy {
  val defaultAddressSets = 256
  val defaultAddressIndexBits = log2Ceil(defaultAddressSets)
  val dependenceRows = 64
  val ownerGenerationBits = 32
  val confidenceBits = 3
  val producerThreshold = 2
  val consumerThreshold = 3
  val initialProducerConfidence = 2
  val promotionThreshold = 2
  val trainThreshold = 3
  val qualityThreshold = 2
  val initialQuality = 4
  val initialTokens = 2
  val qualityStep = 2
  val usefulTokens = 4
  val trainPenalty = 2
  val tokenBits = 4
  val batchBits = 4
  val scanIntervalBits = 12
  val scanEpochBits = batchBits + scanIntervalBits
  val ageBatches = 8
  val samplePriorityBits = 2
  val oldestSample = (1 << samplePriorityBits) - 1
  val insertedSample = oldestSample - 1

  val dependenceQueueDepth = 16
  val addressQueueDepth = 64
  val retryBudget = 68
  val retryBits = log2Ceil(retryBudget + 1)
  val translationRetryBits = 6
  val laneQueueDepth = 2
  val candidateQueueDepth = 16
  val physicalQueueDepth = 8
  val eventQueueDepth = 4
  val maxReplayOperations = 2
  val descriptorLengthBits = log2Ceil(maxReplayOperations + 2)
  val immediateBits = 12
}
