package xiangshan.mem.prefetch.lldp

import chisel3.util.log2Ceil

private[xiangshan] object LLDPPolicy {
  val dependenceRows = 64
  val ownerGenerationBits = 32
  // A rule generation can wrap after 2^32 edits.  The epoch bit is carried
  // beside every live rule reference so a pre-wrap owner cannot revive when
  // the numeric generation returns to its old value.
  val ownerEpochBits = 1
  val confidenceBits = 3
  val producerThreshold = 2
  val consumerThreshold = 3
  val baseThreshold = 3
  val initialProducerConfidence = 2

  val dependenceQueueDepth = 16
  val translationRetryBits = 6
  val laneQueueDepth = 2
  val candidateQueueDepth = 16
  val eventQueueDepth = 4
  val scanQueueDepth = 4
  val scanBatchSlots = scanQueueDepth * 2
  val recentPrimaryEntries = 64
  val maxReplayOperations = 2
  val descriptorLengthBits = log2Ceil(maxReplayOperations + 2)
  val immediateBits = 12
}
