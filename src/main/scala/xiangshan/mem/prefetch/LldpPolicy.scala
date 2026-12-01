package xiangshan.mem.prefetch

import chisel3.util.log2Ceil

private[prefetch] object LldpPolicy {
  val DependenceRows = 64
  val RuleGenerationBits = 32
  val ConfidenceBits = 3
  val InitialProducerConfidence = 2
  val ConsumerThreshold = 3
  val MaximumReplayOperations = 2
  val DescriptorLengthBits = log2Ceil(MaximumReplayOperations + 2)
  val ImmediateBits = 12
  val TranslationRetryBits = 6

  val TrainQueueDepth = 16
  val RoleQueueDepth = 4
  val LaneQueueDepth = 2
  val CandidateQueueDepth = 16
  val ReturnQueueDepth = 4
}
