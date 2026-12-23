              fWaterProbeLayout:TpvVulkanPipelineLayout;
              fWaterProbePipeline:TpvVulkanComputePipeline;
              fWaterProbeModule:TpvVulkanShaderModule;
              fWaterProbeStage:TpvVulkanPipelineShaderStage;
              fWaterProbeSlots:array[0..MaxInFlightFrames-1] of TWaterProbeSlot;
              procedure ReleaseWaterProbes;
              procedure PrepareWaterProbes(const aInFlightFrameIndex:TpvSizeInt);
              procedure ExecuteWaterProbes(const aCommandBuffer:TpvVulkanCommandBuffer;const aInFlightFrameIndex:TpvSizeInt;
                                           const aState:TpvScene3DPlanetWaterGPU.TRevision);
