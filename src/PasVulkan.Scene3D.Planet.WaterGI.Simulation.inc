             private
              type TWaterGISlot=record
                    Vertices,Indices:TpvVulkanBuffer;
                    BLAS:TpvRaytracing.TBottomLevelAccelerationStructure;
                    Capacity:TpvUInt32;
                    Ready:Boolean;
                   end;
                   PWaterGISlot=^TWaterGISlot;
             private
              fWaterGISlots:array[0..MaxInFlightFrames-1] of TWaterGISlot;
              fWaterGILayout:TpvVulkanPipelineLayout;
              fWaterGIPipeline:TpvVulkanComputePipeline;
              fWaterGIModule:TpvVulkanShaderModule;
              fWaterGIStage:TpvVulkanPipelineShaderStage;
              fWaterGIMetadataChanged:Boolean;
              procedure ReleaseWaterGISlot(const aSlot:PWaterGISlot);
              procedure ReleaseWaterGI;
              procedure ExecuteWaterGI(const aCommandBuffer:TpvVulkanCommandBuffer;const aInFlightFrameIndex:TpvSizeInt);
             private
