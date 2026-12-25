        if (fMode in [TpvScene3DPlanet.TRenderPass.TMode.ReflectiveShadowMap,TpvScene3DPlanet.TRenderPass.TMode.Voxelization]) and
           Planet.WaterGIAvailable(aInFlightFrameIndex) then begin
         // Draw the same triangle stream as the acceleration structure,
         // including when the regular terrain uses the mesh shader path.
         if UseTerrainMeshShader then begin
          aCommandBuffer.CmdBindPipeline(VK_PIPELINE_BIND_POINT_GRAPHICS,fPlanetPipeline.Handle);
          aCommandBuffer.CmdBindDescriptorSets(VK_PIPELINE_BIND_POINT_GRAPHICS,fPlanetPipelineLayout.Handle,0,2,@DescriptorSets,0,nil);
          aCommandBuffer.CmdBindDescriptorSets(VK_PIPELINE_BIND_POINT_GRAPHICS,fPlanetPipelineLayout.Handle,2,1,
                                               @Planet.fPlanetDescriptorSets[aInFlightFrameIndex].Handle,0,nil);
          if fMode=TpvScene3DPlanet.TRenderPass.TMode.Voxelization then begin
           aCommandBuffer.CmdBindDescriptorSets(VK_PIPELINE_BIND_POINT_GRAPHICS,fPlanetPipelineLayout.Handle,4,1,
                                                @fVoxelizationDescriptorSets[aInFlightFrameIndex].Handle,0,nil);
          end else if PlanetGIActive(fRendererInstance) and assigned(PlanetGIDescriptorSetLayout(fRendererInstance)) then begin
           aCommandBuffer.CmdBindDescriptorSets(VK_PIPELINE_BIND_POINT_GRAPHICS,fPlanetPipelineLayout.Handle,4,1,
                                                @PlanetGIDescriptorSet(fRendererInstance,aInFlightFrameIndex).Handle,0,nil);
          end;
         end;
         fPlanetPushConstants.Unused0:=1.0;
         aCommandBuffer.CmdPushConstants(fPlanetPipelineLayout.Handle,fShaderStageFlags,0,SizeOf(TPlanetPushConstants),@fPlanetPushConstants);
         fPlanetPushConstants.Unused0:=0.0;
         aCommandBuffer.CmdBindVertexBuffers(0,1,@Planet.fWaterSimulation.fWaterGISlots[aInFlightFrameIndex].Vertices.Handle,@Offsets);
         aCommandBuffer.CmdBindIndexBuffer(Planet.fWaterSimulation.fWaterGISlots[aInFlightFrameIndex].Indices.Handle,64,VK_INDEX_TYPE_UINT32);
         aCommandBuffer.CmdDrawIndexedIndirect(Planet.fWaterSimulation.fWaterGISlots[aInFlightFrameIndex].Indices.Handle,0,1,20);
         if UseTerrainMeshShader then begin
          // The next planet rebinds its own sets but reuses the first two.
          aCommandBuffer.CmdBindPipeline(VK_PIPELINE_BIND_POINT_GRAPHICS,BoundTerrainMeshPipeline.Handle);
          aCommandBuffer.CmdBindDescriptorSets(VK_PIPELINE_BIND_POINT_GRAPHICS,fTerrainMeshPipelineLayout.Handle,0,2,@DescriptorSets,0,nil);
         end;
        end;
