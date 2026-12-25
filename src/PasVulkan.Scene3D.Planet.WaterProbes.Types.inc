            // A valid unmanaged answer leaves the caller on the ordinary surface path.
            // Zero ceiling means open sky. A full room has no surface below its ceiling.
            TWaterSample=record
             Managed,Valid,Solid,Full:Boolean;
             Storey:TpvInt32;
             FloorRadius,CeilingRadius,SurfaceRadius,Depth:TpvScalar;
             Flow:TpvVector3;
             TopologyRevision,WaterRevision:TpvUInt64;
            end;
            // Host and shader share a 16-word record. The radius key is signed and relative
            // to the planet's bottom radius, in the same units as the interval endpoints.
            TWaterProbeRow=packed record
             Texel:TpvUInt32;
             Height:TpvInt32;
             Flags:TpvUInt32;
             Storey,Bottom,Ceiling:TpvInt32;
             Depth,VelocityX,VelocityY,VelocityZ:TpvFloat;
             TopologyRevision,WaterRevision:TpvUInt64;
             Next,Reserved:TpvInt32;
             function Covers(const aTexel:TpvUInt32;const aHeight:TpvInt32;const aRevision:TpvUInt64):Boolean;
             procedure Decode(const aBottomRadius:TpvFloat;out aWater:TWaterSample);
            end;
            PWaterProbeRow=^TWaterProbeRow;
            TWaterProbeRows=array of TWaterProbeRow;
            TWaterProbeMap=record
             Number:TpvUInt64;
             Texels:TpvScene3DPlanetWaterWords;
            end;
            TWaterProbeSlot=record
             Buffer:TpvVulkanBuffer;
             Generation,Serial:TpvUInt64;
             Points,Searches:TpvInt32;
            end;
            TWaterProbePush=packed record
             State,Rows:TVkDeviceAddress;
             Resolution,FrameIndex:TpvUInt32;
             BottomRadius,CellSize,DeltaTime:TpvFloat;
             Count:TpvUInt32;
             Topology:TpvUInt64;
            end;
