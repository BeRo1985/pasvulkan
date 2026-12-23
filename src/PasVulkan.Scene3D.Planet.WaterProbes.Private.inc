       // Only the simulation and topology hooks obtain a graph reference. Game callers
       // use the conservative column directory and completed rows under fWaterProbeLock.
       fWaterProbeMaps:array of TWaterProbeMap;
       fWaterProbeMap:TWaterProbeMap;
       fWaterProbeAddress:TVkDeviceAddress;
       fWaterProbeGeneration,fWaterProbeSerial,fWaterProbeAccepted:TpvUInt64;
       fWaterProbeRequests,fWaterProbeAnswers,fWaterProbeHabitats:TWaterProbeRows;
       fWaterProbeRequestHeads,fWaterProbeAnswerHeads:array of TpvInt32;
       fWaterProbeCount,fWaterProbeHabitatCount,fWaterProbeHabitatCursor:TpvInt32;
       fWaterProbeSearch:Boolean;
       procedure CaptureWaterProbeMap(const aNumber:TpvUInt64;const aTexels:TpvScene3DPlanetWaterWords);
       procedure ResetWaterProbeMap;
       procedure RefreshWaterProbeMap;
       procedure InvalidateWaterProbes;
       function WaterProbeCandidate(const aTexel:TpvUInt32):Boolean;
       procedure QueueWaterProbe(const aTexel:TpvUInt32;const aHeight:TpvInt32;const aBucket:TpvInt32);
