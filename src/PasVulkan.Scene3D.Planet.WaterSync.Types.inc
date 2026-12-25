            TWaterSyncSlot=record
             Upload,Download:TpvVulkanBuffer;
             Generation,Serial:TpvUInt64;
             Receipt,ReceiptGeneration:TpvUInt64;
             Count:TpvUInt32;
             Pending:TpvScene3DPlanetWaterWords;
             Bounds,Pumps:TpvUInt32;
             PendingBound,PendingPumps:TpvScene3DPlanetWaterWords;
             Replace:Boolean;
            end;
            TWaterSyncHeader=packed record
             Status:TpvUInt32;
             TopologyLo,TopologyHi,TickLo,TickHi:TpvUInt32;
             Resolution,Count:TpvUInt32;
             Bounds,Pumps,Replace:TpvUInt32;
            end;
            PWaterSyncHeader=^TWaterSyncHeader;
            TWaterSyncPush=packed record
             State,Working,Rows:TVkDeviceAddress;
             Topology:TpvUInt64;
             Resolution,Count,Phase,Words:TpvUInt32;
             Bounds,Pumps,Replace:TpvUInt32;
            end;
