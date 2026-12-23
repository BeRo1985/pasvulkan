            TWaterFallSound=record
             Position:TpvVector3;
             Flow,Drop:TpvFloat;
            end;
            TWaterFallSounds=array of TWaterFallSound;
            TWaterFallSlot=record
             Draw,Download:TpvVulkanBuffer;
             Generation,Serial:TpvUInt64;
            end;
            TWaterFallSummary=packed record
             Command:TVkDrawIndirectCommand;
             Overflow,Count:TpvUInt32;
             Topology:TpvUInt64;
             Rows:array[0..63] of packed record
              X,Y,Z,Flow,Drop:TpvFloat;
              Reserved:array[0..2] of TpvUInt32;
             end;
            end;
            PWaterFallSummary=^TWaterFallSummary;
