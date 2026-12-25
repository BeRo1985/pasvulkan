       // Registers the position for the next available frame. A pending sample has
       // Managed set and Valid clear. Unmanaged points retain the ordinary surface API.
       function GetWaterAt(const aPosition:TpvVector3;out aWater:TWaterSample):Boolean;
       function GetWaterFlowAt(const aPosition:TpvVector3;out aFlow:TpvVector3):Boolean;
       // Select a point in a wet enclosed room and refresh the rotating column search.
       function GetWaterHabitat(const aIndex:TpvUInt32;out aPosition:TpvVector3;out aWater:TWaterSample):Boolean;
