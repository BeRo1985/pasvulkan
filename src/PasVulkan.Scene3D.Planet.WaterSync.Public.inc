       procedure RequestWaterSync;
       procedure InvalidateWaterSyncCapture;
       procedure InvalidateWaterSyncDrivers;
       function TakeWaterSyncState(out aTopology,aTick:TpvUInt64;out aResolution:TpvUInt32;out aRooms,aBound,aPumps:TpvScene3DPlanetWaterWords):Boolean;
       //function QueueWaterSyncState(const aTopology:TpvUInt64;const aRooms,aBound,aPumps:TpvScene3DPlanetWaterWords):Boolean;
       function QueueWaterSyncState(const aTopology:TpvUInt64;const aRooms,aBound,aPumps:TpvScene3DPlanetWaterWords;const aReceipt:TpvUInt64=0):Boolean;
       function TakeWaterSyncReceipt(out aReceipt:TpvUInt64):Boolean;
       function TakeWaterSync(out aTopology,aTick:TpvUInt64;out aResolution:TpvUInt32;out aRecords:TpvScene3DPlanetWaterWords):Boolean;
       function QueueWaterSync(const aTopology:TpvUInt64;const aRecords:TpvScene3DPlanetWaterWords):Boolean;
