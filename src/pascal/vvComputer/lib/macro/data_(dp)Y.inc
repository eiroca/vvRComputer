  addr := DP_Base + ReadMemFast(PC);
  PC := (PC + 1) and $FFFF;
  addr := ReadMemFast(addr) + ReadMemFast((addr and $FF00) + ((addr + 1) and $FF)) shl 8 + Y;
  data := ReadMemFast(addr);

