  addr := DP_Base + (ReadMemFast(PC) + X) and $FF;
  PC := (PC + 1) and $FFFF;
  addr := ReadMemFast(addr) + ReadMemFast((addr and $FF00) + ((addr + 1) and $FF)) shl 8;
  data := ReadMemFast(addr);

