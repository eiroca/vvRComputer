  addr := DP_Base + (ReadMemFast(PC) + X) and $FF;
  PC := (PC + 1) and $FFFF;
  data := ReadMemFast(addr);

