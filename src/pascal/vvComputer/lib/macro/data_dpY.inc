  addr := DP_Base + (ReadMemFast(PC) + Y) and $FF;
  PC := (PC + 1) and $FFFF;
  data := ReadMemFast(addr);

