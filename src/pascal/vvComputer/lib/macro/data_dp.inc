  addr := DP_Base + ReadMemFast(PC);
  PC := (PC + 1) and $FFFF;
  data := ReadMemFast(addr);

