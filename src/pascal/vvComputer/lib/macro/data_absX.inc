  addr := ReadMemFast(PC);
  PC := (PC + 1) and $FFFF;
  addr := (addr + ReadMemFast(PC) shl 8 + X) and $FFFF;
  PC := (PC + 1) and $FFFF;
  data := ReadMemFast(addr);

