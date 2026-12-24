  addr := ReadMemFast(PC);
  PC := (PC + 1) and $FFFF;
  addr := addr + ReadMemFast(PC) shl 8 + X;
  PC := (PC + 1) and $FFFF;
  addr := ReadMemFast(addr) + ReadMemFast((addr + 1) and $FFFF) shl 8;
  data := ReadMemFast(addr);

