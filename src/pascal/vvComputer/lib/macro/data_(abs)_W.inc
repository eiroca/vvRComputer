  addr := ReadMemFast(PC);
  PC := (PC + 1) and $FFFF;
  addr := addr + ReadMemFast(PC) shl 8;
  PC := (PC + 1) and $FFFF;
  addr := ReadMemFast(addr) + ReadMemFast((addr and $FF00) + ((addr + 1) and $FF)) shl 8;
  data := ReadMemFast(addr);

