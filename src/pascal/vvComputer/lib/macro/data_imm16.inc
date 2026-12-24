  data := ReadMemFast(PC);
  PC := (PC + 1) and $FFFF;
  data := data + ReadMemFast(PC) shl 8;
  PC := (PC + 1) and $FFFF;

