  data := MemRead(PC);
  PC := (PC + 1) and $FFFF;
  data := int16(data + MemRead(PC) shl 8);
  PC := (PC + 1) and $FFFF;
