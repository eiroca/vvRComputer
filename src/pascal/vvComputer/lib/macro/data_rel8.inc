  data := int8(MemRead(PC);
  PC := (PC + 1) and $FFFF;
  data := int8(data);
