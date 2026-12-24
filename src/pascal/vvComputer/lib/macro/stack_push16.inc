  SP := (SP - 1) and $FFFF;
  WriteMemFast(SP, (data shr 8) and $FF);
  SP := (SP - 1) and $FFFF;
  WriteMemFast(SP, data and $FF);
