SP := (SP - 1) and $FFFF;
WriteMemFast(SP, PC shr 8);
SP := (SP - 1) and $FFFF;
WriteMemFast(SP, PC and $FF);

