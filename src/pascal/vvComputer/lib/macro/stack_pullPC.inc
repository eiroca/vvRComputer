PC := ReadMemFast(SP);
SP := (SP + 1) and $FFFF;
PC := PC + ReadMemFast(SP) shl 8;
SP := (SP + 1) and $FFFF;

