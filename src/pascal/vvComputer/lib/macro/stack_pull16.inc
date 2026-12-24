  data := ReadMemFast(SP);
  SP := (SP + 1) and $FFFF;
  data := data + ReadMemFast(SP) shl 8; 
  SP := (SP + 1) and $FFFF;
  
