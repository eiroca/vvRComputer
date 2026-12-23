(* Copyright (C) 2020-2026 Enrico Croce - AGPL >= 3.0
*
* This program is free software: you can redistribute it and/or modify it under the terms of the
* GNU Affero General Public License as published by the Free Software Foundation, either version 3
* of the License, or (at your option) any later version.
*
* This program is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without
* even the implied warranty of MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the GNU
* Affero General Public License for more details.
*
* You should have received a copy of the GNU Affero General Public License along with this program.
* If not, see <http://www.gnu.org/licenses/>.
*
*)
 with OpCodes[$08] do begin code:= @op_NOP; inst:= 'NOP'; fmt:= 'NOP'; group:= Egroup.control; mode:= Emode.imp; len:= 1; cycle:= 1; end;
 with OpCodes[$10] do begin code:= @op_NOP; inst:= 'NOP'; fmt:= 'NOP'; group:= Egroup.control; mode:= Emode.imp; len:= 1; cycle:= 1; end;
 with OpCodes[$18] do begin code:= @op_NOP; inst:= 'NOP'; fmt:= 'NOP'; group:= Egroup.control; mode:= Emode.imp; len:= 1; cycle:= 1; end;
 with OpCodes[$20] do begin code:= @op_NOP; inst:= 'NOP'; fmt:= 'NOP'; group:= Egroup.control; mode:= Emode.imp; len:= 1; cycle:= 1; end;
 with OpCodes[$28] do begin code:= @op_NOP; inst:= 'NOP'; fmt:= 'NOP'; group:= Egroup.control; mode:= Emode.imp; len:= 1; cycle:= 1; end;
 with OpCodes[$30] do begin code:= @op_NOP; inst:= 'NOP'; fmt:= 'NOP'; group:= Egroup.control; mode:= Emode.imp; len:= 1; cycle:= 1; end;
 with OpCodes[$38] do begin code:= @op_NOP; inst:= 'NOP'; fmt:= 'NOP'; group:= Egroup.control; mode:= Emode.imp; len:= 1; cycle:= 1; end;
 with OpCodes[$CB] do begin code:= @op_JMP; inst:= 'JMP'; fmt:= 'JMP'+#9+'$%.4x'; group:= Egroup.branch; mode:= Emode.abs; len:= 3; cycle:= 3; end;
 with OpCodes[$D9] do begin code:= @op_RET; inst:= 'RET'; fmt:= 'RET'; group:= Egroup.branch; mode:= Emode.imp; len:= 1; cycle:= 3; end;
 with OpCodes[$DD] do begin code:= @op_CALL; inst:= 'CALL'; fmt:= 'CALL'+#9+'$%.4x'; group:= Egroup.branch; mode:= Emode.abs; len:= 3; cycle:= 5; end;
 with OpCodes[$ED] do begin code:= @op_CALL; inst:= 'CALL'; fmt:= 'CALL'+#9+'$%.4x'; group:= Egroup.branch; mode:= Emode.abs; len:= 3; cycle:= 5; end;
 with OpCodes[$FD] do begin code:= @op_CALL; inst:= 'CALL'; fmt:= 'CALL'+#9+'$%.4x'; group:= Egroup.branch; mode:= Emode.abs; len:= 3; cycle:= 5; end;
