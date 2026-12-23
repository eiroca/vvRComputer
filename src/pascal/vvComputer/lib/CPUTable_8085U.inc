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
 with OpCodes[$08] do begin code:= @op_DSUB; inst:= 'DSUB'; fmt:= 'DSUB'; group:= Egroup.arith; mode:= Emode.reg; len:= 1; cycle:= 3; end;
 with OpCodes[$10] do begin code:= @op_ARHL; inst:= 'ARHL'; fmt:= 'ARHL'; group:= Egroup.logic; mode:= Emode.reg; len:= 1; cycle:= 2; end;
 with OpCodes[$18] do begin code:= @op_RDEL; inst:= 'RDEL'; fmt:= 'RDEL'; group:= Egroup.logic; mode:= Emode.reg; len:= 1; cycle:= 3; end;
 with OpCodes[$20] do begin code:= @op_RIM; inst:= 'RIM'; fmt:= 'RIM'; group:= Egroup.control; mode:= Emode.imp; len:= 1; cycle:= 3; end;
 with OpCodes[$28] do begin code:= @op_LDHI; inst:= 'LDHI'; fmt:= 'LDHI'+#9+'$%.2x'; group:= Egroup.data; mode:= Emode.imm; len:= 2; cycle:= 3; end;
 with OpCodes[$30] do begin code:= @op_SIM; inst:= 'SIM'; fmt:= 'SIM'; group:= Egroup.control; mode:= Emode.imp; len:= 1; cycle:= 1; end;
 with OpCodes[$38] do begin code:= @op_LDSI; inst:= 'LDSI'; fmt:= 'LDSI'+#9+'$%.2x'; group:= Egroup.data; mode:= Emode.imm; len:= 2; cycle:= 3; end;
 with OpCodes[$CB] do begin code:= @op_RSTV; inst:= 'RSTV'; fmt:= 'RSTV'; group:= Egroup.branch; mode:= Emode.abs; len:= 1; cycle:= 1; end;
 with OpCodes[$D9] do begin code:= @op_SHLX; inst:= 'SHLX'; fmt:= 'SHLX'; group:= Egroup.data; mode:= Emode.ind_reg; len:= 1; cycle:= 3; end;
 with OpCodes[$DD] do begin code:= @op_JNK; inst:= 'JNK'; fmt:= 'JNK'+#9+'$%.4x'; group:= Egroup.branch; mode:= Emode.abs; len:= 3; cycle:= 2; end;
 with OpCodes[$ED] do begin code:= @op_LHLX; inst:= 'LHLX'; fmt:= 'LHLX'; group:= Egroup.data; mode:= Emode.ind_reg; len:= 1; cycle:= 3; end;
 with OpCodes[$FD] do begin code:= @op_JK; inst:= 'JK'; fmt:= 'JK'+#9+'$%.4x'; group:= Egroup.branch; mode:= Emode.abs; len:= 3; cycle:= 2; end;
