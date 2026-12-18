(* SPDX-License-Identifier: GPL-3.0-or-later *)
(* Build the two release notebooks from their single readable cell source. *)
root=DirectoryName[DirectoryName[$InputFileName]];
cells=Import[FileNameJoin[{root,"Tools","notebook_cells.json"}],"RawJSON"];
input[code_String]:=Module[{h,b},h=ToExpression[code,InputForm,HoldComplete];b=h/.HoldComplete[e_]:>ToBoxes[Unevaluated[e],StandardForm];If[ToExpression[b,StandardForm,HoldComplete]=!=h,Print["Notebook input round-trip failed"];Abort[]];Cell[BoxData[b],"Input"]];
KeyValueMap[Function[{name,rows},nb=Notebook[(If[#[[1]]==="Input",input[#[[2]]],Cell[#[[2]],#[[1]]]]& /@ rows),StyleDefinitions->"Default.nb"];Put[nb,FileNameJoin[{root,"Examples",name}]]],cells];
