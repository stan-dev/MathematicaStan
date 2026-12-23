(* ::Package:: *)

(* :Title: MathematicaStan, a MMA interface to CmdStan *)
(* :Context: CmdStan` *)
(* :Author: Vincent Picaud *)
(* :Date: 2020 *)
(* :Package Version: 2.2 *)
(* :Mathematica Version: 11+ *)
(* :Keywords: Stan, CmdStan, Bayesian *)


BeginPackage["CmdStan`"];

Unprotect @@ Names["CmdStan`*"];
ClearAll @@ Names["CmdStan`*"];


(* ::Chapter:: *)
(*Public declarations*)


(* ::Subchapter:: *)
(*Messages*)


CmdStan::cmdStanDirectoryNotDefined="CmdStan directory does not exist, use SetCmdStanDirectory[dir] to define it. This is something like SetCmdStanDirectory[\"~/GitHub/cmdstan/\"]";
CmdStan::usage="Reserved symbol for error messages";
CmdStan::incorrectFileExtension="Expected \".`1`\", got \".`2`\"";
CmdStan::stanExeNotFound="Stan executable \"`1`\" not found.";
CmdStan::stanOutputFileNotFound="Stan output file \"`1`\" not found.";
CmdStan::stanDataFileNotFound="Stan data file \"`1`\" not found.";
CmdStan::OSsupport="MathematicaStan does not support this OS=`1`";
CmdStan::optionSupport="The option \"`1`\" is not supported in this context";
CmdStan::unsupportedData="Cannot export variable \"`1`\": only real numbers and regular arrays of real numbers are supported.";
CmdStan::stanOutputFileInvalid="Stan output file \"`1`\" has no draws or is truncated.";
CmdStan::pathWithSpace="Make does not support spaces in path: \"`1`\".";


(* ::Subchapter:: *)
(*Options*)


StanVerbose::usage="A boolean option to define verbosity.";


(* ::Subchapter:: *)
(*Functions*)


$CmdStanConfigurationFile;
GetCmdStanDirectory;
SetCmdStanDirectory;


ExportStanCode;
CompileStanCode;


StanOptions;

OptimizeDefaultOptions;
SampleDefaultOptions;
VariationalDefaultOptions;

StanOptionExistsQ;
GetStanOption;
SetStanOption;
RemoveStanOption;


ExportStanData;


RunStan;


StanResult;
ImportStanResult;


GetStanResult;
GetStanResultMeta;


StanResultKeys;
StanResultMetaKeys;
StanResultReducedKeys;
StanResultReducedMetaKeys;


(* ::Chapter:: *)
(*Private*)


Begin["`Private`"];


(* ::Subchapter:: *)
(*Stan options*)


StanOptions::usage="A structure that holds options";

OptimizeDefaultOptions::usage="Default options for likelihood optimization";
SampleDefaultOptions::usage="Default options for HMC sampling";
VariationalDefaultOptions::usage="Default options for Variational Bayes";

OptimizeDefaultOptions=StanOptions[<|"method"->{"optimize",<||>}|>];
SampleDefaultOptions=StanOptions[<|"method"->{"sample",<||>}|>];
VariationalDefaultOptions=StanOptions[<|"method"->{"variational",<||>}|>];


(* ::Subchapter:: *)
(*Files & Directories*)


$CmdStanConfigurationFile::usage="User configuration file name. Mainly used to store CmdStan directory.";
$CmdStanConfigurationFile=FileNameJoin[{$UserBaseDirectory,"ApplicationData","CmdStanConfigurationFile.txt"}];


GetCmdStanDirectoryQ[]:=FileExistsQ[$CmdStanConfigurationFile]&&DirectoryQ[Import[$CmdStanConfigurationFile]]


GetCmdStanDirectory::usage="GetCmdStanDirectory[] returns CmdStan directory";
GetCmdStanDirectory[]:=If[!GetCmdStanDirectoryQ[],Message[CmdStan::cmdStanDirectoryNotDefined];$Failed,Import[$CmdStanConfigurationFile]];
(* Warn as soon as the package is loaded if the directory is not defined *)
GetCmdStanDirectory[];


SetCmdStanDirectory::usage="SetCmdStanDirectory[directory_String] modifies CmdStanDirectory";
SetCmdStanDirectory[directory_String]:=(Export[$CmdStanConfigurationFile,directory];directory)


(* ::Subchapter:: *)
(*File extensions helper*)


CheckFileNameExtensionQ[fileName_String, expectedExt_String] :=
        Module[{name,ok},
               name = FileNameTake[fileName];
               ok = If[expectedExt == "", FileExtension[name] == "", StringEndsQ[name, "." <> expectedExt]];
               If[Not@ok,Message[CmdStan::incorrectFileExtension, expectedExt, FileExtension[name]]];
               ok
        ];


(* Only removes the extensions this package knows about: "model.v2.stan" gives "model.v2" *)
removeStanExtension[fileName_String] := StringReplace[fileName, RegularExpression["\\.(data\\.R|data|stan|csv|exe|R)$"] -> ""];


(* Returns DirectoryName[stanFileName] or Directory[] if DirectoryName[stanFileName]=="" 
 * One must avoid to have Path="" as FileNameJoin[{"","filename"}] returns /filename which is not we want
 *)
getDirectory[filename_String] := If[DirectoryName[filename]!="",DirectoryName[filename],Assert[Directory[]!=""]; Directory[]];

(* Get directory/filename.ext *)
getDirectoryFileName[filename_String] :=FileNameJoin[{getDirectory[filename], FileNameTake[filename]}];

(* Supports composite extensions, by example /tmp/filename.data.R returns /tmp/filename *)
getDirectoryFileNameWithoutExt[filename_String] :=FileNameJoin[{getDirectory[filename], removeStanExtension[FileNameTake[filename]]}];

(* modify \\ \[Rule] / in case of Windows OS (because of cygwin that needs / despite running under Windows) *)
jeffPatterson[filename_String] := If[$OperatingSystem == "Windows", StringReplace[filename,"\\"->"/"],filename];


generateStanExecFileName[stanFileName_String] :=
        Module[{stanExecFileName},
               stanExecFileName = getDirectoryFileNameWithoutExt[stanFileName];
               stanExecFileName = jeffPatterson[stanExecFileName];
               If[$OperatingSystem == "Windows",stanExecFileName = stanExecFileName <> ".exe"];  
               stanExecFileName            
        ];

generateStanDataFileName[stanFileName_String] :=
        Module[{stanDataFileName},
               (* caveat: use FixedPoint beacause of .data.R *)
               stanDataFileName = getDirectoryFileNameWithoutExt[stanFileName];
               stanDataFileName = jeffPatterson[stanDataFileName]; (* not sure: to check *)
               stanDataFileName = stanDataFileName <> ".data.R";
               stanDataFileName            
        ];

generateStanOutputFileName[stanFileName_String,processId_Integer?NonNegative] :=
        Module[{stanOutputFileName},
               stanOutputFileName = getDirectoryFileNameWithoutExt[stanFileName];
               If[processId>0,
                  stanOutputFileName = stanOutputFileName <> "_" <> ToString[processId]
               ];
               stanOutputFileName = jeffPatterson[stanOutputFileName]; (* not sure: to check *)
               stanOutputFileName = stanOutputFileName <> ".csv";
               
               stanOutputFileName          
        ];


(* ::Subchapter:: *)
(*Stan code*)


ExportStanCode::usage="ExportStanCode[stanCodeFileName_String, stanCode_String] exports Stan code, return filename WITH path (MMA export generally only returns the file name)";

ExportStanCode[stanCodeFileName_String, stanCode_String]:=
        Module[{dirStanCodeFileName, code, oldCode},
               (* Check extension *)
               If[!CheckFileNameExtensionQ[stanCodeFileName,"stan"],Return[$Failed]];

               (* add explicit dir *)
               dirStanCodeFileName=getDirectoryFileName[stanCodeFileName];

               (* Check if code has changed, if not, do not overwrite file (=do nothing).
                * Bytes are compared, so that non ASCII characters do not trigger a rewrite. *)
               code=ToCharacterCode[stanCode,"UTF-8"];
               oldCode=If[FileExistsQ[dirStanCodeFileName],BinaryReadList[dirStanCodeFileName],None];

               If[oldCode=!=code,
                  PrintTemporary["Stan code changed..."];
                  Export[dirStanCodeFileName,code,"Byte"],
                  PrintTemporary["Identical Stan code."];
               ];

               dirStanCodeFileName
        ];


(* ::Subchapter:: *)
(*Stan code compilation*)


CompileStanCode::usage = "CompileStanCode[stanCodeFileName_String,opts] generates Stan executable (takes some time). Default options {StanVerbose -> True}";

Options[CompileStanCode] = {StanVerbose -> True};

CompileStanCode[stanCodeFileName_String, opts : OptionsPattern[]] :=
        Module[{command, cmdStanDirectory, stanExecFileName, verbose, runprocessResult},
               
               If[Not@CheckFileNameExtensionQ[stanCodeFileName, "stan"], Return[$Failed]];
               
               stanExecFileName = generateStanExecFileName[stanCodeFileName];
               If[StringContainsQ[stanExecFileName," "], Message[CmdStan::pathWithSpace,stanExecFileName]; Return[$Failed]];
               cmdStanDirectory = GetCmdStanDirectory[];
               If[cmdStanDirectory === $Failed, Return[$Failed]];
               (* Maybe useful for Windows https://mathematica.stackexchange.com/q/140700/42847 *)
               (* ExpandFileName: there is no shell to expand "~" *)
               command = {"make","-C",ExpandFileName[cmdStanDirectory],stanExecFileName};
               
               verbose = OptionValue[StanVerbose];
               If[verbose,Print["Running: ",StringRiffle[command," "]]];
               runprocessResult = RunProcess[command];
               If[verbose,Print[runprocessResult["StandardOutput"]]];
               
               If[runprocessResult["ExitCode"]==0, stanExecFileName, Print[runprocessResult["StandardError"]]; $Failed]                
        ];


(* ::Section:: *)
(*Convert data to RData, dispatched according to input type*)


(* ::Subsection:: *)
(*Number formatting (CForm forces the "1.e-7" scientific notation)*)


realQ[x_] := IntegerQ[x] || x === Infinity || x === -Infinity || x === Indeterminate || (NumericQ[x] && Head[N[x]] === Real);


numberToString[n_Integer] := ToString[n];
numberToString[Infinity] := "Inf";
numberToString[-Infinity] := "-Inf";
numberToString[Indeterminate] := "NaN";
numberToString[x_] := ToString[CForm[N[x]]];


RDumpToStringHelper[V_List] := "c(" <> StringRiffle[numberToString /@ V, ", "] <> ")";


(* ::Subsection:: *)
(*Scalar*)


RDumpToString[name_String, value_?realQ] := name <> " <- " <> numberToString[value] <> "\n";


(* ::Subsection:: *)
(*Vector, matrix and higher rank arrays*)


(* CAVEAT: R uses column major ordering, hence the reversed transposition *)
RDumpToString[name_String, value_?(ArrayQ[#, _, realQ] &)] :=
        Module[{array, dims, flat},
               array = Normal[value];
               dims = Dimensions[array];
               If[Length[dims] == 1, Return[name <> " <- " <> RDumpToStringHelper[array] <> "\n"]];
               flat = If[MemberQ[dims, 0], {}, Flatten[Transpose[array, Reverse[Range[Length[dims]]]]]];
               name <> " <- structure(" <> RDumpToStringHelper[flat] <> ", .Dim = " <> RDumpToStringHelper[dims] <> ")\n"
        ];


(* Anything else is not supported *)
RDumpToString[_, _] := $Failed;


ExportStanData::usage =
"ExportStanData[fileNameDataR_?StringQ,Rdata_Association] creates a .data.R file from an association <|\"variable_name\"->value...|>. value can be a scalar, a vector or a matrix";

ExportStanData[stanFileName_String,Rdata_Association]:=
        Module[{str,stanOutputFileName,dumps,failed},
               (* Convert everything first: nothing is written if a variable is not supported *)
               dumps=KeyValueMap[RDumpToString[#,#2]&,Rdata];
               failed=Flatten[Position[dumps,$Failed,{1},Heads->False]];
               If[failed=!={},Message[CmdStan::unsupportedData,Keys[Rdata][[First[failed]]]];Return[$Failed]];
               (* Add .data.R extension if required *)
               stanOutputFileName=generateStanDataFileName[stanFileName];
               (* Open file and save data *)
               str=OpenWrite[stanOutputFileName];
               If[str===$Failed,Return[$Failed]];
               WriteString[str,StringJoin[dumps]];
               Close[str];
               stanOutputFileName
        ];


(* ::Subchapter:: *)
(*Stan option management (Refactoring: simplify and use StanOption[Association]*)


(* ::Section:: *)
(*Command line string*)


optionValueToString[True] := "1";
optionValueToString[False] := "0";
optionValueToString[value_String] := value;
optionValueToString[value_?realQ] := numberToString[value];
optionValueToString[value_] := ToString[value];


argumentList[opt_Association] := Flatten[KeyValueMap[argumentNode, opt]];
argumentNode[key_String, {Null, sub_}] := {key, argumentList[sub]};
argumentNode[key_String, {value_, sub_}] := {key <> "=" <> optionValueToString[value], argumentList[sub]};


(* CmdStan reads method sub-options ("adapt", ...) only right after "method":
 * they must come before the other top level arguments, whatever the definition order. *)
stanOptionToArgumentList[opt_Association] :=
        Module[{otherArguments = {"id", "data", "init", "random", "output", "num_threads"}},
               argumentList[Join[KeyTake[opt, {"method"}],
                                 KeyDrop[opt, Prepend[otherArguments, "method"]],
                                 KeySelect[opt, MemberQ[otherArguments, #] &]]]
        ];


stanOptionToCommandLineString[opt_] := StringRiffle[stanOptionToArgumentList[opt], " "];


Format[StanOptions[opt_Association]] := stanOptionToCommandLineString[opt];


(* ::Section:: *)
(*Split option string*)


splitOptionString[keys_String]:=StringSplit[keys,"."];


(* ::Section:: *)
(*Check option (it it exists)*)


(* ::Text:: *)
(*Needs FoldWhile (see https://mathematica.stackexchange.com/questions/19102/foldwhile-and-foldwhilelist )*)


foldWhile[f_,test_,start_,secargs_List]:=
        Module[{last=start},Fold[If[test[##],last=f[##],Return[last,Fold]]&,start,secargs]];


stanOptionExistsQ[StanOptions[opt_Association],{keys__String}]:=
        Module[{status},foldWhile[Last[#1][#2]&,(status=KeyExistsQ[Last[#1],#2])&,{"",opt},{keys}];status]


StanOptionExistsQ::usage="StanOptionExistsQ[opt_StanOptions,optionString_String] check if the option exists";
StanOptionExistsQ[opt_StanOptions,optionString_String]:=stanOptionExistsQ[opt,splitOptionString[optionString]];


(* ::Section:: *)
(*Get option*)


getStanOption[StanOptions[opt_Association],{keys__String}]:=
        Module[{status,extracted},
               extracted=foldWhile[Last[#1][#2]&,(status=KeyExistsQ[Last[#1],#2])&,{"",opt},{keys}];
               If[status,extracted,$Failed]
        ];
getStanOptionValue[opt_StanOptions,{keys__String}]:=With[{result=getStanOption[opt,{keys}]},If[result===$Failed,result,First[result]]];


GetStanOption::usage="GetStanOption[opt_StanOptions, optionString_String] return Stan option value, $Failed if the option is not defined";

GetStanOption[opt_StanOptions, optionString_String]:=getStanOptionValue[opt,splitOptionString[optionString]];


(* ::Section:: *)
(*Set option*)


(* ::Text:: *)
(*Compared to the SO answer the Merge associated function nestedMerge[] merge the assoc[[All, 2]] association, value is set to the last not Null element (this is the role of nestedMergeHelper[])*)


nestedMerge[assoc : {__Association}] := Merge[assoc, nestedMerge];
nestedMergeHelper[arg_List] := With[{cleaned = Select[arg, Not[# === Null] &]}, If[cleaned == {}, Null, Last[cleaned]]];
nestedMerge[assoc : {{_, __Association} ..}] := {nestedMergeHelper[assoc[[All, 1]]], Merge[assoc[[All, 2]], nestedMerge]};


setStanOption[StanOptions[org_Association], {keys__String}, value_] := Module[{tmp},
                                                                              tmp = {org, Fold[ <|#2 -> If[AssociationQ[#], {Null, #}, #]|> &, {value, <||>}, Reverse@{keys}]};
                                                                              StanOptions[nestedMerge[tmp]]
                                                                       ];


SetStanOption::usage="SetStanOption[opt_StanOptions, optionString_String, value_] add or overwrite the given Stan option.";
SetStanOption[opt_StanOptions, optionString_String, value_] := setStanOption[opt,splitOptionString[optionString],value];


(* ::Section:: *)
(*Delete option*)


removeStanOption[StanOptions[org_Association], {oneKey_}]:=StanOptions[KeyDrop[org,oneKey]];

removeStanOption[StanOptions[org_Association], {keys__,last_}]:=
        Module[{extracted,buffer,indices},
               If[stanOptionExistsQ[StanOptions[org], {keys,last}]===False,Return[StanOptions[org]]]; (* nothing to do the key path does not exist *)
               buffer=org;
               indices=Riffle[{keys},ConstantArray[2,Length[{keys}]]];
               KeyDropFrom[buffer[[Apply[Sequence,indices]]],last];
               buffer=FixedPoint[DeleteCases[# ,{Null,<||>},-1]&,buffer];
               StanOptions[buffer]
        ];


RemoveStanOption::usage="RemoveStanOption[opt_StanOptions, optionString_String] remove the given option.";

RemoveStanOption[opt_StanOptions, optionString_String]:=removeStanOption[opt,splitOptionString[optionString]];


(* ::Section:: *)
(*Some helpers*)


completeStanOptionWithDataFileName[stanFileName_String, stanOption_StanOptions] :=
        Module[{stanDataFileName},
               (* 
		* Check if there is a data file name in option, 
		* if not, try to create one from scratch 
		*)
               stanDataFileName = GetStanOption[stanOption,"data.file"];
               If[stanDataFileName === $Failed,
                  stanDataFileName = generateStanDataFileName[stanFileName];
               ];
               Assert[CheckFileNameExtensionQ[stanDataFileName, "data.R"]];
               
               SetStanOption[stanOption,"data.file", stanDataFileName]
        ];

completeStanOptionWithOutputFileName[stanFileName_String, stanOption_StanOptions, processId_?IntegerQ] :=
        Module[{stanOutputFileName},
               
               (* 
		* Check if there is a output file name in option, 
		* if not, try to create one from scratch 
		*)
               stanOutputFileName = GetStanOption[stanOption,"output.file"];
               
               If[stanOutputFileName === $Failed,
                  stanOutputFileName = generateStanOutputFileName[stanFileName,processId];
               ];
               Assert[CheckFileNameExtensionQ[stanOutputFileName, "csv"]];
               
               SetStanOption[stanOption,"output.file", stanOutputFileName]
        ];


(* ::Subchapter:: *)
(*Stan Run*)


RunStan::usage="RunStan[stanFileName_String, stanOption_StanOptions, opts : OptionsPattern[]] runs Stan.";

Options[RunStan] = {StanVerbose -> True};

RunStan[stanFileName_String, stanOption_StanOptions, opts : OptionsPattern[]] :=
        Module[{pathExecFileName, mutableOption, command, output, verbose, runprocessResult },
               (* Generate Executable file name (absolute path) 
                *)
               pathExecFileName = generateStanExecFileName[stanFileName];
               If[!FileExistsQ[pathExecFileName], Message[CmdStan::stanExeNotFound, pathExecFileName]; Return[$Failed]];
               
               (* Generate Data file name (absolute path) and add it to stanOption list *)
               mutableOption = completeStanOptionWithDataFileName[pathExecFileName, stanOption];
               If[mutableOption === $Failed, Return[$Failed]];
               
               (* Generat Output file name *)
               mutableOption = completeStanOptionWithOutputFileName[stanFileName, mutableOption, 0]; (* 0 means -> only ONE output (sequential) *)
               
               (* Extract stanOptions and compute! *)
               command = {pathExecFileName};
               command = Join[command,stanOptionToArgumentList[First[mutableOption]]];
               
               verbose = OptionValue[StanVerbose];
               If[verbose, Print["Running: ", StringRiffle[command, " "]]];
               runprocessResult = RunProcess[command];
               If[verbose, Print[runprocessResult["StandardOutput"]]];
               
               If[runprocessResult["ExitCode"] == 0, GetStanOption[mutableOption,"output.file"], Print[runprocessResult["StandardError"]]; $Failed]               
        ];


(* ::Chapter:: *)
(*Import CSV file*)


(* ::Subchapter:: *)
(*Structure*)


StanResult::usage="A structure to store Stan Result";


(* ::Section:: *)
(*Helper for pretty prints of variables*)


makePairNameIndex[varName_String]:=StringSplit[varName,"."] /. {name_String,idx___}:> {name,ToExpression /@ {idx}};


varNameAsString[data_Association]:=
        Module[{tmp},
               tmp=GroupBy[makePairNameIndex /@ Keys[data],First->Last];
               tmp=Map[Max,Map[Transpose,tmp],{2}];
               tmp=Map[First[#]<>" "<>StringRiffle[Last[#],"x"]&,Normal[tmp]];
               tmp=StringRiffle[tmp,", "];
               tmp
        ];

(*varNameAsString[result_StanResult]:=varNameAsString[First[result]["parameter"]];*)


(* ::Subchapter:: *)
(*Import routine*)


ImportStanResult::usage="ImportStanResult[outputCSV_?StringQ] import csv stan output file and return a StanResult structure.";

(* CmdStan writes "nan", "inf" and "-inf", which Import leaves as strings *)
specialValue["nan" | "-nan"] := Indeterminate;
specialValue["inf"] := Infinity;
specialValue["-inf"] := -Infinity;
specialValue[x_] := x;


commentRowQ[row_List] := StringQ[First[row]] && StringStartsQ[First[row], "#"];


ImportStanResult[outputCSV_?StringQ]:=
        Module[{rows,comments,table,header,draws,variationalQ,variationalMean,columns,output},
               If[!CheckFileNameExtensionQ[outputCSV,"csv"],Return[$Failed]];
               If[!FileExistsQ[outputCSV],Message[CmdStan::stanOutputFileNotFound,outputCSV];Return[$Failed];];

               rows=DeleteCases[Import[outputCSV,"CSV"],{}|{""}];
               comments=Select[rows,commentRowQ];
               (* The first non comment row is the header, all the others are draws *)
               table=Select[rows,!commentRowQ[#]&];
               variationalQ=AnyTrue[comments,StringContainsQ[First[#],"method = variational"]&];
               If[Length[table]<If[variationalQ,3,2]||!SameQ@@(Length/@table),
                  Message[CmdStan::stanOutputFileInvalid,outputCSV];Return[$Failed]];
               header=First[table];
               draws=Map[specialValue,Rest[table],{2}];

               (* For variational inference the first row is the mean of the approximation, not a draw *)
               If[variationalQ,
                  variationalMean=First[draws];
                  draws=Rest[draws]];

               columns=Thread[header->Transpose[draws]];
               output=<||>;
               output["filename"]=outputCSV;
               (* Names ending with "__" are reserved by Stan for its own quantities *)
               output["meta"]=Association[Select[columns,StringEndsQ[First[#],"__"]&]];
               output["parameter"]=Association[Select[columns,!StringEndsQ[First[#],"__"]&]];
               output["internal"]=<|"pretty_print_parameter"->varNameAsString[output["parameter"]],
                                    "pretty_print_meta"->varNameAsString[output["meta"]],
                                    "comments"->StringRiffle[StringJoin@@@Map[ToString,comments,{2}],"\n"]|>;
               If[variationalQ,
                  output["internal"]=Append[output["internal"],"variational_mean"->AssociationThread[header,variationalMean]]];

               StanResult[output]
        ];


Format[StanResult[opt_Association]]:="     file: "<>opt["filename"]<>"\n     meta: "<>opt["internal"]["pretty_print_meta"]<>"\nparameter: "<>opt["internal"]["pretty_print_parameter"];


(* ::Subchapter:: *)
(*Get Result*)


(* ::Section:: *)
(*Helper*)


(* ::Text:: *)
(*Given an association try to find the value from the key*)
(*If the key does not exist try to find an array (in the form of key.X.X...)*)
(*If does not exit $Failed*)


createArray[data_Association,varName_String]:=
        Module[{extracted,index,values,dim,array},
               extracted=KeySelect[data,First[StringSplit[#,"."]]==varName&];
               If[extracted==<||>,Print["missing key"];Return[$Failed]];
               If[Keys[extracted]=={varName},Print["is a scalar and not an array"];Return[$Failed]];
               index=GroupBy[makePairNameIndex /@ Keys[extracted],First->Last];
               index=index[varName];
               values=Values[extracted];
               dim=Map[Max,Transpose[index]];
               array=ConstantArray["NA",dim];
               Scan[(array[[Apply[Sequence,Keys[#]]]]=Values[#])&,Thread[index->values]];
               array
        ];


getStanResult[data_Association,varName_String]:=If[KeyExistsQ[data,varName],data[varName],createArray[data,varName]];


(* ::Section:: *)
(*Public*)


GetStanResult::usage=
"GetStanResult[result_StanResult,parameterName_String] returns the parameter from its name"<>
                                                                                           "\nGetStanResult[(f_Function|f_Symbol),result_StanResult,parameterName_String] returns f[parameter] from its name.";
GetStanResult[result_StanResult,parameterName_String] := getStanResult[First[result]["parameter"],parameterName];
GetStanResult[(f_Function|f_Symbol),result_StanResult,parameterName_String] := Map[f,GetStanResult[result,parameterName],{-2}];


GetStanResultMeta::usage=
"GetStanResultMeta[res_StanResult,metaName_String] return meta data form its name."<>
                                                                                   "\nGetStanResultMeta[(f_Function|f_Symbol),result_StanResult,metaName_String] returns the f[meta] form its name.";
GetStanResultMeta[result_StanResult,metaName_String] := getStanResult[First[result]["meta"],metaName];
GetStanResultMeta[(f_Function|f_Symbol),result_StanResult,metaName_String] := Map[f,GetStanResultMeta[result,metaName],{-2}];


(* ::Subsection:: *)
(*Get keys: for arrays only return the "main" key without indices*)


(* ::Subsubsection:: *)
(*Helper*)


stanResultKeys[result_StanResult,key_String]:=Keys[First[result][key]]


stanResultReducedKeys[result_StanResult,key_String]:=DeleteDuplicates[Map[First[StringSplit[#,"."]]&,stanResultKeys[result,key]]];


(* ::Subsubsection:: *)
(*public*)


StanResultKeys::usage="StanResultKeys[result_StanResult] returns the list of parameter names.";
StanResultKeys[result_StanResult]:=stanResultKeys[result,"parameter"];


StanResultMetaKeys::usage="StanResultMetaKeys[result_StanResult] returns the list of meta parameter names.";
StanResultMetaKeys[result_StanResult]:=stanResultKeys[result,"meta"];


StanResultReducedKeys::usage="StanResultReducedKeys[result_StanResult] returns the list of parameter names. Attention for arrays param.X or param.X.X returns only the prefix \"param\"";
StanResultReducedKeys[result_StanResult]:=stanResultReducedKeys[result,"parameter"];


StanResultReducedMetaKeys::usage="StanResultReducedMetaKeys[result_StanResult] returns the list of meta parameter names. Attention for arrays param.X or param.X.X returns only the prefix \"param\"";
StanResultReducedMetaKeys[result_StanResult]:=stanResultReducedKeys[result,"meta"];


(* ::Subsection:: *)
(*With extra function*)


End[]; (* Private *)


Protect @@ Names["CmdStan`*"];

EndPackage[];
