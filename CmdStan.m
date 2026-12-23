(* ::Package:: *)

(* :Title: MathematicaStan, a MMA interface to CmdStan *)
(* :Context: CmdStan` *)
(* :Author: Vincent Picaud *)
(* :Date: 2020 *)
(* :Package Version: 3.1 *)
(* :Mathematica Version: 11+ *)
(* :Keywords: Stan, CmdStan, Bayesian *)


BeginPackage["CmdStan`"];

Unprotect @@ Names["CmdStan`*"];
ClearAll @@ Names["CmdStan`*"];


(* ::Chapter:: *)
(*Public declarations*)


(* ::Subchapter:: *)
(*Messages*)


CmdStan::cmdStanDirectoryNotDefined="CmdStan directory does not exist, use SetCmdStanDirectory[dir] to define it. For example: SetCmdStanDirectory[\"~/GitHub/cmdstan/\"]";
CmdStan::usage="Reserved symbol for error messages";
CmdStan::incorrectFileExtension="Expected \".`1`\", got \".`2`\"";
CmdStan::stanExeNotFound="Stan executable \"`1`\" not found.";
CmdStan::stanOutputFileNotFound="Stan output file \"`1`\" not found.";
CmdStan::stanDataFileNotFound="Stan data file \"`1`\" not found.";
CmdStan::unsupportedData="Cannot export variable \"`1`\": only real numbers and regular arrays of real numbers are supported.";
CmdStan::stanOutputFileInvalid="Stan output file \"`1`\" has no draws or is truncated.";
CmdStan::pathWithSpace="Make does not support spaces in path: \"`1`\".";
CmdStan::compilationFailed="Compilation failed with exit code `1`, see the printed output.";
CmdStan::stanRunFailed="Stan run failed with exit code `1`, see the printed output.";
CmdStan::missingKey="There is no variable \"`1`\" in the Stan result.";
CmdStan::incompatibleChains="The output files do not hold the same variables.";
CmdStan::outputOverwritesInput="The output file \"`1`\" would overwrite the input file of the method.";
CmdStan::invalidMaxProcesses="\"MaxProcesses\" must be Automatic or a positive integer, not `1`.";
CmdStan::notSampling="Summary and diagnostics require the result of HMC sampling.";
CmdStan::toolNotFound="CmdStan tool \"`1`\" not found, run \"make build\" in the CmdStan directory.";
CmdStan::toolFailed="`1` failed with exit code `2`, see the printed output.";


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
PathfinderDefaultOptions;
LaplaceDefaultOptions;
GenerateQuantitiesDefaultOptions;

StanOptionExistsQ;
GetStanOption;
SetStanOption;
RemoveStanOption;


ExportStanData;


RunStan;
RunStanChains;


StanResult;
ImportStanResult;


GetStanResult;
GetStanResultMeta;


StanResultKeys;
StanResultMetaKeys;
StanResultReducedKeys;
StanResultReducedMetaKeys;


StanSummary;
StanDiagnose;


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

PathfinderDefaultOptions::usage="Default options for the Pathfinder variational inference";
LaplaceDefaultOptions::usage="Default options for the Laplace approximation, \"method.mode\" must give the output file of an optimization run with \"method.jacobian\" set to True";
GenerateQuantitiesDefaultOptions::usage="Default options to evaluate the generated quantities, \"method.fitted_params\" must give the output file of a sampling run";

PathfinderDefaultOptions=StanOptions[<|"method"->{"pathfinder",<||>}|>];
LaplaceDefaultOptions=StanOptions[<|"method"->{"laplace",<||>}|>];
GenerateQuantitiesDefaultOptions=StanOptions[<|"method"->{"generate_quantities",<||>}|>];


(* ::Subchapter:: *)
(*Files & Directories*)


$CmdStanConfigurationFile::usage="User configuration file name. Mainly used to store the CmdStan directory.";
$CmdStanConfigurationFile=FileNameJoin[{$UserBaseDirectory,"ApplicationData","CmdStanConfigurationFile.txt"}];


GetCmdStanDirectoryQ[]:=FileExistsQ[$CmdStanConfigurationFile]&&DirectoryQ[Import[$CmdStanConfigurationFile]]


GetCmdStanDirectory::usage="GetCmdStanDirectory[] returns the CmdStan directory";
GetCmdStanDirectory[]:=If[!GetCmdStanDirectoryQ[],Message[CmdStan::cmdStanDirectoryNotDefined];$Failed,Import[$CmdStanConfigurationFile]];
(* Warn as soon as the package is loaded if the directory is not defined *)
GetCmdStanDirectory[];


SetCmdStanDirectory::usage="SetCmdStanDirectory[directory_String] sets the CmdStan directory";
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
removeStanExtension[fileName_String] := StringReplace[fileName, RegularExpression["\\.(data\\.json|data\\.R|data|json|stan|csv|exe|R)$"] -> ""];


(* Returns DirectoryName[stanFileName] or Directory[] if DirectoryName[stanFileName]=="" 
 * One must avoid to have Path="" as FileNameJoin[{"","filename"}] returns /filename which is not we want
 *)
getDirectory[filename_String] := If[DirectoryName[filename]!="",DirectoryName[filename],Assert[Directory[]!=""]; Directory[]];

(* Get directory/filename.ext *)
getDirectoryFileName[filename_String] :=FileNameJoin[{getDirectory[filename], FileNameTake[filename]}];

(* Supports composite extensions, for example /tmp/filename.data.json returns /tmp/filename *)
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
               stanDataFileName = getDirectoryFileNameWithoutExt[stanFileName];
               stanDataFileName = jeffPatterson[stanDataFileName]; (* not sure: to be checked *)
               stanDataFileName = stanDataFileName <> ".data.json";
               stanDataFileName            
        ];

generateStanOutputFileName[stanFileName_String,processId_Integer?NonNegative] :=
        Module[{stanOutputFileName},
               stanOutputFileName = getDirectoryFileNameWithoutExt[stanFileName];
               If[processId>0,
                  stanOutputFileName = stanOutputFileName <> "_" <> ToString[processId]
               ];
               stanOutputFileName = jeffPatterson[stanOutputFileName]; (* not sure: to be checked *)
               stanOutputFileName = stanOutputFileName <> ".csv";
               
               stanOutputFileName          
        ];


(* ::Subchapter:: *)
(*Process failures*)


lastLines[text_String, n_Integer] :=
        With[{lines = StringSplit[text, "\n"]},
             StringRiffle[Take[lines, -Min[n, Length[lines]]], "\n"]];


(* CmdStan explains some failures on the standard output only, for instance a failed
 * initialization: its end is printed if it has not been printed already *)
printFailure[result_Association, verbose_] :=
        (If[!TrueQ[verbose], Print[lastLines[result["StandardOutput"], 20]]];
         Print[result["StandardError"]]);


(* ::Subchapter:: *)
(*Stan code*)


ExportStanCode::usage="ExportStanCode[stanCodeFileName_String, stanCode_String] exports the Stan code and returns the file name WITH its path (Mathematica's Export generally only returns the file name)";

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


CompileStanCode::usage = "CompileStanCode[stanCodeFileName_String,opts] generates the Stan executable (this takes some time). Default option: {StanVerbose -> True}";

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
               
               If[runprocessResult["ExitCode"]==0,
                  stanExecFileName,
                  printFailure[runprocessResult, verbose];
                  Message[CmdStan::compilationFailed, runprocessResult["ExitCode"]];
                  $Failed
               ]
        ];


(* ::Section:: *)
(*Convert data to JSON, as read by CmdStan*)


(* ::Subsection:: *)
(*Numbers*)


realQ[x_] := IntegerQ[x] || x === Infinity || x === -Infinity || x === Indeterminate || (NumericQ[x] && Head[N[x]] === Real);


(* CForm forces the "1.e-7" scientific notation *)
numberToString[n_Integer] := ToString[n];
numberToString[x_] := ToString[CForm[N[x]]];


(* JSON requires a digit after the decimal point: "1." -> "1.0", "1.e-7" -> "1.0e-7".
 * Stan reads the non finite values from strings. *)
numberToJSON[n_Integer] := ToString[n];
numberToJSON[Infinity] := "\"Inf\"";
numberToJSON[-Infinity] := "\"-Inf\"";
numberToJSON[Indeterminate] := "\"NaN\"";
numberToJSON[x_] := StringReplace[numberToString[x], RegularExpression["\\.(?!\\d)"] -> ".0"];


(* ::Subsection:: *)
(*Scalars and arrays*)


(* Arrays are written as nested lists, row by row *)
arrayToJSON[value_List] := "[" <> StringRiffle[arrayToJSON /@ value, ", "] <> "]";
arrayToJSON[value_] := numberToJSON[value];


valueToJSON[value_?realQ] := numberToJSON[value];
valueToJSON[value_?(ArrayQ[#, _, realQ] &)] := arrayToJSON[Normal[value]];
(* Anything else is not supported *)
valueToJSON[_] := $Failed;


dataToJSON[name_String, value_] := With[{json = valueToJSON[value]}, If[json === $Failed, $Failed, "\"" <> name <> "\": " <> json]];
dataToJSON[_, _] := $Failed;


ExportStanData::usage =
"ExportStanData[fileName_String,data_Association] creates a .data.json file from an association <|\"variable_name\"->value...|>. value can be a real number or a regular array of real numbers";

ExportStanData[stanFileName_String,data_Association]:=
        Module[{str,stanOutputFileName,entries,failed},
               (* Convert everything first: nothing is written if a variable is not supported *)
               entries=KeyValueMap[dataToJSON,data];
               failed=Flatten[Position[entries,$Failed,{1},Heads->False]];
               If[failed=!={},Message[CmdStan::unsupportedData,Keys[data][[First[failed]]]];Return[$Failed]];
               (* Add .data.json extension if required *)
               stanOutputFileName=generateStanDataFileName[stanFileName];
               (* Open file and save data *)
               str=OpenWrite[stanOutputFileName];
               If[str===$Failed,Return[$Failed]];
               WriteString[str,"{"<>StringRiffle[entries,",\n "]<>"}\n"];
               Close[str];
               stanOutputFileName
        ];


(* ::Subchapter:: *)
(*Stan option management (Refactoring: simplify and use StanOptions[Association])*)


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
(*Check option (if it exists)*)


(* ::Text:: *)
(*Needs FoldWhile (see https://mathematica.stackexchange.com/questions/19102/foldwhile-and-foldwhilelist )*)


foldWhile[f_,test_,start_,secargs_List]:=
        Module[{last=start},Fold[If[test[##],last=f[##],Return[last,Fold]]&,start,secargs]];


stanOptionExistsQ[StanOptions[opt_Association],{keys__String}]:=
        Module[{status},foldWhile[Last[#1][#2]&,(status=KeyExistsQ[Last[#1],#2])&,{"",opt},{keys}];status]


StanOptionExistsQ::usage="StanOptionExistsQ[opt_StanOptions,optionString_String] checks if the option exists.";
StanOptionExistsQ[opt_StanOptions,optionString_String]:=stanOptionExistsQ[opt,splitOptionString[optionString]];


(* ::Section:: *)
(*Get option*)


getStanOption[StanOptions[opt_Association],{keys__String}]:=
        Module[{status,extracted},
               extracted=foldWhile[Last[#1][#2]&,(status=KeyExistsQ[Last[#1],#2])&,{"",opt},{keys}];
               If[status,extracted,$Failed]
        ];
getStanOptionValue[opt_StanOptions,{keys__String}]:=With[{result=getStanOption[opt,{keys}]},If[result===$Failed,result,First[result]]];


GetStanOption::usage="GetStanOption[opt_StanOptions, optionString_String] returns the Stan option value, or $Failed if the option is not defined.";

GetStanOption[opt_StanOptions, optionString_String]:=getStanOptionValue[opt,splitOptionString[optionString]];


(* ::Section:: *)
(*Set option*)


(* ::Text:: *)
(*Compared to the SO answer, the function nestedMerge[] used by Merge merges the assoc[[All, 2]] associations, and the value is set to the last non Null element (this is the role of nestedMergeHelper[])*)


nestedMerge[assoc : {__Association}] := Merge[assoc, nestedMerge];
nestedMergeHelper[arg_List] := With[{cleaned = Select[arg, Not[# === Null] &]}, If[cleaned == {}, Null, Last[cleaned]]];
nestedMerge[assoc : {{_, __Association} ..}] := {nestedMergeHelper[assoc[[All, 1]]], Merge[assoc[[All, 2]], nestedMerge]};


setStanOption[StanOptions[org_Association], {keys__String}, value_] := Module[{tmp},
                                                                              tmp = {org, Fold[ <|#2 -> If[AssociationQ[#], {Null, #}, #]|> &, {value, <||>}, Reverse@{keys}]};
                                                                              StanOptions[nestedMerge[tmp]]
                                                                       ];


SetStanOption::usage="SetStanOption[opt_StanOptions, optionString_String, value_] adds or overwrites the given Stan option.";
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


RemoveStanOption::usage="RemoveStanOption[opt_StanOptions, optionString_String] removes the given option.";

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
                  (* the methods reading the result of a previous run get a name of their own,
                   * by default they would otherwise overwrite their input *)
                  With[{method = GetStanOption[stanOption,"method"]},
                       stanOutputFileName = generateStanOutputFileName[
                               If[MemberQ[{"laplace","generate_quantities"}, method],
                                  getDirectoryFileNameWithoutExt[stanFileName] <> "_" <> method <> ".stan",
                                  stanFileName],
                               processId]];
               ];
               Assert[CheckFileNameExtensionQ[stanOutputFileName, "csv"]];
               
               SetStanOption[stanOption,"output.file", stanOutputFileName]
        ];


(* ::Subchapter:: *)
(*Stan Run*)


(* Command line of a run, and the output file it writes.
 * Data file: the one given by the option, which must exist, otherwise the default one, only if
 * it exists (a model may have no data) *)
prepareRun[stanFileName_String, stanOption_StanOptions, processId_Integer] :=
        Module[{pathExecFileName, dataFileName, mutableOption},
               (* Generate Executable file name (absolute path) *)
               pathExecFileName = generateStanExecFileName[stanFileName];
               If[!FileExistsQ[pathExecFileName], Message[CmdStan::stanExeNotFound, pathExecFileName]; Return[$Failed]];

               mutableOption = stanOption;
               dataFileName = GetStanOption[stanOption,"data.file"];
               If[dataFileName === $Failed,
                  If[FileExistsQ[generateStanDataFileName[pathExecFileName]],
                     mutableOption = completeStanOptionWithDataFileName[pathExecFileName, stanOption]],
                  If[!FileExistsQ[dataFileName], Message[CmdStan::stanDataFileNotFound, dataFileName]; Return[$Failed]]
               ];

               (* Generate output file name, processId 0 means that there is only one output *)
               mutableOption = completeStanOptionWithOutputFileName[stanFileName, mutableOption, processId];
               With[{outputFileName = GetStanOption[mutableOption,"output.file"]},
                    If[AnyTrue[{"method.mode", "method.fitted_params"},
                               With[{input = GetStanOption[mutableOption, #]},
                                    input =!= $Failed && ExpandFileName[input] === ExpandFileName[outputFileName]] &],
                       Message[CmdStan::outputOverwritesInput, outputFileName]; Return[$Failed, Module]]];

               {Prepend[stanOptionToArgumentList[First[mutableOption]], pathExecFileName],
                GetStanOption[mutableOption,"output.file"]}
        ];


RunStan::usage="RunStan[stanFileName_String, stanOption_StanOptions, opts : OptionsPattern[]] runs Stan.";

Options[RunStan] = {StanVerbose -> True};

RunStan[stanFileName_String, stanOption_StanOptions, opts : OptionsPattern[]] :=
        Module[{run, command, outputFileName, verbose, runprocessResult },
               run = prepareRun[stanFileName, stanOption, 0]; (* 0 means -> only ONE output (sequential) *)
               If[run === $Failed, Return[$Failed]];
               {command, outputFileName} = run;
               
               verbose = OptionValue[StanVerbose];
               If[verbose, Print["Running: ", StringRiffle[command, " "]]];
               runprocessResult = RunProcess[command];
               If[verbose, Print[runprocessResult["StandardOutput"]]];
               
               If[runprocessResult["ExitCode"] == 0,
                  outputFileName,
                  printFailure[runprocessResult, verbose];
                  Message[CmdStan::stanRunFailed, runprocessResult["ExitCode"]];
                  $Failed
               ]
        ];


(* ::Subchapter:: *)
(*Several chains*)


RunStanChains::usage="RunStanChains[stanFileName_String, stanOption_StanOptions, nChains_Integer, opts] runs nChains chains in parallel, with ids 1 to nChains, and returns the list of their output files. The id is appended to the names of the files written by a chain. Default options: {StanVerbose -> True, \"MaxProcesses\" -> Automatic}, \"MaxProcesses\" bounds the number of chains running at the same time, Automatic stands for $ProcessorCount.";

Options[RunStanChains] = {StanVerbose -> True, "MaxProcesses" -> Automatic};


(* "file.ext" -> "file_id.ext" *)
numberedFileName[fileName_String, id_Integer] :=
        With[{extension = FileExtension[fileName], suffix = "_" <> ToString[id]},
             If[extension == "",
                fileName <> suffix,
                StringDrop[fileName, -(StringLength[extension] + 1)] <> suffix <> "." <> extension]
        ];


(* The option of one chain: its own id and its own files. The default output file name is
 * numbered later, from the one of the model. *)
chainOption[stanOption_StanOptions, id_Integer] :=
        Fold[Function[{opt, key},
                      With[{fileName = GetStanOption[opt, key]},
                           If[fileName === $Failed, opt, SetStanOption[opt, key, numberedFileName[fileName, id]]]]],
             SetStanOption[
                     If[GetStanOption[stanOption, "output.profile_file"] === $Failed,
                        (* the default name of CmdStan, numbered below *)
                        SetStanOption[stanOption, "output.profile_file", "profile.csv"],
                        stanOption],
                     "id", id],
             {"output.file", "output.diagnostic_file", "output.profile_file"}];


(* The pipes must be emptied while the processes run, otherwise a talkative process blocks *)
readAvailable[process_, stream_String] :=
        With[{text = ReadString[ProcessConnection[process, stream], EndOfBuffer]},
             If[StringQ[text], text, ""]
        ];


(* Runs the commands, at most maxProcesses of them at the same time *)
runProcesses[commands_List, maxProcesses_Integer?Positive] :=
        Module[{processes, output, error, drain, next, running, finished},
               processes = output = error = ConstantArray["", Length[commands]];
               drain[i_] := (output[[i]] = output[[i]] <> readAvailable[processes[[i]], "StandardOutput"];
                             error[[i]] = error[[i]] <> readAvailable[processes[[i]], "StandardError"]);
               next = 1;
               running = {};
               While[next <= Length[commands] || running =!= {},
                     While[next <= Length[commands] && Length[running] < maxProcesses,
                           processes[[next]] = StartProcess[commands[[next]]];
                           AppendTo[running, next];
                           next++];
                     (* status first, so that nothing written by a finished process is left in its pipes *)
                     finished = Select[running, ProcessStatus[processes[[#]]] =!= "Running" &];
                     Scan[drain, running];
                     running = Complement[running, finished];
                     Pause[0.05]
               ];
               Table[<|"ExitCode" -> ProcessInformation[processes[[i]], "ExitCode"],
                       "StandardOutput" -> output[[i]],
                       "StandardError" -> error[[i]]|>,
                     {i, Length[commands]}]
        ];


RunStanChains[stanFileName_String, stanOption_StanOptions, nChains_Integer?Positive, opts : OptionsPattern[]] :=
        Module[{runs, commands, results, verbose, maxProcesses, failed},
               maxProcesses = OptionValue["MaxProcesses"] /. Automatic -> $ProcessorCount;
               If[!MatchQ[maxProcesses, _Integer?Positive],
                  Message[CmdStan::invalidMaxProcesses, maxProcesses]; Return[$Failed]];
               runs = Table[prepareRun[stanFileName, chainOption[stanOption, id], id], {id, nChains}];
               If[MemberQ[runs, $Failed], Return[$Failed]];
               commands = runs[[All, 1]];

               verbose = OptionValue[StanVerbose];
               If[verbose, Scan[Print["Running: ", StringRiffle[#, " "]] &, commands]];
               results = runProcesses[commands, maxProcesses];
               If[verbose, Scan[Print[#["StandardOutput"]] &, results]];

               failed = Select[results, #["ExitCode"] =!= 0 &];
               If[failed === {},
                  runs[[All, 2]],
                  printFailure[First[failed], verbose];
                  Message[CmdStan::stanRunFailed, First[failed]["ExitCode"]];
                  $Failed
               ]
        ];


(* ::Chapter:: *)
(*Import CSV file*)


(* ::Subchapter:: *)
(*Structure*)


StanResult::usage="A structure to store Stan Result";


(* ::Section:: *)
(*Helper for pretty printing of variables*)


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


ImportStanResult::usage="ImportStanResult[outputCSV_?StringQ] imports a Stan CSV output file and returns a StanResult structure. ImportStanResult[{outputCSV1, outputCSV2, ...}] gathers several chains, their draws are concatenated. Warmup iterations (save_warmup option) are not part of the draws; they are stored in result[[1]][\"internal\"][\"warmup\"].";

(* CmdStan writes "nan", "inf" and "-inf", which Import leaves as strings *)
specialValue["nan" | "-nan"] := Indeterminate;
specialValue["inf"] := Infinity;
specialValue["-inf"] := -Infinity;
specialValue[x_] := x;


commentRowQ[row_List] := StringQ[First[row]] && StringStartsQ[First[row], "#"];


(* The values of the rows, given as strings. ReadList is much faster than Import, which is only
 * used for the rows it cannot read, the ones with "nan" or "inf" *)
readRows[lines_List] :=
        Module[{stream, rows},
               stream = StringToStream[StringRiffle[StringReplace[lines, "," -> " "], "\n"]];
               rows = Quiet[ReadList[stream, Number, RecordLists -> True]];
               Close[stream];
               (* one value per field: an empty or unreadable field must not go unnoticed *)
               If[MatrixQ[rows, NumberQ] && Length[rows] == Length[lines] &&
                  (StringCount[lines, ","] + 1) === ConstantArray[Length[First[rows]], Length[lines]],
                  rows,
                  Map[specialValue, ImportString[StringRiffle[lines, "\n"], "CSV"], {2}]]
        ];


(* The comment lines, the header and the values of an output file *)
readStanFile[fileName_String] :=
        Module[{text, lines, table},
               text = ReadString[fileName];
               lines = If[StringQ[text], DeleteCases[StringSplit[StringReplace[text, "\r" -> ""], "\n"], ""], {}];
               table = Select[lines, !StringStartsQ[#, "#"] &];
               {Select[lines, StringStartsQ[#, "#"] &],
                If[table === {}, {}, StringTrim[StringSplit[First[table], ","], WhitespaceCharacter | "\""]],
                If[Length[table] < 2, {}, readRows[Rest[table]]]}
        ];


(* Value of an option as written by CmdStan in the header comments, "#   name = value (Default)" *)
commentOption[comments_List, name_String, default_String] :=
        Module[{found},
               found = Flatten[StringCases[comments,
                                           RegularExpression["^#\\s*" <> name <> " = (\\S+)"] -> "$1"]];
               If[found === {}, default, First[found]]
        ];


(* Number of rows used by the saved warmup iterations, 0 if they are not saved *)
warmupRowCount[comments_List] :=
        If[MemberQ[{"true", "1"}, commentOption[comments, "save_warmup", "false"]],
           Ceiling[ToExpression[commentOption[comments, "num_warmup", "1000"]] /
                   ToExpression[commentOption[comments, "thin", "1"]]],
           0
        ];


ImportStanResult[outputCSV_?StringQ]:=
        Module[{comments,header,draws,variationalQ,variationalMean,warmupCount,warmup,columns,output},
               If[!CheckFileNameExtensionQ[outputCSV,"csv"],Return[$Failed]];
               If[!FileExistsQ[outputCSV],Message[CmdStan::stanOutputFileNotFound,outputCSV];Return[$Failed];];

               (* The first non comment row is the header, all the others are draws *)
               {comments,header,draws}=readStanFile[outputCSV];
               variationalQ=AnyTrue[comments,StringContainsQ[#,"method = variational"]&];
               If[Length[draws]<If[variationalQ,2,1]||AnyTrue[draws,Length[#]=!=Length[header]&],
                  Message[CmdStan::stanOutputFileInvalid,outputCSV];Return[$Failed]];

               (* For variational inference the first row is the mean of the approximation, not a draw *)
               If[variationalQ,
                  variationalMean=First[draws];
                  draws=Rest[draws]];

               (* Warmup iterations are not draws from the posterior distribution *)
               warmupCount=warmupRowCount[comments];
               If[warmupCount>0,
                  If[Length[draws]<=warmupCount,
                     Message[CmdStan::stanOutputFileInvalid,outputCSV];Return[$Failed]];
                  warmup=Take[draws,warmupCount];
                  draws=Drop[draws,warmupCount]];

               columns=Thread[header->Transpose[draws]];
               output=<||>;
               output["filename"]=outputCSV;
               (* Names ending with "__" are reserved by Stan for its own quantities *)
               output["meta"]=Association[Select[columns,StringEndsQ[First[#],"__"]&]];
               output["parameter"]=Association[Select[columns,!StringEndsQ[First[#],"__"]&]];
               output["internal"]=<|"pretty_print_parameter"->varNameAsString[output["parameter"]],
                                    "pretty_print_meta"->varNameAsString[output["meta"]],
                                    "comments"->StringRiffle[comments,"\n"]|>;
               If[variationalQ,
                  output["internal"]=Append[output["internal"],"variational_mean"->AssociationThread[header,variationalMean]]];
               If[warmupCount>0,
                  output["internal"]=Append[output["internal"],"warmup"->AssociationThread[header,Transpose[warmup]]]];

               StanResult[output]
        ];


(* Several chains: their draws are concatenated, what is specific to a chain is kept in
 * "internal"->"chain_internals" *)
ImportStanResult[outputCSVs : {__String}] :=
        Module[{results, data, first, join, internal},
               results = ImportStanResult /@ outputCSVs;
               If[!MatchQ[results, {__StanResult}], Return[$Failed]];
               data = First /@ results;
               first = First[data];
               If[!SameQ @@ (Keys[#["parameter"]] & /@ data) || !SameQ @@ (Keys[#["meta"]] & /@ data),
                  Message[CmdStan::incompatibleChains]; Return[$Failed]];
               join[key_String] := AssociationMap[Function[name, Join @@ (#[key][name] & /@ data)], Keys[first[key]]];
               internal = <|"pretty_print_parameter" -> first["internal"]["pretty_print_parameter"],
                            "pretty_print_meta" -> first["internal"]["pretty_print_meta"],
                            "comments" -> first["internal"]["comments"],
                            "filenames" -> outputCSVs,
                            "chain_internals" -> (#["internal"] & /@ data)|>;
               StanResult[<|"filename" -> StringRiffle[outputCSVs, ", "],
                            "meta" -> join["meta"],
                            "parameter" -> join["parameter"],
                            "internal" -> internal|>]
        ];


Format[StanResult[opt_Association]]:="     file: "<>opt["filename"]<>"\n     meta: "<>opt["internal"]["pretty_print_meta"]<>"\nparameter: "<>opt["internal"]["pretty_print_parameter"];


(* ::Subchapter:: *)
(*Get Result*)


(* ::Section:: *)
(*Helper*)


(* ::Text:: *)
(*Given an association, try to find the value from the key*)
(*If the key does not exist, try to find an array (in the form of key.X.X...)*)
(*If it does not exist, return $Failed*)


createArray[data_Association,varName_String]:=
        Module[{extracted,index,values,dim,array},
               extracted=KeySelect[data,First[StringSplit[#,"."]]==varName&];
               If[extracted==<||>,Message[CmdStan::missingKey,varName];Return[$Failed]];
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
"GetStanResultMeta[res_StanResult,metaName_String] returns the metadata from its name."<>
                                                                                   "\nGetStanResultMeta[(f_Function|f_Symbol),result_StanResult,metaName_String] returns f[meta] from its name.";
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


StanResultReducedKeys::usage="StanResultReducedKeys[result_StanResult] returns the list of parameter names. Note: for arrays param.X or param.X.X, returns only the prefix \"param\"";
StanResultReducedKeys[result_StanResult]:=stanResultReducedKeys[result,"parameter"];


StanResultReducedMetaKeys::usage="StanResultReducedMetaKeys[result_StanResult] returns the list of meta parameter names. Note: for arrays param.X or param.X.X, returns only the prefix \"param\"";
StanResultReducedMetaKeys[result_StanResult]:=stanResultReducedKeys[result,"meta"];


(* ::Subsection:: *)
(*With extra function*)


(* ::Chapter:: *)
(*Summary and diagnostics*)


(* ::Text:: *)
(*The statistics are the ones of CmdStan: its stansummary and diagnose tools read the output files of the result.*)


(* Runs a CmdStan tool on the output files of a sampling result *)
runCmdStanTool[tool_String, arguments_List, result_StanResult] :=
        Module[{cmdStanDirectory, path, files, missing, process},
               If[!KeyExistsQ[First[result]["meta"], "divergent__"], Message[CmdStan::notSampling]; Return[$Failed]];
               files = Lookup[First[result]["internal"], "filenames", {First[result]["filename"]}];
               missing = Select[files, !FileExistsQ[#] &];
               If[missing =!= {}, Message[CmdStan::stanOutputFileNotFound, First[missing]]; Return[$Failed]];
               cmdStanDirectory = GetCmdStanDirectory[];
               If[cmdStanDirectory === $Failed, Return[$Failed]];
               path = FileNameJoin[{ExpandFileName[cmdStanDirectory], "bin",
                                    tool <> If[$OperatingSystem == "Windows", ".exe", ""]}];
               If[!FileExistsQ[path], Message[CmdStan::toolNotFound, path]; Return[$Failed]];
               process = RunProcess[Join[{path}, arguments, files]];
               If[process["ExitCode"] =!= 0,
                  Print[process["StandardOutput"]];
                  Print[process["StandardError"]];
                  Message[CmdStan::toolFailed, tool, process["ExitCode"]];
                  Return[$Failed]];
               process["StandardOutput"]
        ];


(* stansummary writes "theta[1,2]" for the variable named "theta.1.2" in the output files *)
summaryName[name_String] := StringReplace[name, {"[" -> ".", "," -> ".", "]" -> ""}];


StanSummary::usage="StanSummary[result_StanResult] runs the CmdStan stansummary tool on the output files of a sampling result and returns, for each variable, an association with its columns (Mean, StdDev, R_hat, ...; they depend on the CmdStan version). Use Dataset[StanSummary[result]] to get a table.";

StanSummary[result_StanResult] :=
        Module[{csvFileName, output, rows, header},
               csvFileName = FileNameJoin[{$TemporaryDirectory, "stansummary_" <> CreateUUID[] <> ".csv"}];
               output = runCmdStanTool["stansummary", {"--sig_figs=10", "--csv_filename=" <> csvFileName}, result];
               If[output === $Failed, Return[$Failed]];
               rows = Select[DeleteCases[Import[csvFileName, "CSV"], {} | {""}], !commentRowQ[#] &];
               DeleteFile[csvFileName];
               header = Rest[First[rows]];
               Association[Map[summaryName[First[#]] -> AssociationThread[header, specialValue /@ Rest[#]] &, Rest[rows]]]
        ];


StanDiagnose::usage="StanDiagnose[result_StanResult, opts] runs the CmdStan diagnose tool on the output files of a sampling result and returns its report. Default option: {StanVerbose -> True}, which also prints it.";

Options[StanDiagnose] = {StanVerbose -> True};

StanDiagnose[result_StanResult, opts : OptionsPattern[]] :=
        Module[{report},
               report = runCmdStanTool["diagnose", {}, result];
               If[report =!= $Failed && OptionValue[StanVerbose], Print[report]];
               report
        ];


End[]; (* Private *)


Protect @@ Names["CmdStan`*"];

EndPackage[];
