#!/usr/bin/env wolframscript
(* Builds CmdStan-<version>.paclet next to this script. Install it with PacletInstall[file] *)
Needs["PacletManager`"];
(* wolframscript -file leaves $InputFileName empty *)
here=Which[$InputFileName!="",DirectoryName[$InputFileName],
	$Notebooks,NotebookDirectory[],
	True,DirectoryName[ExpandFileName[First[$ScriptCommandLine]]]];
build=CreateDirectory[FileNameJoin[{$TemporaryDirectory,"CmdStanPaclet-"<>CreateUUID[],"CmdStan"}],CreateIntermediateDirectories->True];
CopyFile[FileNameJoin[{here,"..","CmdStan.m"}],FileNameJoin[{build,"CmdStan.m"}]];
CopyFile[FileNameJoin[{here,"..","LICENSE"}],FileNameJoin[{build,"LICENSE"}]];
CopyFile[FileNameJoin[{here,"PacletInfo.m"}],FileNameJoin[{build,"PacletInfo.m"}]];
paclet=PackPaclet[build,here];
DeleteDirectory[DirectoryName[build],DeleteContents->True];
Print[paclet];
