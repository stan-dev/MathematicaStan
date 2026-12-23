(* ::Package:: *)

(* The tests use the CmdStan.m of this repository, not an installed one *)
(* wolframscript -file leaves $InputFileName empty *)
testSourceDir=Which[$InputFileName!="",DirectoryName[$InputFileName],
	$Notebooks,NotebookDirectory[],
	True,DirectoryName[ExpandFileName[First[$ScriptCommandLine]]]];
packageFile=FileNameJoin[{testSourceDir,"..","CmdStan.m"}];

(* Every file is written into a directory of its own *)
testDir=FileNameJoin[{$TemporaryDirectory,"MathematicaStanTests"<>ToString[$ProcessID]}];
If[!DirectoryQ[testDir],CreateDirectory[testDir]];
SetDirectory[testDir];


allTests={};

doTest[f_,output_]:=Block[{testResult},
testResult=VerificationTest[f,output];
AppendTo[allTests,testResult];

If[testResult["Outcome"]=="Success",
	
	Print["OK: ",f],
	
	Print[Style["FAILURE",40,Bold,Red]];
	Print["Result  : ",f];
	Print["Expected: ",output];
	];

Return[f];
]; 


(* ::Chapter:: *)
(*Tests*)


On[Assert]
testPath[name_]:=FileNameJoin[{testDir,name}];
exePath[name_]:=testPath[name<>If[$OperatingSystem=="Windows",".exe",""]];
Get[packageFile]
?"CmdStan`*"


doTest[FileExistsQ@$CmdStanConfigurationFile,True];


doTest[CmdStan`Private`generateStanExecFileName[testPath["bernoulli"]], exePath["bernoulli"]]; 

doTest[CmdStan`Private`generateStanDataFileName[testPath["bernoulli.stan"]],testPath["bernoulli.data.json"]];
doTest[CmdStan`Private`generateStanOutputFileName[testPath["bernoulli.stan"],0], testPath["bernoulli.csv"]];
doTest[CmdStan`Private`generateStanOutputFileName[testPath["bernoulli.stan"],1], testPath["bernoulli_1.csv"]];


doTest[CmdStan`Private`CheckFileNameExtensionQ[testPath["bernoulli.data.json"],"data.json"],True];
doTest[CmdStan`Private`CheckFileNameExtensionQ[testPath["bernoulli.data"],"data"],True];
doTest[CmdStan`Private`CheckFileNameExtensionQ[testPath["bernoulli"],""],True]


OptimizeDefaultOptions


doTest[opt=CmdStan`Private`completeStanOptionWithDataFileName[testPath["bernoulli.stan"],OptimizeDefaultOptions],StanOptions[ <|"method"->{"optimize",<||>},"data"->{Null,<|"file"->{testPath["bernoulli.data.json"],<||>}|>}|>]];
doTest[GetStanOption[opt,"data.file"],testPath["bernoulli.data.json"]];
doTest[opt=CmdStan`Private`completeStanOptionWithOutputFileName[testPath["bernoulli.stan"],OptimizeDefaultOptions,0],StanOptions[ <|"method"->{"optimize",<||>},"output"->{Null,<|"file"->{testPath["bernoulli.csv"],<||>}|>}|>]];
doTest[GetStanOption[opt,"output.file"],testPath["bernoulli.csv"]];
doTest[opt=CmdStan`Private`completeStanOptionWithOutputFileName[testPath["bernoulli.stan"],OptimizeDefaultOptions,3],StanOptions[ <|"method"->{"optimize",<||>},"output"->{Null,<|"file"->{testPath["bernoulli_3.csv"],<||>}|>}|>]];
doTest[GetStanOption[opt,"output.file"],testPath["bernoulli_3.csv"]];


(* ::Subchapter:: *)
(*Create stan code*)


stanCode="data { 
  int<lower=0> N; 
  array[N] int<lower=0, upper=1> y; 
} 
parameters {
  real<lower=0,upper=1> theta;
} 
model {
  theta ~ beta(1,1);
  for (n in 1:N) 
    y[n] ~ bernoulli(theta);
}";

doTest[ExportStanCode["bernoulli.st an",stanCode],$Failed];
doTest[stanCodeFileName=ExportStanCode["bernoulli.stan",stanCode], testPath["bernoulli.stan"]];


(* ::Subchapter:: *)
(*Compile Stan code*)




stanCodeFileName


?CompileStanCode


doTest[CompileStanCode[stanCodeFileName,StanVerbose->False],exePath["bernoulli"]];
doTest[CompileStanCode[stanCodeFileName,StanVerbose->True],exePath["bernoulli"]];


(* ::Subchapter:: *)
(*StanOptions*)




?GetStanOption


doTest[opt=SetStanOption[VariationalDefaultOptions,"method.optimize.iter", 2016],StanOptions[<|"method"->{"variational",<|"optimize"->{Null,<|"iter"->{2016,<||>}|>}|>}|>]];
doTest[RemoveStanOption[opt,"method.optimize.iter"],StanOptions[<|"method"->{"variational",<||>}|>]];


(* ::Subchapter:: *)
(*Export data for Bernoulli*)


n=1000;
data=Table[Random[BernoulliDistribution[0.2019]],n];
doTest[ExportStanData[stanCodeFileName,<|"N"->n,"y"->data|>],testPath["bernoulli.data.json"]];


(* ::Subchapter:: *)
(*RunStan*)




?RunStan


doTest[RunStan[stanCodeFileName,SampleDefaultOptions,StanVerbose->False],testPath["bernoulli.csv"]];


doTest[RunStan[stanCodeFileName,VariationalDefaultOptions,StanVerbose->False],testPath["bernoulli.csv"]];


doTest[outputOptimize=RunStan[stanCodeFileName,OptimizeDefaultOptions],testPath["bernoulli.csv"]];


(* ::Subchapter:: *)
(*Test import result*)




res=ImportStanResult[outputOptimize]
doTest[res // First // Keys,{"filename","meta","parameter","internal"}];


doTest[MatchQ[GetStanResult[res,"theta"],{_Real}],True]


GetStanResult[res,"theta"]


doTest[GetStanResultMeta[res,"lp_"],$Failed];
doTest[MatchQ[GetStanResultMeta[res,"lp__"],{_Real}],True];


(* ::Subchapter:: *)
(*More tests with mixture (to test Matrix import instead of scalar)*)


stanCode="data {
  int<lower=0> N;  // number of data points
  int<lower=1> D;  // number of dimensions
  int<lower=1> K;  // number of clusters
  array[N] vector[D] y;  // observations
}
transformed data {
  real<upper=0> neg_log_K;
  neg_log_K = -log(K);
}
parameters {
  array[K] vector[D] mu; // cluster means
}
transformed parameters {
  array[N,K] real<upper=0> soft_z; // log unnormalized cluster assigns
  for (n in 1:N)
    for (k in 1:K)
      soft_z[n,k] = neg_log_K - 0.5 * dot_self(mu[k] - y[n]);
}
model {
  for (k in 1:K)
    mu[k] ~ normal(0,1);  // prior
  for (n in 1:N)
    target += log_sum_exp(soft_z[n]); // likelihood
}";
stanCodeFileName=ExportStanCode["soft-k-means.stan",stanCode]
stanExeFileName=CompileStanCode[stanCodeFileName,StanVerbose->False]


(* ::Section:: *)
(*Create some fake data*)


y=Partition[{0.201299862948504, -0.201547030912402, -0.307722736221928, 
-0.113909121429762, -0.317385076246514, 0.486887253813445, 0.216396070510692, 
-0.522504962507574, 0.0999884487329546, -0.374560249344118, 1.25230228963982, 
1.32117236839097, -1.78912278548354, -1.12320907618655, 0.298757334386702, 
-0.643018973086524, -0.970193822958063, 1.8359248505943, -1.08397171023892, 
-0.681463669080701, 1.37841166199148, 0.250145455841524, 1.55188888550783, 
-0.94837059139759, -0.0785677710615314, 0.630262017843849, 0.0177509756762819, 
0.0587175513653272, 1.5253088832499, 2.02971210407677, 1.48153547159389, 
1.32561539997964, 1.61868319591135, 2.57511950976033, 1.90533033463626, 
-0.0392859071131051, 0.982223977047954, 0.224932037330876, 3.96756623395838, 
0.56961898141743, 1.19038971367083, 1.46030520624806, -0.988041068794612, 
-0.13710499660733, -0.516173823435649, 1.73514001999303, 1.42450213310636, 
2.42588178197086, 1.36078286104211, 2.00757973002483, 2.38142457257356, 
1.9219710523873, 2.08190781987337, 0.385829858429519, 1.26125524130875, 
-0.133405525984022, 1.38778980737774, 1.08058596458552, 0.574498349889681, 
3.32234174024842, 0.0497299209801201, 2.9224726963958, 1.77478377276629, 
1.86667338790026, 0.926994133015224, 2.88792811797693, 0.77455586366817, 
-0.113502944729109, 3.03022684464381, 2.41360211089075, -0.286314710512999, 
0.33626664500527, -0.949983239516864, 0.601482350292746, 0.731212313372704, 
-0.203496038340392, -0.11075627749627, 0.449160875122631, -2.01370769271222, 
-1.87291161344744, -1.17886113657795, -1.4965120578889, -0.161628522682308, 
-0.274340276559541, -0.865522537953758, -0.415682006424134, 1.74089559055984, 
-1.73086729463254, 0.959102863168718, -1.82543152975414, -1.73311360385246 },8];
Dimensions[y]
toExport=<|"N"->Length[y],"D"->Last[Dimensions[y]],"K"->5,"y"->y|>;


ExportStanData[stanExeFileName,toExport]


(* ::Subsection:: *)
(*Test optimize*)




doTest[stanOutputFilename=RunStan[stanCodeFileName,OptimizeDefaultOptions,StanVerbose->False],testPath["soft-k-means.csv"]];


result=ImportStanResult[stanOutputFilename]
doTest[Dimensions[GetStanResult[result,"mu"]],{toExport["K"],Last[Dimensions[y]],1}]


doTest[StanResultKeys[result],{"mu.1.1","mu.2.1","mu.3.1","mu.4.1","mu.5.1","mu.1.2","mu.2.2","mu.3.2","mu.4.2","mu.5.2","mu.1.3","mu.2.3","mu.3.3","mu.4.3","mu.5.3","mu.1.4","mu.2.4","mu.3.4","mu.4.4","mu.5.4","mu.1.5","mu.2.5","mu.3.5","mu.4.5","mu.5.5","mu.1.6","mu.2.6","mu.3.6","mu.4.6","mu.5.6","mu.1.7","mu.2.7","mu.3.7","mu.4.7","mu.5.7","mu.1.8","mu.2.8","mu.3.8","mu.4.8","mu.5.8","soft_z.1.1","soft_z.2.1","soft_z.3.1","soft_z.4.1","soft_z.5.1","soft_z.6.1","soft_z.7.1","soft_z.8.1","soft_z.9.1","soft_z.10.1","soft_z.11.1","soft_z.1.2","soft_z.2.2","soft_z.3.2","soft_z.4.2","soft_z.5.2","soft_z.6.2","soft_z.7.2","soft_z.8.2","soft_z.9.2","soft_z.10.2","soft_z.11.2","soft_z.1.3","soft_z.2.3","soft_z.3.3","soft_z.4.3","soft_z.5.3","soft_z.6.3","soft_z.7.3","soft_z.8.3","soft_z.9.3","soft_z.10.3","soft_z.11.3","soft_z.1.4","soft_z.2.4","soft_z.3.4","soft_z.4.4","soft_z.5.4","soft_z.6.4","soft_z.7.4","soft_z.8.4","soft_z.9.4","soft_z.10.4","soft_z.11.4","soft_z.1.5","soft_z.2.5","soft_z.3.5","soft_z.4.5","soft_z.5.5","soft_z.6.5","soft_z.7.5","soft_z.8.5","soft_z.9.5","soft_z.10.5","soft_z.11.5"}];
doTest[StanResultReducedKeys[result],{"mu","soft_z"}]


doTest[StanResultMetaKeys[result],{"lp__"}];
doTest[StanResultReducedMetaKeys[result],{"lp__"}]


(* ::Subsection:: *)
(*Test variational*)


doTest[stanOutputFilename=RunStan[stanCodeFileName,VariationalDefaultOptions,StanVerbose->False],testPath["soft-k-means.csv"]];


result=ImportStanResult[stanOutputFilename]
doTest[Dimensions[GetStanResult[result,"mu"]],{toExport["K"],Last[Dimensions[y]],1000}]


(* ::Chapter:: *)
(*Non regression tests*)


(* ::Subchapter:: *)
(*CmdStan directory: a new value is used at once (the user configuration is left untouched)*)


Block[{CmdStan`$CmdStanConfigurationFile=testPath["config.txt"]},
	SetCmdStanDirectory[testDir];
	doTest[GetCmdStanDirectory[],testDir]];


(* ::Subchapter:: *)
(*Import of CSV files*)


importText[name_,text_]:=(Export[testPath[name],text,"Text"];ImportStanResult[testPath[name]]);

(* lp__ without decimal point must not drop the draw *)
res=importText["int.csv","# c\nlp__,theta\n# adapt\n-1.5,1\n-2,2\n-3.5,3\n0,4\n"];
doTest[GetStanResult[res,"theta"],{1,2,3,4}];

res=importText["special.csv","# c\nlp__,a\n-inf,nan\n2,inf\n"];
doTest[GetStanResult[res,"a"],{Indeterminate,Infinity}];
doTest[GetStanResultMeta[res,"lp__"],{-Infinity,2}];

res=importText["vb.csv","# method = variational\nlp__,theta\n# adapt\n0,100\n0,1\n0,3\n"];
doTest[GetStanResult[res,"theta"],{1,3}];
doTest[First[res]["internal"]["variational_mean"]["theta"],100];

res=importText["underscore.csv","# c\nlp__,x_,y\n1,2,3\n"];
doTest[StanResultKeys[res],{"x_","y"}];

doTest[importText["empty.csv","# c\nlp__,a\n"],$Failed];
doTest[importText["truncated.csv","# c\nlp__,a\n1,2\n3\n"],$Failed];


(* ::Subchapter:: *)
(*Data export*)


exported[value_]:=(ExportStanData[testPath["data"],<|"v"->value|>];Import[testPath["data.data.json"],"Text"]);

doTest[exported[1.*^-7],"{\"v\": 1.0e-7}"];
doTest[exported[2.5*^7],"{\"v\": 2.5e7}"];
doTest[exported[2.],"{\"v\": 2.0}"];
doTest[exported[1/4],"{\"v\": 0.25}"];
doTest[exported[-3],"{\"v\": -3}"];
doTest[exported[{Infinity,-Infinity,Indeterminate}],"{\"v\": [\"Inf\", \"-Inf\", \"NaN\"]}"];
doTest[exported[{}],"{\"v\": []}"];
doTest[exported[{{},{}}],"{\"v\": [[], []]}"];
doTest[exported[{{1,2},{3,4}}],"{\"v\": [[1, 2], [3, 4]]}"];
doTest[exported[Table[100 i+10 j+k,{i,2},{j,2},{k,2}]],"{\"v\": [[[111, 112], [121, 122]], [[211, 212], [221, 222]]]}"];

ExportStanData[testPath["data"],<|"a"->1,"b"->{2.5}|>];
doTest[Import[testPath["data.data.json"],"Text"],"{\"a\": 1,\n \"b\": [2.5]}"];
doTest[CmdStan`Private`generateStanDataFileName[testPath["old.data.R"]],testPath["old.data.json"]];

DeleteFile[testPath["data.data.json"]];
Scan[doTest[ExportStanData[testPath["data"],<|"v"->#|>],$Failed]&,{True,"a",I,{{1,2},{3}},<|"a"->1|>,x}];
doTest[FileExistsQ[testPath["data.data.json"]],False];


(* ::Subchapter:: *)
(*Options*)


doTest[StanOptionExistsQ[SampleDefaultOptions,"method"],True];
doTest[StanOptionExistsQ[SampleDefaultOptions,"foo.bar"],False];
doTest[RemoveStanOption[SampleDefaultOptions,"foo.bar.baz"],SampleDefaultOptions];

arguments[opt_]:=CmdStan`Private`stanOptionToArgumentList[First[opt]];
doTest[arguments[SetStanOption[OptimizeDefaultOptions,"method.tol_obj",1.*^-12]],{"method=optimize","tol_obj=1.e-12"}];
doTest[arguments[SetStanOption[OptimizeDefaultOptions,"method.save_iterations",True]],{"method=optimize","save_iterations=1"}];
doTest[arguments[SetStanOption[SetStanOption[SampleDefaultOptions,"random.seed",1],"adapt.delta",0.9]],{"method=sample","adapt","delta=0.9","random","seed=1"}];


(* ::Subchapter:: *)
(*File names*)


doTest[CmdStan`Private`generateStanExecFileName[testPath["model.v2.stan"]],exePath["model.v2"]];
doTest[CmdStan`Private`generateStanDataFileName[testPath["model.v2"]],testPath["model.v2.data.json"]];

code="parameters { real x; } model { x ~ normal(0,1); } // \[EAcute]";
ExportStanCode["dotted.v2.stan",code];
date=AbsoluteTime[FileDate[testPath["dotted.v2.stan"]]];
Pause[2];
ExportStanCode["dotted.v2.stan",code];
(* unchanged code, even with non ASCII characters: the file is not written again *)
doTest[AbsoluteTime[FileDate[testPath["dotted.v2.stan"]]],date];


(* ::Subchapter:: *)
(*Run*)


doTest[RunStan[testPath["nothing.stan"],SampleDefaultOptions,StanVerbose->False],$Failed];
doTest[CompileStanCode[testPath["with space.stan"],StanVerbose->False],$Failed];

doTest[CompileStanCode[testPath["dotted.v2.stan"],StanVerbose->False],exePath["dotted.v2"]];
(* option order of the README, a random seed being already defined *)
opt=SetStanOption[SetStanOption[SampleDefaultOptions,"random.seed",1],"adapt.num_samples",20];
opt=SetStanOption[opt,"output.file",testPath["out with space.csv"]];
(* the model has no data, but CmdStan needs the data file to exist *)
ExportStanData[testPath["data"],<|"v"->1|>];
doTest[RunStan[testPath["dotted.v2.stan"],SetStanOption[opt,"data.file",testPath["data.data.json"]],StanVerbose->False],testPath["out with space.csv"]];
doTest[Length[GetStanResult[ImportStanResult[testPath["out with space.csv"]],"x"]],20];


(* ::Subchapter:: *)
(*Data as received by CmdStan: index order of matrices and arrays*)


code="data { matrix[2,3] m; array[2,2,2] int a; real s; }
parameters { real x; }
model { x ~ normal(0,1); }
generated quantities { real m23 = m[2,3]; real m12 = m[1,2]; int a211 = a[2,1,1]; int a112 = a[1,1,2]; real t = s * 1e7; }";
ExportStanCode[testPath["order.stan"],code];
CompileStanCode[testPath["order.stan"],StanVerbose->False];
ExportStanData[testPath["order"],<|"m"->{{1,2,3},{4,5,6}},"a"->Table[100 i+10 j+k,{i,2},{j,2},{k,2}],"s"->1.*^-7|>];
opt=SetStanOption[SetStanOption[SampleDefaultOptions,"method.num_samples",1],"method.num_warmup",100];
res=ImportStanResult[RunStan[testPath["order.stan"],opt,StanVerbose->False]];
doTest[Map[First[GetStanResult[res,#]]&,{"m23","m12","a211","a112","t"}]=={6,2,211,112,1},True];


(* ::Subchapter:: *)
(*Data file is optional*)


code="parameters { real x; } model { x ~ normal(0,1); }";
ExportStanCode[testPath["nodata.stan"],code];
CompileStanCode[testPath["nodata.stan"],StanVerbose->False];
doTest[RunStan[testPath["nodata.stan"],OptimizeDefaultOptions,StanVerbose->False],testPath["nodata.csv"]];
(* a data file given by the option must exist *)
doTest[RunStan[testPath["nodata.stan"],SetStanOption[OptimizeDefaultOptions,"data.file",testPath["none.data.json"]],StanVerbose->False],$Failed];


(* ::Subchapter:: *)
(*Warmup iterations are kept apart from the draws*)


res=importText["warmup.csv","# num_samples = 2\n# num_warmup = 3\n# save_warmup = true\n# thin = 2\nlp__,a\n1,10\n2,20\n# Adaptation terminated\n3,30\n"];
doTest[GetStanResult[res,"a"],{30}];
doTest[First[res]["internal"]["warmup"]["a"],{10,20}];
(* a file stopped during warmup has no draws *)
doTest[importText["only_warmup.csv","# num_warmup = 2\n# save_warmup = 1\nlp__,a\n1,10\n"],$Failed];

(* real output, with thinning: ceiling(20/3) draws and ceiling(30/3) warmup iterations *)
opt=SetStanOption[SetStanOption[SampleDefaultOptions,"method.num_samples",20],"method.num_warmup",30];
opt=SetStanOption[SetStanOption[opt,"method.save_warmup",True],"method.thin",3];
res=ImportStanResult[RunStan[testPath["nodata.stan"],opt,StanVerbose->False]];
doTest[{Length[GetStanResult[res,"x"]],Length[First[res]["internal"]["warmup"]["x"]]},{7,10}];


(* ::Subchapter:: *)
(*Failures are reported*)


res=importText["keys.csv","lp__,a.1\n1,10\n"];
doTest[Check[GetStanResult[res,"b"],"message",CmdStan::missingKey],"message"];
doTest[Quiet[GetStanResult[Mean,res,"b"]],$Failed];

ExportStanCode[testPath["badcode.stan"],"parameters { real x } model { }"];
doTest[Check[CompileStanCode[testPath["badcode.stan"],StanVerbose->False],"message",CmdStan::compilationFailed],"message"];

ExportStanCode[testPath["badinit.stan"],"parameters { real x; } model { target += log(-1.0); }"];
CompileStanCode[testPath["badinit.stan"],StanVerbose->False];
(* the reason of an initialization failure is only on the standard output *)
printed=Reap[Block[{Print},Print[args___]:=Sow[StringJoin[ToString/@{args}]];
   status=Check[RunStan[testPath["badinit.stan"],SampleDefaultOptions,StanVerbose->False],"message",CmdStan::stanRunFailed]]][[2]];
doTest[status,"message"];
doTest[StringContainsQ[StringJoin@@Flatten[printed],"log(0)"],True];

(* printing the end of the output emits no message of its own, short or empty texts included *)
doTest[Check[CmdStan`Private`lastLines["a\nb\nc",2],"message"],"b\nc"];
doTest[Check[CmdStan`Private`lastLines["a",20],"message"],"a"];
doTest[Check[CmdStan`Private`lastLines["",20],"message"],""];


(* ::Subchapter:: *)
(*Several chains, summary and diagnostics*)


ExportStanCode[testPath["chains.stan"],"parameters { real x; vector[2] theta; } model { x ~ normal(0,1); theta ~ normal(3,1); }"];
CompileStanCode[testPath["chains.stan"],StanVerbose->False];
opt=SetStanOption[SampleDefaultOptions,"random.seed",2024];
files=RunStanChains[testPath["chains.stan"],opt,3,StanVerbose->False];
doTest[files,testPath["chains_"<>#<>".csv"]&/@{"1","2","3"}];
res=ImportStanResult[files];
doTest[Length[GetStanResult[res,"x"]],3000];
(* each chain has its own id, hence its own draws *)
chainX=GetStanResult[ImportStanResult[#],"x"]&/@files;
doTest[{GetStanResult[res,"x"]===Join@@chainX,Length[DeleteDuplicates[chainX]]},{True,3}];

(* the output file name of the options is numbered too *)
doTest[RunStanChains[testPath["chains.stan"],SetStanOption[opt,"output.file",testPath["other.csv"]],2,StanVerbose->False],
       {testPath["other_1.csv"],testPath["other_2.csv"]}];

(* fewer processes than chains: same files and same draws *)
doTest[RunStanChains[testPath["chains.stan"],opt,3,StanVerbose->False,"MaxProcesses"->1],files];
doTest[GetStanResult[ImportStanResult[files],"x"]===GetStanResult[res,"x"],True];
doTest[Quiet[RunStanChains[testPath["chains.stan"],opt,2,"MaxProcesses"->0]],$Failed];
(* the bound is respected: each process fails if another one holds the lock *)
If[$OperatingSystem=!="Windows",
   lock=testPath["lock"];
   doTest[#["ExitCode"]&/@CmdStan`Private`runProcesses[
            Table[{"sh","-c","mkdir '"<>lock<>"' && sleep 0.2 && rmdir '"<>lock<>"'"},{3}],1],
          {0,0,0}]];

(* every file written by a chain is numbered *)
chainOpt=SetStanOption[SetStanOption[opt,"output.file",testPath["diag.csv"]],"output.diagnostic_file",testPath["diagnostic.csv"]];
RunStanChains[testPath["chains.stan"],chainOpt,2,StanVerbose->False];
doTest[FileExistsQ/@{testPath["diagnostic_1.csv"],testPath["diagnostic_2.csv"],testPath["diagnostic.csv"]},{True,True,False}];

(* stansummary writes 10 digits, the mean computed here is compared with that accuracy *)
summary=StanSummary[res];
doTest[SubsetQ[Keys[summary],{"lp__","x","theta.1","theta.2"}],True];
doTest[Abs[summary["theta.2"]["Mean"]-Mean[GetStanResult[res,"theta.2"]]]<10^-6,True];
doTest[StringContainsQ[StanDiagnose[res,StanVerbose->False],"divergen"],True];
(* a single chain *)
doTest[KeyExistsQ[StanSummary[ImportStanResult[First[files]]],"x"],True];

doTest[Quiet[StanSummary[ImportStanResult[RunStan[testPath["chains.stan"],OptimizeDefaultOptions,StanVerbose->False]]]],$Failed];
doTest[Check[ImportStanResult[{First[files],testPath["nodata.csv"]}],"message",CmdStan::incompatibleChains],"message"];
doTest[Quiet[RunStanChains[testPath["badinit.stan"],SampleDefaultOptions,2,StanVerbose->False]],$Failed];


(* ::Subchapter:: *)
(*Pathfinder, Laplace approximation and generated quantities*)


ExportStanCode[testPath["methods.stan"],"data { int N; array[N] int<lower=0,upper=1> y; } parameters { real<lower=0,upper=1> p; } model { y ~ bernoulli(p); } generated quantities { int y_new = bernoulli_rng(p); }"];
CompileStanCode[testPath["methods.stan"],StanVerbose->False];
ExportStanData[testPath["methods"],<|"N"->5,"y"->{0,1,0,0,1}|>];
run[opt_]:=RunStan[testPath["methods.stan"],SetStanOption[opt,"random.seed",2024],StanVerbose->False];

res=ImportStanResult[run[PathfinderDefaultOptions]];
doTest[{Length[GetStanResult[res,"p"]],MemberQ[StanResultMetaKeys[res],"lp_approx__"]},{1000,True}];

mode=run[SetStanOption[OptimizeDefaultOptions,"method.jacobian",True]];
laplace=run[SetStanOption[SetStanOption[LaplaceDefaultOptions,"method.mode",mode],"method.draws",30]];
doTest[laplace,testPath["methods_laplace.csv"]];
doTest[Length[GetStanResult[ImportStanResult[laplace],"p"]],30];
doTest[FileExistsQ[mode],True];

samples=run[SetStanOption[SampleDefaultOptions,"method.num_samples",25]];
quantities=run[SetStanOption[GenerateQuantitiesDefaultOptions,"method.fitted_params",samples]];
doTest[quantities,testPath["methods_generate_quantities.csv"]];
res=ImportStanResult[quantities];
doTest[{Length[GetStanResult[res,"y_new"]],StanResultKeys[res],StanResultMetaKeys[res]},{25,{"y_new"},{}}];

(* the input of a method is never overwritten *)
doTest[Quiet[run[SetStanOption[SetStanOption[GenerateQuantitiesDefaultOptions,"method.fitted_params",samples],"output.file",samples]]],$Failed];
doTest[Length[GetStanResult[ImportStanResult[samples],"p"]],25];


(* ::Subchapter:: *)
(*Profile files of several chains*)


ExportStanCode[testPath["prof.stan"],"parameters { real x; } model { profile(\"prior\") { x ~ normal(0,1); } }"];
CompileStanCode[testPath["prof.stan"],StanVerbose->False];
RunStanChains[testPath["prof.stan"],SampleDefaultOptions,2,StanVerbose->False];
doTest[FileExistsQ/@{"profile_1.csv","profile_2.csv"},{True,True}];


(* ::Subchapter:: *)
(*Reading of the output files*)


res=importText["special.csv","# comment, with a comma\r\nlp__,a.1,a.2\r\n-1.5e-05,nan,inf\r\n2,-inf,3\r\n"];
doTest[{GetStanResult[res,"a.1"],GetStanResult[res,"a.2"]},{{Indeterminate,-Infinity},{Infinity,3}}];
res=importText["plain.csv","# c\nlp__, a\n-1.5e-05, 2\n"];
doTest[{GetStanResultMeta[res,"lp__"],GetStanResult[res,"a"]},{{-1.5*^-5},{2}}];
doTest[importText["ragged.csv","lp__,a\n1,2\n3\n"],$Failed];
doTest[importText["garbage.csv","lp__,a\n1,,2\n"],$Failed];


(* ::Chapter:: *)
(*Results*)


Print[TestReport[allTests]];
failures=Count[allTests,t_/;t["Outcome"]!="Success"];
Print["Passed: ",Length[allTests]-failures,"/",Length[allTests]];
If[!$Notebooks && failures>0,Exit[1]];
