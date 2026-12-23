#!/usr/bin/env wolframscript
(* ::Package:: *)

(* ::Title:: *)
(*Robust regression: outliers and three inference methods*)


(* ::Text:: *)
(*A straight line is fitted to data containing a few gross outliers.*)
(*A Normal noise model is compared with a Student-t one, then the Student-t model is solved by*)
(*optimization, variational inference and HMC sampling.*)


<<CmdStan`


(* wolframscript -file leaves $InputFileName empty *)
exampleDir=Which[$InputFileName!="",DirectoryName[$InputFileName],
	$Notebooks,NotebookDirectory[],
	True,DirectoryName[ExpandFileName[First[$ScriptCommandLine]]]];
workDir=FileNameJoin[{$TemporaryDirectory,"CmdStanExamples","robust_regression"}];
If[!DirectoryQ[workDir],CreateDirectory[workDir]];
SetDirectory[workDir];


(* ::Chapter:: *)
(*Simulated data*)


SeedRandom[7];
n=40; trueAlpha=1.; trueBeta=2.;
x=Sort[RandomReal[{0,10},n]];
y=trueAlpha+trueBeta x+RandomVariate[NormalDistribution[0,1],n];
(* the last five points are corrupted *)
y[[-5;;]]-=15;


(* ::Chapter:: *)
(*Stan programs*)


(* Only the likelihood differs between the two models *)
program[likelihood_]:="
data {
  int<lower=0> N;
  vector[N] x;
  vector[N] y;
}
parameters {
  real alpha;
  real beta;
  real<lower=0> sigma;
}
model {
  alpha ~ normal(0, 10);
  beta ~ normal(0, 10);
  sigma ~ normal(0, 5);
  "<>likelihood<>"
}
";


build[name_,likelihood_]:=
	Module[{exe},
	       exe=CompileStanCode[ExportStanCode[name<>".stan",program[likelihood]],StanVerbose->False];
	       ExportStanData[exe,<|"N"->n,"x"->x,"y"->y|>];
	       exe
	];


normalExe=build["normal_noise","y ~ normal(alpha + beta * x, sigma);"];
studentExe=build["student_noise","y ~ student_t(3, alpha + beta * x, sigma);"];


(* One output file per method, so that no result is overwritten *)
solve[exe_,defaultOptions_,label_]:=
	Module[{opt},
	       opt=SetStanOption[defaultOptions,"random.seed",2024];
	       opt=SetStanOption[opt,"output.file",exe<>"_"<>label<>".csv"];
	       ImportStanResult[RunStan[exe,opt,StanVerbose->False]]
	];


(* ::Chapter:: *)
(*Normal versus Student-t noise*)


normalFit=solve[normalExe,SampleDefaultOptions,"sample"];
studentFit=solve[studentExe,SampleDefaultOptions,"sample"];


Print["true            : alpha = ",trueAlpha,", beta = ",trueBeta];
Print["Normal noise    : alpha = ",GetStanResult[Mean,normalFit,"alpha"],", beta = ",GetStanResult[Mean,normalFit,"beta"]];
Print["Student-t noise : alpha = ",GetStanResult[Mean,studentFit,"alpha"],", beta = ",GetStanResult[Mean,studentFit,"beta"]];


(* Pointwise 90% band of the regression line *)
band[result_,color_]:=
	Module[{alpha,beta,grid,quantiles},
	       alpha=GetStanResult[result,"alpha"];
	       beta=GetStanResult[result,"beta"];
	       grid=Range[0,10,0.25];
	       quantiles=Transpose[Quantile[alpha+beta #,{0.05,0.5,0.95}]&/@grid];
	       ListLinePlot[Transpose[{grid,#}]&/@quantiles,
			    PlotStyle->{Directive[color,Dashed],Directive[color,Thick],Directive[color,Dashed]},
			    Filling->{1->{3}},FillingStyle->Directive[color,Opacity[0.2]]]
	];


figure=Show[ListPlot[Transpose[{x,y}],PlotStyle->Black],
	    band[normalFit,Red],
	    band[studentFit,Blue],
	    Frame->True,PlotRange->All,ImageSize->600,
	    PlotLabel->"Red: Normal noise, blue: Student-t noise"]


Export[FileNameJoin[{exampleDir,"robust_regression.png"}],figure];


(* ::Chapter:: *)
(*Three ways of solving the Student-t model*)


optimum=solve[studentExe,OptimizeDefaultOptions,"optimize"];
variational=solve[studentExe,VariationalDefaultOptions,"variational"];


(* Optimization gives one point, the other two methods give samples *)
Do[Print[name," optimize = ",First[GetStanResult[optimum,name]],
	 " | variational = ",GetStanResult[Mean,variational,name]," +/- ",GetStanResult[StandardDeviation,variational,name],
	 " | sample = ",GetStanResult[Mean,studentFit,name]," +/- ",GetStanResult[StandardDeviation,studentFit,name]],
   {name,{"alpha","beta","sigma"}}];
