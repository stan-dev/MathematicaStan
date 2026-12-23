#!/usr/bin/env wolframscript
(* ::Package:: *)

(* ::Title:: *)
(*Change point: when did the rate change?*)


(* ::Text:: *)
(*Counts of events are observed every day. At an unknown day s the rate switches from "early" to "late".*)
(*Stan cannot sample a discrete parameter such as s, so it is summed out of the likelihood,*)
(*and its posterior distribution is recovered afterwards.*)


<<CmdStan`


(* wolframscript -file leaves $InputFileName empty *)
exampleDir=Which[$InputFileName!="",DirectoryName[$InputFileName],
	$Notebooks,NotebookDirectory[],
	True,DirectoryName[ExpandFileName[First[$ScriptCommandLine]]]];
workDir=FileNameJoin[{$TemporaryDirectory,"CmdStanExamples","change_point"}];
If[!DirectoryQ[workDir],CreateDirectory[workDir]];
SetDirectory[workDir];


(* ::Chapter:: *)
(*Simulated data*)


SeedRandom[42];
T=100; trueSwitch=62; trueEarly=4.; trueLate=1.5;
y=Join[RandomVariate[PoissonDistribution[trueEarly],trueSwitch],
       RandomVariate[PoissonDistribution[trueLate],T-trueSwitch]];


(* ::Chapter:: *)
(*Stan program*)


code="
data {
  int<lower=1> T;
  array[T] int<lower=0> y;
}
parameters {
  real<lower=0> early;
  real<lower=0> late;
}
transformed parameters {
  // lp[s] = log p(switch after day s, y | early, late)
  vector[T] lp;
  for (s in 1:T)
    lp[s] = -log(T) + poisson_lpmf(y[1:s] | early) + poisson_lpmf(y[s+1:T] | late);
}
model {
  early ~ exponential(0.2);
  late ~ exponential(0.2);
  target += log_sum_exp(lp);
}
generated quantities {
  // posterior probability of each switch day, given early and late
  vector[T] p_switch = softmax(lp);
}
";


stanFile=ExportStanCode["change_point.stan",code];
exe=CompileStanCode[stanFile,StanVerbose->False];
ExportStanData[exe,<|"T"->T,"y"->y|>];
opt=SetStanOption[SampleDefaultOptions,"random.seed",2024];
result=ImportStanResult[RunStan[exe,opt,StanVerbose->False]]


(* ::Chapter:: *)
(*Posterior*)


early=GetStanResult[result,"early"];
late=GetStanResult[result,"late"];
(* the probability of each day is averaged over the posterior samples *)
pSwitch=GetStanResult[Mean,result,"p_switch"];


Print["early rate: ",Mean[early]," (true ",trueEarly,"), 90% interval ",Quantile[early,{0.05,0.95}]];
Print["late rate : ",Mean[late]," (true ",trueLate,"), 90% interval ",Quantile[late,{0.05,0.95}]];
Print["most probable switch day: ",First[Ordering[pSwitch,-1]]," (true ",trueSwitch,")"];


(* ::Chapter:: *)
(*Figure*)


rateCurve=Table[{t,Mean[early] Total[pSwitch[[t;;]]]+Mean[late] Total[pSwitch[[;;t-1]]]},{t,T}];


figure=GraphicsColumn[{
	Show[ListPlot[y,PlotStyle->Gray,Frame->True,PlotRange->All,AspectRatio->1/3,
		      FrameLabel->{"day","count"},PlotLabel->"Data and expected rate"],
	     ListLinePlot[rateCurve,PlotStyle->Red]],
	ListPlot[pSwitch,Filling->Axis,Frame->True,PlotRange->All,AspectRatio->1/3,
		 FrameLabel->{"day","probability"},PlotLabel->"Posterior of the switch day"]},
	ImageSize->600]


Export[FileNameJoin[{exampleDir,"change_point.png"}],figure];
