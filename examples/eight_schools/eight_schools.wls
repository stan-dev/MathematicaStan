#!/usr/bin/env wolframscript
(* ::Package:: *)

(* ::Title:: *)
(*Eight schools: diagnosing a hierarchical model*)


(* ::Text:: *)
(*Each of eight schools reports the estimated effect y[j] of a coaching program, with a standard error sigma[j] (Rubin, 1981).*)
(*The effects theta[j] are assumed to be drawn from a common Normal(mu, tau) population.*)
(*This example runs several chains, reads the sampler diagnostics and shows why the parameterization matters.*)


<<CmdStan`


(* wolframscript -file leaves $InputFileName empty *)
exampleDir=Which[$InputFileName!="",DirectoryName[$InputFileName],
	$Notebooks,NotebookDirectory[],
	True,DirectoryName[ExpandFileName[First[$ScriptCommandLine]]]];
workDir=FileNameJoin[{$TemporaryDirectory,"CmdStanExamples","eight_schools"}];
If[!DirectoryQ[workDir],CreateDirectory[workDir]];
SetDirectory[workDir];


(* ::Chapter:: *)
(*The two Stan programs*)


(* ::Text:: *)
(*"Centered": theta is sampled directly. When tau is small the posterior has a narrow funnel that HMC cannot explore.*)


centeredCode="
data {
  int<lower=0> J;
  vector[J] y;
  vector<lower=0>[J] sigma;
}
parameters {
  real mu;
  real<lower=0> tau;
  vector[J] theta;
}
model {
  mu ~ normal(0, 5);
  tau ~ cauchy(0, 5);
  theta ~ normal(mu, tau);
  y ~ normal(theta, sigma);
}
";


(* ::Text:: *)
(*"Non-centered": same model, but the sampled variables are eta = (theta - mu)/tau, which are a priori independent of tau.*)


nonCenteredCode="
data {
  int<lower=0> J;
  vector[J] y;
  vector<lower=0>[J] sigma;
}
parameters {
  real mu;
  real<lower=0> tau;
  vector[J] eta;
}
transformed parameters {
  vector[J] theta = mu + tau * eta;
}
model {
  mu ~ normal(0, 5);
  tau ~ cauchy(0, 5);
  eta ~ std_normal();
  y ~ normal(theta, sigma);
}
";


schools=<|"J"->8,
	  "y"->{28,8,-3,7,-1,1,18,12},
	  "sigma"->{15,10,16,11,9,11,10,18}|>;


(* ::Chapter:: *)
(*Running several chains*)


(* ::Text:: *)
(*RunStanChains runs the chains in parallel, each with its own "id" (random number stream) and output file.*)


fit[name_,code_]:=
	Module[{stanFile,exe},
	       stanFile=ExportStanCode[name<>".stan",code];
	       exe=CompileStanCode[stanFile,StanVerbose->False];
	       ExportStanData[exe,schools];
	       ImportStanResult[RunStanChains[exe,SetStanOption[SampleDefaultOptions,"random.seed",2024],4,StanVerbose->False]]
	];


centered=fit["centered",centeredCode];
nonCentered=fit["non_centered",nonCenteredCode];


(* ::Chapter:: *)
(*Diagnostics*)


(* ::Text:: *)
(*StanSummary and StanDiagnose use the stansummary and diagnose tools of CmdStan.*)


report[label_,result_]:=
	Print[label,
	      ": divergent transitions = ",Total[GetStanResultMeta[result,"divergent__"]],
	      ", R-hat(tau) = ",StanSummary[result]["tau"]["R_hat"],
	      ", mean(mu) = ",GetStanResult[Mean,result,"mu"],
	      ", mean(tau) = ",GetStanResult[Mean,result,"tau"]];


report["centered    ",centered];
report["non-centered",nonCentered];


StanDiagnose[centered];


(* ::Chapter:: *)
(*The funnel*)


(* ::Text:: *)
(*Small values of tau (bottom of the plot) are the region the centered version has trouble reaching.*)


funnel[result_,label_]:=
	ListPlot[Transpose[{GetStanResult[result,"theta.1"],Log[GetStanResult[result,"tau"]]}],
		 PlotRange->{{-20,40},{-5,4}},Frame->True,PlotLabel->label,
		 FrameLabel->{"theta[1]","log(tau)"},ImageSize->350];


funnelPlot=GraphicsRow[{funnel[centered,"centered"],funnel[nonCentered,"non-centered"]},ImageSize->750]


Export[FileNameJoin[{exampleDir,"funnel.png"}],funnelPlot];


(* ::Chapter:: *)
(*School effects*)


(* ::Text:: *)
(*Posterior means and 90% intervals: the estimates are shrunk toward the common mean.*)


theta=GetStanResult[nonCentered,"theta"];
intervals=Quantile[#,{0.05,0.95}]&/@theta;


Do[Print["school ",j,": raw effect = ",schools["y"][[j]],
	 ", posterior mean = ",Mean[theta[[j]]],
	 ", 90% interval = ",intervals[[j]]],
   {j,schools["J"]}];
