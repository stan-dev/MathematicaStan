#!/usr/bin/env wolframscript
(* ::Package:: *)

(* ::Title:: *)
(*Eight schools: diagnosing a hierarchical model*)


(* ::Text:: *)
(*Each of eight schools reports the estimated effect y[j] of a coaching program, with a standard error sigma[j] (Rubin, 1981).*)
(*The effects theta[j] are assumed to be drawn from a common Normal(mu, tau) population.*)
(*This example runs several chains, reads the sampler diagnostics and shows why the parameterization matters.*)


<<CmdStan`


exampleDir=If[$InputFileName!="",DirectoryName[$InputFileName],NotebookDirectory[]];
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
(*"Non centered": same model, but the sampled variables are eta = (theta - mu)/tau, which are a priori independent of tau.*)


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
(*Each chain has its own "id" (random number stream) and its own output file.*)


runChains[exe_,nChains_]:=
	Table[
		Module[{opt},
		       opt=SetStanOption[SampleDefaultOptions,"random.seed",2024];
		       opt=SetStanOption[opt,"id",chain];
		       opt=SetStanOption[opt,"output.file",exe<>"_"<>ToString[chain]<>".csv"];
		       ImportStanResult[RunStan[exe,opt,StanVerbose->False]]
		],
		{chain,nChains}];


(* Gelman-Rubin statistic of a list of chains (close to 1 when the chains agree) *)
rHat[chains_]:=
	Module[{n=Length[First[chains]],within,between},
	       within=Mean[Variance/@chains];
	       between=n Variance[Mean/@chains];
	       Sqrt[((n-1)/n within+between/n)/within]
	];


fit[name_,code_]:=
	Module[{stanFile,exe},
	       stanFile=ExportStanCode[name<>".stan",code];
	       exe=CompileStanCode[stanFile,StanVerbose->False];
	       ExportStanData[exe,schools];
	       runChains[exe,4]
	];


centered=fit["centered",centeredCode];
nonCentered=fit["non_centered",nonCenteredCode];


(* ::Chapter:: *)
(*Diagnostics*)


(* Values of a parameter, all chains together *)
pooled[chains_,name_]:=Join@@(GetStanResult[#,name]&/@chains);


report[label_,chains_]:=
	Print[label,
	      ": divergent transitions = ",Total[Join@@(GetStanResultMeta[#,"divergent__"]&/@chains)],
	      ", R-hat(tau) = ",rHat[GetStanResult[#,"tau"]&/@chains],
	      ", mean(mu) = ",Mean[pooled[chains,"mu"]],
	      ", mean(tau) = ",Mean[pooled[chains,"tau"]]];


report["centered    ",centered];
report["non centered",nonCentered];


(* ::Chapter:: *)
(*The funnel*)


(* ::Text:: *)
(*Small values of tau (bottom of the plot) are the region the centered version has trouble to reach.*)


funnel[chains_,label_]:=
	ListPlot[Transpose[{pooled[chains,"theta.1"],Log[pooled[chains,"tau"]]}],
		 PlotRange->{{-20,40},{-5,4}},Frame->True,PlotLabel->label,
		 FrameLabel->{"theta[1]","log(tau)"},ImageSize->350];


funnelPlot=GraphicsRow[{funnel[centered,"centered"],funnel[nonCentered,"non centered"]},ImageSize->750]


Export[FileNameJoin[{exampleDir,"funnel.png"}],funnelPlot];


(* ::Chapter:: *)
(*School effects*)


(* ::Text:: *)
(*Posterior means and 90% intervals: the estimates are shrunk toward the common mean.*)


theta=Map[Join@@#&,Transpose[GetStanResult[#,"theta"]&/@nonCentered]];
intervals=Quantile[#,{0.05,0.95}]&/@theta;


Do[Print["school ",j,": raw effect = ",schools["y"][[j]],
	 ", posterior mean = ",Mean[theta[[j]]],
	 ", 90% interval = ",intervals[[j]]],
   {j,schools["J"]}];
