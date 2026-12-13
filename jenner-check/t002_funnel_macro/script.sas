/* effect sizes and weights: small inline sample standing in for the study-level data */
data WORK.Studies;
    input ID $ es wtyld;
    datalines;
s1 3.2 0.12
s2 5.1 0.20
s3 4.4 0.09
s4 2.8 0.30
s5 6.0 0.15
s6 4.9 0.25
s7 3.9 0.18
s8 5.5 0.11
;
run;

%macro funnel(dfile=,es=,wgt=,study=,minprec=2,maxprec=80,numb=25);
*---Experimental macro, provided as-is (that is, provided with no warranty);

*---Macro produces a funnel graph and a radial plot for assessing whether or
	not a random study effect is needed. These diagnostics, especially the
	funnel graph, are very common in some disciplines (but not yet in plant 
	pathology). Macro written by L. Madden.;

*---Funnel graph: plot of "precision" vs. effect size, with a vertical line
	for FIXED-effect common effect size, and curves for the confidence intervals
	around the common effect size. If "too many" points are outside the curves,
	this is evidence for a random effects analysis.
	In this application, precision is the inverse of the within-study SE;
*---Ideally, the funnel graph should be symmetrical. Gaps (say, on the lower
	left or right), can indicate PUBLICATION BIAS, where nonsignificant results
	are not published or made available. However, the gaps could be due to
	other factors, so this is just a guide. These graphs originiated with, or
	were advocated by, Light and Pillemer, Sterne et al., and Egger et al.;

*---Radial plots, also known as Galbraith plots, show the standardized effect
	size (_es_/SE) versus precision (1/SE) for each study. The slope of the line
	through these points is the FIXED-effects common effect size. If many points
	fall outside the confidence bands, there is evidence for a random effects
	analysis. Gaps are indicative of PUBLICATION BIAS.;
	
/*
dfile		name of the sas data file with data
es			name of variable in dfile with the effect size response variable
wgt			name of the weight variable in dfile. This needs to be the
			inverse of the "sampling variance" for each study
study		variable name for the labeled study (trial) in dfile
minprec		Minimum precision value used in the graph (set by trial and error, so
			that the full range of data is encompassed by the curves
maxprec		Maximum precision value used in the graph (set by trial and error, so
			that the full range of data is encompassed by the curves
numb		Number of precision values to make from minprect to maxprec (default25)

Macro creates various variables and data files starting with the underline symbol (_). 
As a precaution, it is best if you do not have any variables or file names that
start with this symbol. Macro also overwrites titles starting at title2. 
One can ignore tabular output here (just use the plots). Graphs are made with 
the new SGPLOT procedure, which requires sas 9.2 or later.

After running the macro, the data files _pred1s and _funnel are available for 
further use, if desired.
*/

title2 'Funnel and radial plots';
*ods listing close;
*ods html;
*ods graphics on  /* / width=6in */ ;

data _ESdata; set &dfile;
keep &es  _precdata _StES;
_precdata = sqrt(&wgt);
_StES = &es*_precdata;
run;
*proc print data=_ESdata;run;
ods exclude all;
proc mixed data=_ESdata;	*---a fixed-effect (common-effect) analysis.;
title3 '(PROC MIXED used to get fixed-effect values, go right to the plots)';
ods output solutionf=_sf; 
model _StES = _precdata / s noint outp=_pred1;
parms (1) / hold=1;
run;
ods exclude none;
title3;
data _null_; set _sf;
call symput('ref',estimate);

run;


data _prec; 

_incr = (&maxPrec - &minPrec)/&numb;
do _prec = &minPrec to &maxPrec by _incr;

	_ES1 = &ref + 2*(1/_prec);
	_ES2 = &ref - 2*(1/_prec);
	output;
end;
run;
*proc print data=_prec;run;




data _funnel; merge _prec _ESdata;
run;
*proc print data=_funnel;run;

data _pred1; set _pred1;
low = pred - 2;
high = pred + 2;

proc sort data=_pred1 out=_pred1s;
by _precdata;run;
*proc print data=_pred1s;run;



data _pred1s; set _pred1s;
label _precdata = 1/SE _StES=Standardized Effect Size;
data _funnel; set _funnel;
label &es=Effect size _precdata=1/SE;
run;

data _null_;
put "Radial plot data in file _pred1s";
put "funnel data in file _funnel";
run;

run;


proc sgplot data=_funnel noautolegend;
series x=_ES1 y=_prec / lineattrs=(color=red pattern=2 thickness=2);
series x=_ES2 y=_prec / lineattrs=(color=red pattern=2 thickness=2);
scatter x=&es y=_precdata / markerattrs=(color=blue symbol=squarefilled size=7pt);
refline &ref / axis=x  lineattrs=(color=blue pattern=1 thickness=2);
*refline 0 / axis=x lineattrs=(color=gray pattern=3 thickness=1);
run;

proc sgplot data=_pred1s noautolegend;
scatter  x=_precdata y=_StES / markerattrs=(color=red symbol=squarefilled size=7pt);
series x=_precdata y=pred / lineattrs=(color=red pattern=1 thickness=2);
series x=_precdata y=low / lineattrs=(color=blue pattern=2 thickness=1);
series x=_precdata y=high / lineattrs=(color=blue pattern=2 thickness=1);
run;   

*ods graphics off;
*ods html close;
*ods listing;
run;

title2;
ods results off;
proc datasets nolist ; delete _esdata  _prec _pred1  _sf; run; ods results;run;
%mend funnel;

%funnel(dfile=Studies,es=es,wgt=wtyld,study=ID,minprec=0.2,maxprec=1.5);
