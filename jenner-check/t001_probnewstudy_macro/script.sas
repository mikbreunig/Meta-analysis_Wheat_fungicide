%macro Probnewstudy(meanES=,SIGMA2=,numb=20,minT=,maxT=);
*---Experimental macro, provided as-is (that is, with no warranty).;

*---Determine probability that a randomly selected study has an Effect Size greater (less) than
	the constant _T, based on the meanES and between-study variance from a random-effects
	meta-analysis. Method described in Madden and Paul (Phytopathology 101:16-30 [2011]).
	Key references given in that paper. Macro written by L. Madden. ;
*---Macro overwrites title2 and higher.;

/*
meanES		Mean (expected) Effect Size. Use meanES estimated from a random-effects meta-analysis
SIGMA2		Among-study variance (from a random-effects meta-analysis)
minT		Minimum value of Effect-Size Constant considered 
maxT		Maximum value of Effect-Size Constant considered
numb		Number of constant Effect Sizes between minT and maxT (default is 20)
			(one actually gets one more than the value of numb)

Results are put in the data file _gener, which can be accessed after running the macro,
if desired.
*/

title2 'Probability that Effect Size is greater (or less) than specified constants';
title3 '(Investigator must use context to know which one of two probabilities is needed)';
data _gener; 
_meanES = &meanES;
_SIG2 = &SIGMA2;
label  _1mpz='Pr(ES > const)' _meanES='mean ES' _SIG2='among-study var' 
_pz='Pr(ES < const)' 
_t='const ES';

_SIGMA=sqrt(&SIGMA2);
_incr = (&maxT - &minT)/&numb;

do 	_t =  &minT to &maxT  by _incr;
	_z = (_t - &meanES)/_SIGMA;
	_pz = cdf('normal',_z);
	_1mpz = 1 - _pz;
	output;
label _t='Constant' _z='Z statistic' _pz='Prob(less than)' _1mpz='Prob(greater than)';
end;
put "data file is _gener";
run;
proc print data=_gener label; var _meanES _SIG2 _t _z _pz _1mpz; 
run;
*proc datasets nolist;*run;
%mend Probnewstudy;

%Probnewstudy(meanES=5.29,minT=-5,maxT=25,SIGMA2=71.908);

proc sgplot data=_gener;
series y=_pz x=_t / lineattrs=(thickness=2 pattern=2 color=blue);
series y=_1mpz x=_t / lineattrs=(thickness=2 pattern=1 color=blue);
refline 0 / axis=x lineattrs=(color=black pattern=1 thickness=1.5);
run;
