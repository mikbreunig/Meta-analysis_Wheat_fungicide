/* adapted from "SAS code 040321.sas": EffectData read from a small inline sample instead of the local CSV */
data WORK.EffectData;
    length timing $10 ID $10;
    input timing $ ID $ NomDiff res_variance n UTC_n;
    datalines;
T1 s1 3.2 4.1 4 4
T1 s2 5.1 3.5 4 4
T1 s3 4.4 5.2 4 4
T1 s4 2.8 4.8 3 3
T2 s1 6.9 4.1 4 4
T2 s2 7.3 3.5 4 4
T2 s3 6.1 5.2 4 4
T2 s4 8.0 4.8 3 3
T3 s1 7.5 4.1 4 4
T3 s2 6.8 3.5 4 4
T3 s3 8.2 5.2 4 4
T3 s4 7.0 4.8 3 3
;
run;

proc print data=EffectData;
run;

data EffectData; set EffectData;
varyld = res_variance * ((1/n)+(1/UTC_n)); *<---calculate sampling variance (standard error of difference, equation from Madden workshop materials);
wtyld = 1/varyld; *this will become the weight for each study;
run;

proc sort; by timing;
proc boxplot data=EffectData;
plot NomDiff*timing/outhistory=summary;
run;
proc print data=summary;
run;
