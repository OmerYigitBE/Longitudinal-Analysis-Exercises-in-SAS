/* EXERCISE 1: GROWTH CURVES*/

libname longit './';

data growthgv;
	set longit.growthgv;
run;

proc print data=growthgv;
run;

* 1. Full multivariate model;

proc mixed data=growthgv method=ml;
class child group age;
model height = group age group*age / solution;
repeated age / type=un subject=child r rcorr;
run;

proc mixed data=growthgv method=ml;
class child group age;
model height = group*age / noint solution;
repeated age / type=un subject=child r rcorr;
run;

* 2. Simplified mean structure;

data test;
set growthgv;
age = age-6;
ageclss = age;
run;

proc print data=test;
run;

proc mixed data=test method=ml ;
class child group ageclss ;
model height = group group*age / solution noint;
repeated ageclss / type=un subject=child r rcorr;
run;
