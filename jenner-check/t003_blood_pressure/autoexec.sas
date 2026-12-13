options obs=100; /* cap input rows for the captured run */
libname longit './';
data longit.blood;
  length meas $9 time $6;
  input id bp meas $ time $;
datalines;
1 210 systolic before
2 169 systolic before
3 187 systolic before
4 160 systolic before
5 167 systolic before
6 176 systolic before
7 185 systolic before
8 206 systolic before
9 173 systolic before
10 146 systolic before
11 174 systolic before
12 201 systolic before
13 198 systolic before
14 148 systolic before
15 154 systolic before
1 201 systolic after
2 165 systolic after
3 166 systolic after
4 157 systolic after
5 147 systolic after
6 145 systolic after
7 168 systolic after
8 180 systolic after
9 147 systolic after
10 136 systolic after
11 151 systolic after
12 168 systolic after
13 179 systolic after
14 129 systolic after
15 131 systolic after
1 130 diastolic before
2 122 diastolic before
3 124 diastolic before
4 104 diastolic before
5 112 diastolic before
6 101 diastolic before
7 121 diastolic before
8 124 diastolic before
9 115 diastolic before
10 102 diastolic before
11 98 diastolic before
12 119 diastolic before
13 106 diastolic before
14 107 diastolic before
15 100 diastolic before
1 125 diastolic after
2 121 diastolic after
3 121 diastolic after
4 106 diastolic after
5 101 diastolic after
6 85 diastolic after
7 98 diastolic after
8 105 diastolic after
9 103 diastolic after
10 98 diastolic after
11 90 diastolic after
12 98 diastolic after
13 110 diastolic after
14 103 diastolic after
15 82 diastolic after
;
run;
