/* mock input files for the bundle: same columns as IMAT5168-6FORM.csv / IMAT5168-FE.csv */
filename mk 'IMAT5168-6FORM.csv';
data _null_;
 file mk;
 put 'Institute_Type,Region,Total_GLH_Year_1,Learners_1,Total_GLH_Year_2,Learners_2,Total_GLH_Year_3,Learners_3';
 put 'Sixth Form College,North East,741088,1890,788242,1742,749429,1374';
 put 'Sixth Form College,North West,1220872,2840,1094908,2663,1167892,2926';
 put 'Sixth Form College,Yorkshire and The Humber,1124940,2146,1104513,2662,1099898,2524';
 put 'Sixth Form College,East Midlands,1434879,3627,1468545,3002,1475512,2945';
 put 'Sixth Form College,West Midlands,1350411,2463,1435804,2679,1324879,2768';
 put 'Sixth Form College,East of England,1567657,2943,1470128,3117,1559961,3432';
 put 'Sixth Form College,London,1753139,3331,1657244,4273,1708367,4399';
 put 'Sixth Form College,South East,1853131,4195,1951667,3488,1927097,4641';
 put 'Sixth Form College,South West,1797297,4047,1961635,3813,1825439,4170';
 put 'Total,,9000000,20000,9100000,20100,9200000,20200';
run;

filename mk 'IMAT5168-FE.csv';
data _null_;
 file mk;
 put 'Institute_Type,Region,Total_GLH_Year_1,Learners_1,Total_GLH_Year_2,Learners_2,Total_GLH_Year_3,Learners_3' '0D'x;
 put 'FE College,North East,2765418,7893,2354346,5027,2334201,5361' '0D'x;
 put 'FE College,North West,2486095,8034,2407089,5308,2551939,5133' '0D'x;
 put 'FE College,Yorkshire and The Humber,4021598,11061,4194442,8183,3471014,7376' '0D'x;
 put 'FE College,East Midlands,3805003,10437,3579359,10462,3717359,9346' '0D'x;
 put 'FE College,West Midlands,3337378,11048,3734023,12050,3302971,9792' '0D'x;
 put 'FE College,East of England,4737804,9182,4667274,11867,4479006,12954' '0D'x;
 put 'FE College,London,3564722,10707,3653463,11823,4051120,9930' '0D'x;
 put 'FE College,South East,5069447,10780,4262262,10927,4637534,8965' '0D'x;
 put 'FE College,South West,5169650,13165,5353635,15093,4946163,9979' '0D'x;
 put 'Total,,30000000,70000,30500000,70500,31000000,71000' '0D'x;
run;

/* cap input rows for the captured run */
options obs=100;
