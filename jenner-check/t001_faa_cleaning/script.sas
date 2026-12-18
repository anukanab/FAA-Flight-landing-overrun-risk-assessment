/*Chapter 1 code : Data exploration and cleaning */

/* sample rows from FAA1.xls inlined in place of PROC IMPORT */
DATA WORK.FAA1;
  INFILE DATALINES;
  INPUT aircraft :$6. duration no_pasg speed_ground speed_air height pitch distance;
DATALINES;
boeing 98.479 53 107.916 109.328 27.419 4.044 3369.836
boeing 233.802 69 104.808 103.868 43.883 3.245 3213.985
boeing 228.177 78 61.220 . 21.772 4.596 970.047
boeing 247.217 57 73.313 . 20.344 3.879 1217.321
boeing 97.764 49 66.193 . 47.716 3.619 1595.134
boeing 163.740 53 44.394 . 37.764 3.815 996.872
boeing 141.934 46 27.736 . 24.400 4.368 1323.716
boeing 213.779 73 57.427 . 48.869 4.185 1154.444
boeing 65.696 64 92.645 94.735 23.530 5.257 2022.732
boeing 249.427 59 62.683 . 39.918 4.433 934.552
boeing 128.938 79 106.934 108.427 30.458 4.842 3203.319
boeing 104.866 59 90.207 90.791 28.275 4.723 1880.295
boeing 117.020 49 54.729 . 26.062 4.450 800.135
boeing 217.278 57 74.018 . 41.382 4.853 1579.757
boeing 114.194 67 77.418 . 21.656 4.631 1185.228
boeing 160.328 66 87.887 . 19.450 4.810 1543.387
boeing 176.543 55 69.900 . 11.990 4.459 812.223
boeing 109.277 69 79.733 . 31.059 4.282 1500.705
boeing 106.637 66 64.893 . 29.440 5.017 924.103
boeing 124.711 64 72.261 . 36.318 4.173 1105.247
boeing 224.746 59 91.222 92.753 31.364 4.255 2174.699
boeing 84.368 51 75.116 . 34.880 3.931 1270.303
boeing 68.202 63 67.956 . 39.479 4.780 1344.340
airbus 143.521 66 78.580 . 33.750 2.284 1011.337
airbus 182.882 76 66.332 . 30.281 3.468 616.147
airbus 178.537 50 77.079 . 24.834 2.690 880.800
airbus 145.170 67 109.611 107.315 27.895 4.215 2781.726
airbus 103.091 73 92.995 . -3.332 4.831 1567.666
airbus 157.167 48 101.839 103.635 23.012 4.943 2524.568
airbus 186.224 51 69.923 . 29.098 4.388 1040.616
airbus 203.321 50 64.658 . 35.122 3.588 789.543
airbus 199.579 71 81.554 . 30.048 3.839 1264.932
airbus 145.779 52 111.674 111.332 36.043 3.515 3311.837
airbus 49.012 53 82.708 . 27.062 4.249 1312.668
airbus 117.445 60 77.927 . 18.992 4.122 779.897
airbus 214.220 45 72.491 . 33.228 4.369 748.767
airbus 170.422 56 89.870 . 46.859 3.651 1734.332
airbus 163.675 55 113.021 114.878 28.638 4.754 3559.758
airbus 117.973 62 88.111 . 28.395 3.837 1539.761
airbus 146.109 57 69.557 . 34.272 4.878 854.466
airbus 154.236 65 102.879 100.669 24.348 2.936 2119.314
airbus 302.967 64 70.227 . 37.418 3.250 847.929
airbus 132.271 50 87.917 . 37.787 3.743 1644.089
airbus 146.467 65 72.048 . 33.337 3.929 739.737
;
RUN;
PROC CONTENTS data=FAA1;
RUN;

/* sample rows from FAA2.xls inlined in place of PROC IMPORT */
DATA WORK.FAA2;
  INFILE DATALINES;
  INPUT aircraft :$6. no_pasg speed_ground speed_air height pitch distance;
DATALINES;
boeing 53 107.916 109.328 27.419 4.044 3369.836
boeing 69 101.656 102.851 27.805 4.117 2987.804
boeing 61 71.052 . 18.589 4.434 1144.922
boeing 56 85.813 . 30.745 3.884 1664.218
boeing 70 59.889 . 32.398 4.026 1050.264
boeing 55 75.014 . 41.215 4.204 1627.068
boeing 72 49.510 . 30.856 4.250 827.421
boeing 60 49.168 . 28.207 3.890 662.172
boeing 44 95.069 96.084 17.377 3.201 2183.798
boeing 65 91.000 91.586 17.641 4.408 1838.568
boeing 58 51.836 . 18.986 4.827 676.189
boeing 61 98.206 96.033 24.531 4.380 2149.557
boeing 52 46.965 . 48.836 3.727 1136.015
boeing 47 90.354 . 14.114 4.040 1593.061
boeing 72 94.271 92.878 33.046 3.786 2351.071
boeing 67 76.532 . 30.599 4.237 1236.379
;
RUN;
PROC CONTENTS data=FAA2;
RUN;

Data FAA_merged;
SET FAA1 FAA2;
Run;
options missing = ' '; /*deleting all empty rows*/
data FAA;
   set FAA_merged;
   if missing(cats(of _all_)) then delete;
run;
PROC PRINT data=faa;
Run;

/*Summary statistics*/
Title1 "Summary Statistics";
Title2 "Unprocessed merged data";
options nolabel;
PROC Means DATA=FAA N nmiss MIN MAX MEAN MEDIAN STDDEV RANGE;
  VAR duration no_pasg speed_ground speed_air height pitch distance;
Run;
PROC Means DATA=FAA noprint;
  output out=missings (drop=_type_ _FREQ_) nmiss= ;
RUN ; 
proc print data=missings;

proc transpose data=missings 
               out= missings;
run;
proc print data= missings;
run;
Data FAA_missing;
 set missings (rename=(_NAME_=Variable));
 percent_missing=(COL1/950)*100;
 drop COL1;
run;
proc print data=faa_missing;
Title1 "Percent of missing values";
Title2 "Unprocessed merged data";
run; 

/*Check duplicate data*/
Proc sort data=FAA dupout=duplicate nodupkey;
by aircraft no_pasg speed_ground speed_air height pitch distance;
run;

/*Remove duplicate data*/
Proc sort data=FAA out=FAA_unique nodupkey;
by aircraft no_pasg speed_ground speed_air height pitch distance; /* Since there is no duration column in FAA2, I am ignoring that column here*/
run;

/*Check for summary statistics again*/
Title1 "Summary Statistics";
Title2 "Merged data : Unique records";
options nolabel;
PROC Means DATA=FAA_unique N nmiss MIN MAX MEAN MEDIAN STDDEV RANGE;
  VAR duration no_pasg speed_ground speed_air height pitch distance;
RUN ; 
PROC Means DATA=FAA_unique noprint;
  output out=missings_unique (drop=_type_ _FREQ_) nmiss= ;
RUN ; 
proc print data=missings_unique;

proc transpose data=missings_unique 
               out= missings_unique;
run;
proc print data= missings_unique;
run;
Data FAA_missing_unique;
 set missings_unique (rename=(_NAME_=Variable));
 percent_missing=(COL1/850)*100;
 drop COL1;
run;
proc print data=faa_missing_unique;
Title1 "Percent of missing values";
Title2 "Merged data : Unique records";
run; 

PROC univariate data=faa_unique;
Run;   /*Check for distribution and abnormal values*/

/*percent of abnormal values*/
Data FAA_unique_clean;
Set FAA_unique;
IF duration < 40 and duration ^=.  Then duration_abnormal = 1; 
IF duration >= 40 Then duration_abnormal = 0;
IF height < 6 and height ^=.  THEN height_abnormal = 1;
ELSE height_abnormal = 0;
IF 0 < speed_ground < 30 or speed_ground > 140 Then speed_ground_abnormal = 1;
ELSE speed_ground_abnormal = 0;
IF 0 < speed_air < 30 or speed_air > 140 then speed_air_abnormal = 1;
ELSE speed_air_abnormal = 0;
IF distance > 6000 then OverRun = 1;
ELSE OverRun = 0;
Run;
PROC print data=FAA_unique_clean;
Run;
proc summary data= faa_unique_clean;
var duration_abnormal speed_ground_abnormal speed_air_abnormal height_abnormal OverRun;
output out=total (drop=_type_ _FREQ_) sum=;
run;
proc transpose data = total 
               out = total;
run;
proc print data = total;
run;
Data total_abPCN;
 set total;
 rename _NAME_=Variable; 
 percent_abnormal = (COL1/850)*100;
 drop COL1;
run;
proc print data = total_abPCN;
Title "Percentage of abnormal values";
run;

/*Delete abnormal observations*/
Data FAA_unique_clean;
Set FAA_unique;
IF duration < 40 and duration ^=.  then delete; 
IF height < 6 and height ^=.  then delete;
IF speed_ground < 30 and speed_ground ^=.  then delete;
IF speed_ground > 140 then delete;
IF speed_air < 30 and speed_air ^=.  then delete;
IF speed_air > 140 then delete;
IF distance > 6000 then delete;
Run;
PROC print data = FAA_unique_clean;
Run;
proc summary data = faa_unique_clean;
var duration no_pasg speed_ground speed_air height pitch distance;
run;

Title1 "Summary Statistics";
Title2 "Clean data_Final";
options nolabel;
PROC Means DATA = FAA_unique_clean N nmiss MIN MAX MEAN MEDIAN STDDEV RANGE;
  VAR duration no_pasg speed_ground speed_air height pitch distance;
RUN ; 
PROC Means DATA=FAA_unique_clean noprint;
  output out=missings_unique_clean (drop=_type_ _FREQ_) nmiss= ;
RUN ; 
proc print data=missings_unique_clean;

proc transpose data=missings_unique_clean 
               out= missings_unique_clean;
run;
proc print data= missings_unique_clean;
run;
Data FAA_missing_unique_clean;
 set missings_unique_clean (rename=(_NAME_=Variable));
 percent_missing=(COL1/831)*100;
 drop COL1;
run;
proc print data=faa_missing_unique;
Title1 "Percent of missing values : data_Final";
run; 

PROC MEANS data = faa_unique_clean T PRT ;
VAR speed_air distance; /*normality check*/
Run;

/*Check for differences between aircraft models*/
Title1 "Summary Statistics";
Title2 "Clean data_Final";
options nolabel;
PROC Means DATA = FAA_unique_clean N nmiss MIN MAX MEAN MEDIAN STDDEV RANGE;
  VAR duration no_pasg speed_ground speed_air height pitch distance;
  By aircraft;
RUN ;
