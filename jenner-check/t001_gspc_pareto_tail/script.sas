*2;

*Se importa datele dintr-un fisier de tip csv;

/* Inline sample of "^GSPC (2).csv" (Date, Close) replaces the PROC IMPORT of the local file. */
data date;
infile datalines;
input Date :yymmdd10. Close;
format Date yymmdd10.;
datalines;
2016-06-01 2099.330078
2016-06-02 2105.260010
2016-06-03 2099.129883
2016-06-06 2109.409912
2016-06-07 2112.129883
2016-06-08 2119.120117
2016-06-09 2115.479980
2016-06-10 2096.070068
2016-06-13 2079.060059
2016-06-14 2075.320068
2016-06-15 2071.500000
2016-06-16 2077.989990
2016-06-17 2071.219971
2016-06-20 2083.250000
2016-06-21 2088.899902
2016-06-22 2085.449951
2016-06-23 2113.320068
2016-06-24 2037.410034
2016-06-27 2000.540039
2016-06-28 2036.089966
2016-06-29 2070.770020
2016-06-30 2098.860107
2016-07-01 2102.949951
2016-07-05 2088.550049
2016-07-06 2099.729980
2016-07-07 2097.899902
2016-07-08 2129.899902
2016-07-11 2137.159912
2016-07-12 2152.139893
2016-07-13 2152.429932
2016-07-14 2163.750000
2016-07-15 2161.739990
2016-07-18 2166.889893
2016-07-19 2163.780029
2016-07-20 2173.020020
2016-07-21 2165.169922
2016-07-22 2175.030029
2016-07-25 2168.479980
2016-07-26 2169.179932
2016-07-27 2166.580078
2016-07-28 2170.060059
2016-07-29 2173.600098
2016-08-01 2170.840088
2016-08-02 2157.030029
2016-08-03 2163.790039
2016-08-04 2164.250000
2016-08-05 2182.870117
2016-08-08 2180.889893
2016-08-09 2181.739990
2016-08-10 2175.489990
2016-08-11 2185.790039
2016-08-12 2184.050049
2016-08-15 2190.149902
2016-08-16 2178.149902
2016-08-17 2182.219971
2016-08-18 2187.020020
2016-08-19 2183.870117
2016-08-22 2182.639893
2016-08-23 2186.899902
2016-08-24 2175.439941
2016-08-25 2172.469971
2016-08-26 2169.040039
2016-08-29 2180.379883
2016-08-30 2176.120117
2016-08-31 2170.949951
2016-09-01 2170.860107
2016-09-02 2179.979980
2016-09-06 2186.479980
2016-09-07 2186.159912
2016-09-08 2181.300049
2016-09-09 2127.810059
2016-09-12 2159.040039
2016-09-13 2127.020020
2016-09-14 2125.770020
2016-09-15 2147.260010
2016-09-16 2139.159912
2016-09-19 2139.120117
2016-09-20 2139.760010
2016-09-21 2163.120117
2016-09-22 2177.179932
2016-09-23 2164.689941
2016-09-26 2146.100098
2016-09-27 2159.929932
2016-09-28 2171.370117
2016-09-29 2151.129883
2016-09-30 2168.270020
2016-10-03 2161.199951
2016-10-04 2150.489990
2016-10-05 2159.729980
2016-10-06 2160.770020
2016-10-07 2153.739990
2016-10-10 2163.659912
2016-10-11 2136.729980
2016-10-12 2139.179932
2016-10-13 2132.550049
2016-10-14 2132.979980
2016-10-17 2126.500000
2016-10-18 2139.600098
2016-10-19 2144.290039
2016-10-20 2141.340088
;
run;

*Calculam randamentele în forma logaritmica;

proc sort data=date;by date;
data date;set date;
logprice=log (close);
logreturn=logprice-lag (logprice);
run;

*Se afi?eaza indicatorii distributiei ?i histograma randamentelor;
proc univariate data=date;
var logreturn;
histogram;
run;
quit;

data date_negativ;set date;
if logreturn<0;
x=-logreturn;

proc univariate data=date_negativ;
var x;
histogram;
run;



proc means data=date noprint;
output out=medii p10(logreturn) =q10 n(logreturn) =n mean(logreturn)=mu std(logreturn)=std;
run;

data date; if _n_=1 then set medii;set date;
run;

*Estimam func?ia de reparti?ie empirica;
proc sort data=date;by logreturn;
data date;set date;
if logreturn ne . then p=1/n;
run;

data date;set date;
f_rep+p;
run;

*Se afiseaza graficul functiei de repartitie empirice (EDF);
proc sgplot data=date;
series y=f_rep x=logreturn;
run;
quit;

*Selectam doar coada stinga a distributiei, 
cele mai mici 10% dintre valori ?i estimam parametrii distribu?iei Pareto;

data pareto;set date;
if logreturn<q10;


data pareto;set pareto;
x=abs(logreturn);
ln_x=log(x);
ff_rep=1-f_rep;
ln_f_rep=log(f_rep);
run;
proc reg data=pareto outest=parms;
model ln_f_rep=ln_x;
run;
quit;
*In datasetul ‘parms’ se afla valorile estimate pentru alfa si C;

data parms (keep=c alpha);set parms;
alpha=-ln_x;
c=exp(intercept/alpha);
run;


data pareto; if _n_=1 then set parms; set pareto;
run;

data pareto;set pareto;
f_rep_pareto=(c/x)**alpha;
f_rep_normal=1-cdf('normal',x,mu,std);
run;

proc sgplot data=pareto;
series x=x y=f_rep;
series x=x y=f_rep_pareto;
series x=x y=f_rep_normal;
run;

data parms; set parms;
prob=((c/abs(0.05))**alpha);
run;
