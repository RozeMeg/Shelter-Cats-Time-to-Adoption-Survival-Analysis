/* Simulated cats data (100 rows) with the same variable names as the analysis file. */
data cats;
  call streaminit(1);
  array pc[6] $8 _temporary_ ('BLACK' 'BROWN' 'GRAY' 'TAN' 'WHITE' 'OTHER');
  do i = 1 to 100;
    animalid = 100000 + i*37;
    stray = (rand('uniform') < 0.4);
    primarycolor = pc[ceil(6*rand('uniform'))];
    gender = choosec(ceil(3*rand('uniform')),'FEMALE','MALE','UNKNOWN');
    tte = 1 + floor(rand('exponential')*20);
    adopted = (rand('uniform') < 0.8);
    output;
  end;
  drop i;
run;

/* The model and OUTPUT statement exactly as in the analysis file (lines 32-58). */
proc phreg data = cats plots(overlay) = survival;
*set reference group to 0;
class stray(ref = '0') primarycolor(ref = 'OTHER') gender(ref = 'FEMALE');
model tte*adopted(0) = stray primarycolor gender stray*primarycolor stray*gender primarycolor*gender/ties = breslow rl;
*variables for diagnostics;
*apparently I have to make residual variables for every combination of the factor interactions;
OUTPUT OUT=outp 
survival=survival XBETA=xb   LOGSURV=snell
RESMART=mart
RESDEV=dev 
DFBETA=dfbetstray dfbetblack dfbetbrown dfbetgray dfbettan dfbetwhite dfbetmale dfbetunknown dfbetstrayblack 
dfbetstraybrown dfbetstraygray dfbetstraytan dfbetstraywhite dfbetstraymale dfbetstrayunk dfbetblackmale 
dfbetblackunk dfbetbrownmale dfbetbrownunk dfbetgraymale dfbetgrayunk dfbettanmale dfbettanunk dfbetwhitemale   
dfbetwhiteunk
WTRESSCH =resschstray  resschblack resschbrown resschgray resschtan resschwhite resschmale resschunknown 
resschstrayblack resschstraybrown resschstraygray resschstraytan resschstraywhite resschstraymale
resschstrayunk resschblackmale resschblackunk resschbrownmale resschbrownunk resschgraymale  resschgrayunk
resschtanmale resschtanunk resschwhitemale resschwhiteunk
LMAX=lmax
RESSCO=ressco;
run;

/* Names of the y variables used by the 25 scatter statements for the weighted
   Schoenfeld residuals: "before" is the analysis file as written (lines 359-457),
   "after" is the same list with the four names corrected. */
data plotted;
  length version $6 y $20;
  infile datalines dsd;
  input version $ y $;
  y = upcase(y);
datalines;
before,resschstray
before,resschblack
before,resschbrown
before,resschgray
before,resschtan
before,resschwhite
before,resschmale
before,resschunk
before,resschstrayblack
before,resschstraybrown
before,resschgray
before,resschtan
before,resschwhite
before,resschstraymale
before,resschstrayunk
before,resschblackmale
before,resschblackunk
before,resschbrownmale
before,resschbrownunk
before,resschgraymale
before,resschgrayunk
before,resschtanmale
before,resschtanunk
before,resschwhitemale
before,resschwhiteunk
after,resschstray
after,resschblack
after,resschbrown
after,resschgray
after,resschtan
after,resschwhite
after,resschmale
after,resschunknown
after,resschstrayblack
after,resschstraybrown
after,resschstraygray
after,resschstraytan
after,resschstraywhite
after,resschstraymale
after,resschstrayunk
after,resschblackmale
after,resschblackunk
after,resschbrownmale
after,resschbrownunk
after,resschgraymale
after,resschgrayunk
after,resschtanmale
after,resschtanunk
after,resschwhitemale
after,resschwhiteunk
;
run;

proc contents data=outp out=outpvars(keep=name) noprint; run;
data outpvars; length y $20; set outpvars; y = upcase(name); keep y; run;
proc sort data=outpvars; by y; run;
proc sort data=plotted; by y; run;

data check;
  merge plotted(in=p) outpvars(in=v);
  by y;
  if p;
  found = v;
run;

proc sql;
  title "Schoenfeld residual plots: scatter statements, by version";
  select version,
         count(*) as scatter_statements,
         sum(found=0) as variable_not_found
    from check
    group by version;
  title "Distinct existing residual variables drawn, by version";
  select version, count(*) as distinct_residuals_drawn
    from (select distinct version, y from check where found=1)
    group by version;
  title "Variable named in the before list that does not exist";
  select distinct y from check where version='before' and found=0;
  title "Residual variables saved by the OUTPUT statement but never plotted, by version";
  select v.version, count(*) as never_plotted
    from (select distinct version from plotted) as v,
         (select y from outpvars where y like 'RESSCH%') as o
    where o.y not in (select y from plotted where version = v.version)
    group by v.version;
quit;
