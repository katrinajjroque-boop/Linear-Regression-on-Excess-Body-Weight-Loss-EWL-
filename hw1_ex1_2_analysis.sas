/* =============================================================================
   STAT 410 - Homework 1, Exercise 1.2
   Linear regression: effect of drug, age, and gender on excess weight loss
   ============================================================================= */

/* ---- 1. Load data ---- */
data weight_loss;
  input drug$ age gender$ EWL @@;
  datalines;
A 49 F 14.2  A 54 M 25.4  A 37 F 14.1  A 43 F 20.0
A 57 M 11.7  A 48 M 16.6  A 34 F 15.9  A 51 F 17.4
A 54 F 22.8  A 45 F 16.7  A 36 M 12.7  A 57 M 15.0
A 44 M 8.4   A 56 M 11.2  A 44 M 17.3  A 47 M 20.5
A 44 F 6.7   B 52 F 29.4  B 51 M 21.9  B 44 F 23.6
B 53 F 23.8  B 55 M 7.4   B 30 F 23.1  B 47 M 16.8
B 26 M 14.1  B 56 F 24.6  B 28 F 17.8  B 34 M 27.8
B 43 M 10.6  B 55 M 26.8  B 52 F 15.7  B 54 F 23.7
;
run;

/* ---- 2. Check normality of the response ---- */
proc univariate data=weight_loss;
  var EWL;
  histogram / normal;
run;

/* ---- 3. Fit the model (reference levels: drug A, gender M) ---- */
proc genmod data=weight_loss;
  class drug(ref="A") gender(ref="M");
  model EWL = drug age gender / dist=normal link=identity;
run;

/* ---- 4. Overall fit: intercept-only model for likelihood ratio test ---- */
proc genmod data=weight_loss;
  model EWL = / dist=normal link=identity;
run;

/* Log-likelihoods below are copied from the two PROC GENMOD outputs above:
   intercept-only = -102.6326, full model = -98.4395 */
data deviance_test;
  deviance = -2*(-102.6326 - (-98.4395));
  pvalue   = 1 - probchi(deviance, 3);
run;
proc print data=deviance_test noobs; run;

/* ---- 5. Prediction: 35-year-old male on drug A ---- */
data prediction;
  input drug$ age gender$;
  datalines;
A 35 M
;
run;

data weight_loss_pred;
  set weight_loss prediction;
run;

proc genmod data=weight_loss_pred;
  class drug(ref="A") gender(ref="M");
  model EWL = drug age gender / dist=normal link=identity;
  output out=outdata p=pEWL;
run;

proc print data=outdata (firstobs=33) noobs;
  var pEWL;
run;
