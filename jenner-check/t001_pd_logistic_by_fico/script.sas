/* Sections 1-2 of the CECL project: FICO segments and the PD logistic models.
   The PROC IMPORT of mortgage.csv is replaced by the stand-in data in autoexec.sas. */
/* Sorting and adding two extra variables to the original data as below */
PROC sort DATA=BankData.mortgage;
	by id time;
RUN;

/*Two new calculated variables to the original data
 - Loan Age (current time - origination time) and 
 - HPI change to base of 100  */

data mortgage_mod;
	set bankdata.mortgage;
	loan_age = time-orig_time;
	hpi_change =hpi_time-100;
run;

/*-----------------------Section 1-------------------------------------
Clustering of Mortgage loans based upon FICO score */

data mortgage_superprime mortgage_prime  mortgage_subprime;
	set work.mortgage_mod;
	if FICO_ORIG_TIME >= 740 then output mortgage_superprime;
	else if FICO_ORIG_TIME >= 640 then output mortgage_prime;
	else output mortgage_subprime;
run;

/*-----------------------Section 2---------------------------------
PD Model*/
/*---------------- Section 2.1------------------*/
/* SuperPrime 
Input variables considered are 
1. LTV_Time
2. Loan_Age (this is transformed paramter = current time - origin
3. hpi_change (this has changed to level 100
*/

/* Champion Model - Logistic model, both have same AIC but variables 
had acceptable p-value*/
proc logistic data = work.mortgage_superprime descending;
	model default_time = LTV_time loan_age hpi_change /link=logit;
	output out = logis predprob=(individual);
run;

/* Challenger model - Logistic model with addition REtype_SF_orig_time
Here Single Family Original time coffecint has high value*/
proc logistic data = work.mortgage_superprime descending;
	model default_time = LTV_time loan_age REtype_SF_orig_time hpi_change /link=logit;
run;

/*---------------- Section 2.2------------------*/
/* Prime 
Input variables considered are 
1. LTV_Time
2. interest_rate_time
3. loan_age
3. uer_time (Unemployement has been added to the analysis)
*/

/* Champion Model - Logistic model, both have same AIC but variables 
had acceptable p-value*/
proc logistic data = work.mortgage_prime descending;
	model default_time = LTV_time interest_rate_time loan_age uer_time /link=logit;
	output out = logis predprob=(individual);
run;

/* Challenger model - Logistic model with addition REtype_SF_orig_time
Here Single Family Original time coffecint has high value*/
proc logistic data = work.mortgage_prime descending;
	model default_time = LTV_time interest_rate_time REtype_SF_orig_time uer_time /link=logit;
run;
/*---------------- Section 2.3------------------
SubPrime 
Input variables considered are 
1. LTV_Time
2. interest_rate_time
3. uer_time (Unemployement has been added to the analysis)
*/

/* Champion Model - Logistic model, both have same AIC but variables 
had acceptable p-value*/
proc logistic data = work.mortgage_subprime descending;
	model default_time = LTV_time interest_rate_time uer_time /link=logit;
	output out = logis predprob=(individual);
run;

/* Challenger model - Logistic model with addition REtype_SF_orig_time
Here Single Family Original time coffecint has high value*/
proc logistic data = work.mortgage_subprime descending;
	model default_time = LTV_time interest_rate_time REtype_SF_orig_time uer_time/link=logit;
run;

