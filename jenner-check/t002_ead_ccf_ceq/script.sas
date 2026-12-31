/* Section 4 of the CECL project: EAD data prep, CCF/CEQ and the two regressions.
   work.mortgage_mod comes from the stand-in data in autoexec.sas. */
/* Data Prep */
proc sort data=work.mortgage_mod;
	by id time;
run;

%let precision=1e-6;
data ead (drop=diff_limit_drawn);
	set work.mortgage_mod;
	by id time;
	array x(*) lag1-lag4;
	/* Define lag variables - time period is quarterly*/
	lag1=LAG1(balance_time);
	lag2=LAG2(balance_time);
	lag3=LAG3(balance_time);
	lag4=LAG4(balance_time);
	limit=balance_orig_time;
	drawn=lag4;
	exposure=balance_time;
	if drawn EQ .
		or limit EQ .
		or exposure EQ .
		or exposure EQ 0 then delete;
		
	/*Cap Exposure bound */
	if exposure > limit then
		exposure=limit;
	if drawn > limit then
		drawn=limit;
	
	/*Credit Conversion Factor - CCF */
	diff_limit_drawn=limit-drawn;
	if (abs(diff_limit_drawn)>&precision) then
		CCF=(exposure-drawn)/diff_limit_drawn;
	else
		CCF=0;

	/*CEQ - credit equivalent */
	if (limit > &precision) then
		CEQ=(exposure-drawn)/limit;
	else
		CEQ=0;
run;

data ead2;
	set ead;
	where drawn NE .
		and limit NE .
		and exposure NE .
		and exposure NE 0;
run;


proc means data=ead2 p1 p99;
	var CCF CEQ;
run;

data ead_default;
	set ead2;
	where default_time=1;
	if CCF <= -18.05 then CCF=-18.05;
	else if CCF >= 0.99 then CCF=0.99;
	if CEQ <= -0.13 then CEQ=-0.13;
	else if CEQ >=0.103 then CEQ=0.103;
run;


/*Check Histogram */
proc univariate data=ead_default;
	var CCF CEQ;
	histogram;
run;

/* CCF Model */
proc reg data=ead_default;
	model CCF=LTV_time;
run;

/* CEQ Model */
proc reg data=ead_default;
	model CEQ=LTV_time;
run;
