/* Section 3 of the CECL project: LGD transforms and the linear regression on the logit of LGD.
   bankdata.lgd comes from the stand-in data in autoexec.sas (the PROC IMPORT of lgd.csv is replaced). */

data mylgd ;
	set bankdata.lgd;
	y_logistic=log(lgd_time/(1-lgd_time));
	y_probit=probit(lgd_time);
	lnrr=log(1-lgd_time);
run;

/*LGD: Linear Regression with various combinations of the model, this appears 
to be most optimal*/
proc reg data=bankdata.lgd;
	model y_logistic = event purpose1 LTV;
	output out = bankdata.lgd
           p = predicted_value;
run;
