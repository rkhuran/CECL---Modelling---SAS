options obs=100; /* cap input rows for the captured run */

/* stand-in for bank_data/lgd.csv: 60 defaulted loans */
libname bankdata '.';
data bankdata.lgd;
	do i=1 to 60;
		lgd_time=0.05+mod(i*37,85)/100;
		event=mod(i,4);
		purpose1=(mod(i,3)=0);
		LTV=40+mod(i*11,70);
		y_logistic=log(lgd_time/(1-lgd_time));
		output;
	end;
	drop i;
run;
