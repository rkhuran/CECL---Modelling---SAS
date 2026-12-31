options obs=100; /* cap input rows for the captured run */

/* stand-in for work.mortgage_mod: 10 loans x 9 quarters */
data work.mortgage_mod;
	do id=1 to 10;
		do time=1 to 9;
			balance_orig_time=200000+id*10000;
			balance_time=balance_orig_time*(1-0.03*time)+mod(id*time*977,9000)-4500;
			LTV_time=50+mod(id*13+time*7,60);
			default_time=(mod(id*7+time*3,5)=0);
			output;
		end;
	end;
run;
