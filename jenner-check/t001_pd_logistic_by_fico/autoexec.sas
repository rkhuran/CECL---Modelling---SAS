options obs=100; /* cap input rows for the captured run */

/* stand-in for bank_data/mortgage.csv: 90 loan-quarters, 30 loans, 3 quarters each */
libname BankData '.';
data BankData.mortgage;
	do i=1 to 90;
		id=int((i-1)/3)+1;
		time=mod(i-1,3)+20;
		orig_time=15+mod(id,5);
		FICO_ORIG_TIME=560+mod(id*37,260);
		LTV_time=50+mod(id*13+time*7,60);
		hpi_time=95+mod(id*3+time,15);
		interest_rate_time=3+mod(id*7+time,50)/10;
		uer_time=4+mod(id*5+time,40)/10;
		REtype_SF_orig_time=(mod(id,3)=0);
		default_time=(mod(id*17+time*5,10)/10 < (LTV_time-50)/130);
		output;
	end;
	drop i;
run;
