/********************************************************************************/
	/*Directory :
	Author: Juny Maria John									Date: 14/04/23	
	Title:	P2743266-CODE.sas							Version: 1.0		
	Email: P2743266@my365.dmu.ac.uk						Course: IMAT5168	
	Purpose:To use SAS to examine the effect of region, institution type, institution size and year on GLH per learner.  
           To conduct a suitable analysis to determine by institution type and by size, the effect of region and year on GLH per learner.																		*/

/*Input data file -----------------
IMAT5168-FE.csv
IMAT5168-6FORM.csv  
 
/* Input variables -----------------------------
Institute_Type = Institution Type (Character variable)
Region = Region (Character variable)
Total_GLH_Year_1 = Total Guided Learning Hours for Year 1 
Learners_1 = Total Learners for Year 1 
Total_GLH_Year_2 = Total Guided Learning Hours for Year 2 
Learners_2 =Total Learners for Year 2 
Total_GLH_Year_3 = Total Guided Learning Hours for Year 3 
Learners_3 =Total Learners for Year 3
*/

/*  Created variables -------------------------------------
Total_GLH = Total count of Guided Learning Hours across all years
Average_Total_GLH = Average of Total count of Guided Learning Hours across all years
Total_Learners = Total count of Learners all years
Total_GLH_Per_Learners_1 = Total Guided Learning Hours Per Learner for year 1 
Total_GLH_Per_Learners_2 = Total Guided Learning Hours Per Learner for year 2
Total_GLH_Per_Learners_3 = Total Guided Learning Hours Per Learner for year 3
Average_GLH_Per_Learner = Average of Guided Learning Hours Per Learner for all years 
Institute_Size = Institute Size (Character variable)
Year_id = Year ID
Total_GLH_Per_Learner = Transposed Guided Learning Hours per Learner
Year = Year(Not Successive years but here assumed as X = 1,2,3 )

/*  Declaring macro variables ------------------------------------------
%let cont_Total_GLH_Per_Learner = Total_GLH_Per_Learner;
%let cat_Institute = Institute_Type;
%let cat_Region = Region;
%let cat_Institute_Size = Institute_Size; 
%let cat_Year= Year;

********************************************************************************/

/*****************************************************************/
/************************  DATA PREPROCESSING  *******************/
/*** Import raw Sixform & FE Institute csv files for Analysis ****/
/*****************************************************************/

/*filelocation*/
filename FE 'IMAT5168-FE.csv';

data sixform_original;
	infile 'IMAT5168-6FORM.csv' delimiter = ',' MISSOVER DSD lrecl=32767 firstobs=2;

	/*customize the way that data is displayed in output*/
	format Institute_Type $32.;
	format Region $32.;
	format Total_GLH_Year_1 best8.;
	format Learners_1 best8.;
	format Total_GLH_Year_2 best8.;
	format Learners_2 best8.;
	format Total_GLH_Year_3 best8.;
	format Learners_3 best8.;

	/*specifies the column in the file that should be read*/
	input	Institute_Type	: $32.
		Region			: $32.
		Total_GLH_Year_1
		Learners_1
		Total_GLH_Year_2
		Learners_2
		Total_GLH_Year_3
		Learners_3;
run;

/*Checking the contents*/
ods exclude enginehost;
proc contents data=sixform_original order=varnum;
title 'SIXFORM- CONTENTS';
run;
ods select all;

data furthereducation_original;
	LENGTH 
		Institute_Type $32
		Region $ 32
		Total_GLH_Year_1 8
		Learners_1 8
		Total_GLH_Year_2 8
		Learners_2 8
		Total_GLH_Year_3 8
		Learners_3 8;

	FORMAT
		Institute_Type $CHAR32. 
		Region $CHAR32.
		Total_GLH_Year_1 best8. 
		Learners_1 best12. 
		Total_GLH_Year_2 best8. 
		Learners_2 best8. 
		Total_GLH_Year_3 best8. 
		Learners_3 best8.;

	INFILE FE
		lrecl=108
		encoding= "WLATIN1"
		termstr= CRLF
		dlm=','
		missover
		dsd
		firstobs=2;

	INPUT	Institute_Type	: $32.
		Region			: $32.
		Total_GLH_Year_1 : BEST8.
		Learners_1 : BEST8.
		Total_GLH_Year_2 :BEST8.
		Learners_2:BEST8.
		Total_GLH_Year_3:BEST8.
		Learners_3:BEST8.
	;
run;

/*Checking the contents*/
ods exclude enginehost;
proc contents data=furthereducation_original order=varnum;
title 'FE - CONTENTS';
run;
ods select all;


/*****************************************************************/
/************************  DATA CLEANING  ************************/
/******************** Modifying Raw CSV files ********************/
/*****************************************************************/

/*Cleaning Sixthform based on Institute_type - retaining Sixform Institute only */
data sixform;
	set sixform_original;
	if (Institute_Type ^= 'Sixth Form College') then delete;
run;

/*Printing table to check contents*/
proc print data=sixform;
title 'SIX FORM INSTITUIONS';
run;

/*Cleaning Sixthform based on Institute_type - removing Sixform Institute only */
data sixform_total;
	set sixform_original;
	if Institute_Type = 'Sixth Form College' then delete;
run;

/*Renaming column-Region and dropping blank column*/
data sixform_total_format;
	set sixform_total (rename= (Institute_Type = Region)drop=Region);
	if Region ='Total' then delete;
run;

/*Printing table to check contents*/
proc print data=sixform_total_format;
title 'SIXFORM - REGIONS DETAILS';
run;

/*Cleaning FE based on Institute_type - retaining FE Institute only */
data furthereducation;
	set furthereducation_original;
	if Region='' then delete;
run;

/*Printing table to check contents*/
proc print data=furthereducation;
title 'FE INSTITUIONS';
run;

/*Cleaning FE based on Institute_type - removing FE Institute only */
data furthereducation_total;
	set furthereducation_original;
	if Institute_Type = 'FE College' then delete;
run;

/*Renaming column-Region and dropping blank column*/
data furthereducation_total_format;
	set furthereducation_total (rename= (Institute_Type = Region)drop=Region);
run;

/*Printing table to check contents*/
proc print data=sixform_total_format;
title 'FE - REGIONS DETAILS';
run;

/*Combining datasets- Sixform and FE Insitution*/
data merged_combined_data;
	merge sixform furthereducation;
	by Institute_Type;
run;

/*Checking the contents*/
ods exclude enginehost;
proc contents data=merged_combined_data order=varnum;
title 'MERGED SIXFORM & FE - CONTENTS';
run;
ods select all;

/*Adding Institute_Size Category to the merged Sixform and FE Insitution*/
data combined_data_size;
	set merged_combined_data;

	/*Formatting columns holding GLH per learners across years and its average */
	format   Total_GLH Average_Total_GLH Total_Learners Total_GLH_Per_Learners_1 Total_GLH_Per_Learners_2 Total_GLH_Per_Learners_3 Average_GLH_Per_Learner 15.2;
	
	/*Creating new column for category- Institute Size*/
	format 'Institute_Size'n $32.;

	/*Calculations to obtain Total & Average GLH ,GLH &  Average per learners and Total Learners*/
	Total_GLH = Total_GLH_Year_1 +Total_GLH_Year_2+Total_GLH_Year_3;
	Average_Total_GLH =(Total_GLH_Year_1 +Total_GLH_Year_2+Total_GLH_Year_3)/3;
	Total_Learners = 	Learners_1 + Learners_2 + Learners_3;

	Total_GLH_Per_Learners_1 = Total_GLH_Year_1 / Learners_1;
	Total_GLH_Per_Learners_2 = Total_GLH_Year_2 / Learners_2;
	Total_GLH_Per_Learners_3 = Total_GLH_Year_3 / Learners_3;
	Average_GLH_Per_Learner =Total_GLH/Total_Learners;

	/*Comparing the Total GLH and segregating to categories*/
	if Average_Total_GLH > 3000000 then Institute_Size = "Large";
	else if Average_Total_GLH > 2000000 and Average_Total_GLH <= 3000000 then Institute_Size = "Large-medium";
	else if Average_Total_GLH > 1000000 and Average_Total_GLH <= 2000000 then Institute_Size = "Medium";
	else if Average_Total_GLH > 500000 and Average_Total_GLH <= 1000000 then Institute_Size = "Small-medium";
	else Institute_Size = "Small";
run;

/*Sorting data based on Average Total GLH*/
proc sort data=combined_data_size;
	by Average_Total_GLH;
run;

/*Printing table with Institution Size to check contents*/
proc print data=combined_data_size;
title 'SIXFORM & FE INSTITUTIONS';
run;

/*Checking the contents*/
ods exclude enginehost;
proc contents data=combined_data_size order=varnum;
title 'SIXFORM & FE INSTITUTIONS - CONTENTS';
run;
ods select all;

/**************** to cleaning data for analysis ******************/
/*****************************************************************/

/* Checking missing value based on Institution Type and region */
proc freq data=combined_data_size;
	tables Institute_Type*Region / missing;
	tables Institute_Type Region / missing;
	title 'FREQUENCY OF MISSING VALUES BASED ON INSTITUTE TYPE & REGION';
run;

/*Checking for outliers - Here using box plot */
proc sgplot data=combined_data_size;
	vbox Average_GLH_Per_Learner / category=Institute_Type group= Region;
	keylegend;
	title 'DISTRIBUTION OF GLH PER LEARNER VS INSTITUTE TYPE';
run;

/*****************************************************************/
/*********************  HANDLING MISSING VALUES  *****************/
/******** Deleting missing values but retaining outliers *********/
/*****************************************************************/

/*Cleaning columns with missing data*/
data cleaned_combined_data_size;
	set combined_data_size;
	if Total_GLH_Year_1='.' then delete;
	if Total_GLH_Year_3='.' then delete;
run;

/*Printing table with Institution Size to check contents */
proc print data=cleaned_combined_data_size;
title 'SIXFORM & FE INSTITUTIONS - CLEANED';
run;

/*Prove missing values is deleted*/
ods noproctitle;
title 'CHECK MISSING VALUES IN SIXFORM & FE INSTITUTIONS';

/*Checking missing values based on institute_type , size and region */
proc means data= cleaned_combined_data_size n nmiss min q1 median q3 max range;
	class Institute_Type Institute_Size Region;
	var Average_GLH_Per_Learner;
run;
title;
ods proctitle;


/*****************************************************************/
/***********************  FEATURE ENGINEERING  *******************/
/*************  Extracting Year from existing column  ************/
/*****************************************************************/

/*Sorting data in default setting(descending) */
proc sort data=cleaned_combined_data_size;
	by Institute_Size;
run;

/*Printing table sorted with Institution Size to check contents*/
proc print data=cleaned_combined_data_size;
title 'SORTING SIXFORM & FE INSTITUTIONS BASED ON INSTITUTE SIZE';
run;

/*Declaring year variable and assigning ID */
data year_complete_combined_data;
	set cleaned_combined_data_size;
	/*Declaring ID to variable*/
	Year_id = _n_;
run;

/*Transposing the columns of Total_GLH_Per_Learners_X to rows along with ID*/
proc transpose data= year_complete_combined_data out= Year_id_table;
	by Year_id;
	var Total_GLH_Per_Learners_1 Total_GLH_Per_Learners_2 Total_GLH_Per_Learners_3;
run;

/*Sorting table based on the Year_id and _NAME_*/
proc sort data=Year_id_table;
	by Year_id _NAME_;
run;

/*Extract numerical value from the column _NAME_ to obtain Year - Here considered as 1 2 3 */
data extract_year;
	set Year_id_table;
	*format 'Year'n $32.;
	Year = input(substr(_NAME_,24), best.);
run;

/*Removing the _NAME_ column and renaming column Total_GLH_Per_Learner */
data cleaned_year;
	set extract_year;
	rename COL1 = Total_GLH_Per_Learner;
	drop _NAME_;
run;

/*Merge the feature engineered variables to final dataset(transposed) */
data final_Institution_data;
	merge year_complete_combined_data cleaned_year;
	by Year_id;
	drop  Total_GLH_Per_Learners_1 Total_GLH_Per_Learners_2 Total_GLH_Per_Learners_3;
run;

/*Printing Final dataset for Analysis*/
proc print data=final_Institution_data;
title 'COMPLETE INSTITUTION DATASET - SIXFORM AND FE INSTITUTE';
run;

/*Checking the Final Dataset before Analysis*/
proc contents data= final_Institution_data;

/*****************************************************************/

/*Declaring macro variables */
%let cont_Total_GLH_Per_Learner = Total_GLH_Per_Learner;
%let cat_Institute = Institute_Type;
%let cat_Region = Region;
%let cat_Institute_Size = Institute_Size; 
%let cat_Year= Year;

/*********************************************************************/

proc sort data=final_Institution_data;
	by  Region Year;
run;
proc print data=final_Institution_data;
title 'EFFECTS OF REGION & YEAR ON GLH PER LEARNER';
run;

/*Here will obtain the mean of each region w.r.t year*/
proc means 
	data= final_Institution_data;
	var &cont_Total_GLH_Per_Learner.;
	by &cat_Region. &cat_Year.;
	output out=means mean=mean;
run;

/*Inorder to create a profile plot */
/*From plot, can understand 2nd and 3rd year have interaction*/
/*This validated in regression test for year*/
proc gplot 
	data=means;
	plot mean*&cat_Region.=&cat_Year.
		/ 	vaxis = 100 to 550 by 50
	;
	symbol i=join;
run;

/*proc glm using interaction term*/
proc glm 
	data= final_Institution_data;
	class &cat_Region. &cat_Year.;
	model &cont_Total_GLH_Per_Learner.=&cat_Region. &cat_Year. &cat_Region.*Year;
	lsmeans &cat_Region. &cat_Year. &cat_Region.*&cat_Year.;
	output out=interact p=predicted r=residual;
run;
/*For checking the interaction b/w Region*Year- if p>0.05- there is no interaction*/
/*Since Region*Year p value is 1.000; we need not include the interaction term*/
/*Therefore modelling done without interaction term.*/

/*proc glm without including interaction term*/
proc glm 
	data= final_Institution_data;
	class &cat_Region. &cat_Year.;
	model &cont_Total_GLH_Per_Learner.=&cat_Region. &cat_Year.; 
	means &cat_Region. /lsd;
	means &cat_Year. /lsd;
	output out=nointeract p=predicted r=residual;
run;
/*Now checking the influence of Year and Region seperately*/
/*For Region:p is .0001 which is much less than 0.05 - evidence of strong influence on GLH Per Learner*/
/*For Year: p is 0.0283 which is much higher than Region's p Therefore much lesser influence on GLH PEr Learner*/

/* if you use proc glm alone, the program does not terminate so use 'quit;' here */
proc univariate 
	data=nointeract plot normal;
	var residual;
	histogram /normal;
	qqplot /normal(mu=est sigma=est);
run;
/*Result : We can conclude- The Region and Year together does not affect GLH Per Learner.
The Region has a stronger impact on GLH Per Learner as compared to the year*/
