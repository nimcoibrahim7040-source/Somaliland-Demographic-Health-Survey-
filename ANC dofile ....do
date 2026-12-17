






*-------------------------------------------------------------------------------
* STEP 0: START FRESH BY DELETING THE OLD, INCORRECT VARIABLE
*-------------------------------------------------------------------------------
* The 'capture' command prevents an error if the variable doesn't exist yet.
capture drop home_delivery


*-------------------------------------------------------------------------------
* STEP 1: CREATE THE CORRECT BINARY DEPENDENT VARIABLE FROM M15
*-------------------------------------------------------------------------------
* Based on your specific codes:
*  - Home delivery (codes 11 and 12) will become 1.
*  - Institutional delivery (codes 21 through 36) will become 0.
*  - All other codes (*), like "Other" (96), will be set to a missing value (.).

recode M15 (11 12 = 1 "Home") (21/36 = 0 "Institutional") (* = .), gen(home_delivery)

* Add a descriptive label to the new variable for clarity.
label variable home_delivery "Home delivery after ANC visit (1=Yes, 0=No)"


*-------------------------------------------------------------------------------
* STEP 2: FILTER THE DATASET TO MATCH THE PAPER'S SAMPLE
*-------------------------------------------------------------------------------
* Keep only women who had 1 or more ANC visits.
* This removes women with 0 visits and those with unknown visits (code 98).

keep if M14 >= 1 & M14 < 98


*-------------------------------------------------------------------------------
* STEP 3: VERIFY THE FINAL, CORRECT RESULT
*-------------------------------------------------------------------------------
* This table should now be clean, showing only "Home" and "Institutional"
* categories for your final analytical sample.

tab home_delivery, missing


drop if missing V001 ,V005 V,013, V025, V106, V158, V159, V190, V501, B11, M13, M14, M15, v024sl

drop if missing V001, V005, V013, V025, V106, V158, V159, V190, V501 B11, M13, M14, M15, v024sl


drop if missing(V501 ,V106 ,V013 ,V190 ,V158 ,V159 ,M14 ,M15 ,M13 ,B11 ,V025 ,v024sl ,V001 ,V005)
keep V501 V106 V013 V190 V158 V159 M14 M15 M13 B11 V025 v024sl V001 V005 home_delivery

egen STRU_CODE=group(V101 V025)

 4. weighting
 gen wt=V005
 svyset V001 [pweight=wt], strata(STRU_CODE)
 
 *5. proportion DV
 tab dv
 tab DV [iw=wt]
 tab  Age [iw=wt]
 tab  Residence [iw=wt]
 tab  Education [iw=wt]
 tab  Marital [iw=wt]
 tab  Region [iw=wt]
 tab  visit_cat [iw=wt]
 tab  wealth_quantile [iw=wt]
 tab  media_exposure [iw=wt]
 tab  community_media_level [iw=wt]
 tab  community_poverty_level [iw=wt]
 
 
 
 
 tab V101 [iw=wt]
 
 
 
 V106 V001 V005 V013 V025 V101 V106 V151 V191 V467D STRU_CODE BORD M15 H1B H11 H43 deworming_status wt
 
***********************************************************************************************************************





* =============================================================================
* Step 1: Create a new variable by recoding the existing one (M14)
* We will call the new variable "visit_cat" (for visit categories)
* =============================================================================

* The recode command is perfect for this.
* (1=1) means the value 1 stays 1.
* (2/4=2) means all values from 2 through 4 become 2.
* (5/max=3) means all values from 5 up to the maximum value in the data become 3.
* gen(visit_cat) creates the new variable named visit_cat in one step.

recode M14 (1=1) (2/4=2) (5/max=3), gen(visit_cat)


* =============================================================================
* Step 2: Add labels to the new variable for clear output
* This makes your tables much easier to read.
* =============================================================================

* First, define the label set. We'll call it "visit_lbl".
label define visit_lbl 1 "1 visit" 2 "2-4 visits" 3 "Above 4 visits"

* Now, apply this label set to our new variable "visit_cat".
label values visit_cat visit_lbl


* =============================================================================
* Step 3: Tabulate the new variable to see the result
* =============================================================================

tab visit_cat




recode V190 (1/2 = 1 "poor") (3 = 2 "middle") (4/5 = 3 "Rich"), generate(wealth_quantile)
 
 
 *****************************************************************************************************
 
 generate byte media_exposure = (V158 >= 2 & V158 < .) | (V159 >= 2 & V159 < .)

label define media_exp_label 0 "yes" 1 "No"
label values media_exposure media_exp_label

label define media_exp_label 0 "yes" 1 "No", replace

replace media_exposure = 1 if (V158 >= 2 & V158 < .) | (V159 >= 2 & V159 < .)
replace media_exposure = . if V158 == . & V159 == .
label define media_exp_label 0 "No" 1 "Yes", replace
label values media_exposure media_exp_label

*********************************************************************************************88


* 1. Generate the media exposure variable in one line
* This creates 'media_exposure' as 1 if V159 is 1 or 2, OR if V158 is 1 or 2. Otherwise, it's 0.
gen media_exposure = (V159 < 3 | V158 < 3)

* 2. Add labels for clear output
label define yesno_lbl 0 "No" 1 "Yes"
label values media_exposure yesno_lbl
label variable media_exposure "Exposed to TV or Radio"

* 3. Show the final table
tab media_exposure

************************************************************************************************

* 1. Calculate community poverty proportion (creates a temporary variable)
egen com_prop = mean(wealth_quantile == 1), by(V001)

* 2. Get median cutoff and create the final variable based on it
summarize com_prop, detail
gen community_poverty_level = (com_prop > r(p50))

* 3. Label the final variable for clarity
label define pov_level_lbl 1 "High Poverty Community" 0 "Low Poverty Community"
label values community_poverty_level pov_level_lbl

* 4. Display the result and clean up the temporary variable
tab community_poverty_level
drop com_prop

***********************************************************************************************

* 1. Create a temporary individual indicator (1 if high exposure, 0 if low)
gen ind_exp = (V159 == 1 | V158 == 1)

* 2. Calculate the proportion of high exposure in each community (V001)
egen com_prop = mean(ind_exp), by(V001)

* 3. Find the median proportion to use as a cutoff
sum com_prop, detail
local median = r(p50) // Store the median in a macro

* 4. Generate the final community level variable (High/Low)
gen community_media_level = (com_prop > `median')

* 5. Label and tabulate the result
label define com_lbl 1 "High Exposure Community" 0 "Low Exposure Community"
label values community_media_level com_lbl
tab community_media_level

* 6. Clean up temporary variables (optional but good practice)
drop ind_exp com_prop



community media exposre 
**************************************************************************************

* 1. Calculate community exposure proportion in one step
*    This creates a temporary variable with the % of people in each cluster (V001)
*    who watch TV weekly OR listen to radio weekly.
egen com_prop = mean(V159 == 1 | V158 == 1), by(V001)

* 2. Get the median cutoff and create the final community-level variable
summarize com_prop, detail
gen community_media_level = (com_prop > r(p50))

* 3. Label the final variable for clarity
label define media_lbl 1 "High Exposure Community" 0 "Low Exposure Community"
label values community_media_level media_lbl

* 4. Display the result and clean up the temporary variable
tab community_media_level
drop com_prop

************************************************************************************88
Community poverty 

* 1. Calculate community poverty proportion in one step.
*    This creates a temporary variable with the % of "poor" households
*    (where wealth_quantile==1) in each community (V001).
egen com_prop = mean(wealth_quantile == 1), by(V001)

* 2. Get the median cutoff and create the final community-level variable.
summarize com_prop, detail
gen community_poverty_level = (com_prop > r(p50))

* 3. Label the final variable for clarity.
label define pov_lbl 1 "High Poverty Community" 0 "Low Poverty Community"
label values community_poverty_level pov_lbl

* 4. Display the result and clean up the temporary variable.
tab community_poverty_level
drop com_prop


***********************************************************************************
****************************************************************************************************************
commuinity antenatal care utilization 

* 1. Calculate the proportion of women with adequate ANC (4+ visits) in each community.
*    This creates a temporary variable with the percentage for each cluster (V001).
egen temp_anc_prop = mean(M14 >= 4), by(V001)

* 2. Get the median cutoff and create the final community-level variable with a new name.
summarize temp_anc_prop, detail
gen community_anc_level = (temp_anc_prop > r(p50)) // New variable name

* 3. Label the final variable using a new, unique label name.
label define anc_level_lbl 1 "High Utilization Community" 0 "Low Utilization Community" // New label name
label values community_anc_level anc_level_lbl

* 4. Display the result and clean up the temporary variable.
tab community_anc_level
drop temp_anc_prop



Rename 
rename  v024sl Region
rename  V013 Age
rename  V025 Residence
rename  V106 Education
rename  V501 Marital




*** Multivaraible logistic regresion***
logistic home_delivery i. Region visit_cat i. wealth_quantile i. media_exposure i. community_media_level i. community_poverty_level i.community_anc_level i. Age i. Residence i. Education i. Marital
		   
 
* survey design
svy: logit home_delivery i. Region visit_cat i. wealth_quantile i. media_exposure i. community_media_level i. community_poverty_level i.community_anc_level i. Age i. Residence i. Education i. Marital  ,or
		   
,or


***Multi level Analysis ***
* model 0 - Empty Model 
melogit home_delivery || V001: , or
* intra -class correlation (ICC)
estat ic
* intra-class correlation (ICC)
// Note: You probably meant estat icc for Intraclass Correlation
estat icc



***********************************************************************************************

* model 1- individual level factors
melogit home_delivery  i. Age i. Education i.Marital i.wealth_quantile i.media_exposure || V001:, or

* intra-class correlation (ICC)
// Note: You probably meant estat icc for Intraclass Correlation
estat icc

* model comparison values (AIC/BIC)
estat ic


****************************************************************************
*model 2 - community level factors 
melogit home_delivery i. Residence i. Region i. community_poverty_level i. community_media_level || V001: , or
* intra -class correlation (ICC)
estat ic
* model comparison values
estat ic

* intra-class correlation (ICC)
// Note: You probably meant estat icc for Intraclass Correlation
estat icc



*****************************************************************************
model 3
melogit home_delivery  i.Residence i.Region  ///
    i.community_poverty_level i.community_media_level i.Age ///
    i.Education i.Marital i.wealth_quantile i.media_exposure ///
|| V001: , or

	* intra -class correlation (ICC)
estat ic
* model comparison values
estat ic

* intra-class correlation (ICC)
// Note: You probably meant estat icc for Intraclass Correlation
estat icc

*************************************************************************************


tab DV Region [iw=wt], column
tab  Age [iw=wt], column
tabulate dv highest_educational_level [iw=wt], column
tabulate dv currently_pregnant [iw=wt], column
tabulate dv currently_breastfeeding [iw=wt], column
tabulate dv sex_of_child [iw=wt], column
tabulate dv delivery_type [iw=wt], column
tabulate dv wealth_quantile [iw=wt], column
tabulate dv media_exposure [iw=wt], column
tabulate dv anc_visit_cat [iw=wt], column






// Step 1: Create a summary table for continuous/ordinal variables and REPLACE the file.
asdoc summ wealth_quantile media_exposure community_media_level, save(Myfile.doc) replace title(Table 1: Summary Statistics of Continuous Variables)

// Step 2: Create frequency tables for categorical variables and APPEND them to the same file.
// The 'c' option after tab1 will add columns for cumulative frequency and percentage.
asdoc tab1 Marital Region DV visit_cat, save(Myfile.doc) append title(Table 2: Frequencies of Categorical Variables) c
