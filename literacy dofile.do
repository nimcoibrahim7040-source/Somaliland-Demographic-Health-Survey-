






********************************************************************************
* THE ESSENTIAL FIRST STEP: FILTERING TO YOUR STUDY POPULATION
********************************************************************************

* This command will keep ONLY the women who had one or more births in the last 5 years.
* It will drop the 3,787 women for whom the maternal health questions are not applicable.

keep if V208 >= 1

* After running this, verify your new dataset size.
count

********************************************************************************
































* FINAL STATA CODE TO CREATE THE ANTENATAL CARE (4+ VISITS) VARIABLE
*
* This script creates a single binary (0/1) variable for adequate ANC use.
*   - 0 (No): If the woman had 0, 1, 2, or 3 visits.
*   - 1 (Yes): If the woman had 4 or more visits.
********************************************************************************

* --- STEP 1: CLEAN THE SOURCE VARIABLE (Good Practice) ---
* The code 98 in DHS usually means "Don't Know". We ensure it is treated as
* a missing value, even if it's not in your current sample.
recode M14 (98=.)


* --- STEP 2: GENERATE THE BINARY VARIABLE ---
* This single line creates the 'anc4_use' variable based on the logical condition.
* The expression (M14 >= 4) evaluates to 1 if true and 0 if false.
* The "if M14 != ." ensures that if M14 is missing, anc4_use is also missing.

gen anc4_use = (M14 >= 4) if M14 != .


* --- STEP 3: LABEL THE NEW VARIABLE FOR CLARITY ---
* This makes your outputs much easier to read.

label var anc4_use "Used ANC 4+ times (Yes/No)"
label define yesno_label 0 "No (0-3 visits)" 1 "Yes (4+ visits)"
label values anc4_use yesno_label


* --- STEP 4: VERIFY THE RESULT ---
* This command will show you the frequency of your new variable so you can
* check that it was created correctly.

tab anc4_use






* Stata Code to Create Literacy Status (Based Only on Education Level)
********************************************************************************

* --- STEP 1: GENERATE THE BINARY VARIABLE ---
* This single line of code does everything.
* The logical expression (V106 >= 1) will be 1 (true) if the education level
* is Primary or higher, and 0 (false) if it is "No Education".
* The "if V106 != ." ensures missing values are handled correctly.

gen literacy = (V106 >= 1) if V106 != .


* --- STEP 2: LABEL THE NEW VARIABLE ---
* This step makes your output tables easy to understand.

label var literacy "Literacy Status (Based on Education)"
label define literacy_label_simple 0 "Illiterate (No Education)" 1 "Literate (Primary+)"
label values literacy literacy_label_simple


* --- STEP 3: VERIFY THE RESULT ---
* This command shows you the frequencies to confirm the code worked.

tab literacy























* This script creates a single binary (0/1) variable named 'inst_delivery'.
* It categorizes the place of delivery (M15) into two groups:
*   - 0 (No): Deliveries at home or 'Other' non-facility locations.
*   - 1 (Yes): Deliveries in any public or private health facility.
********************************************************************************


* --- STEP 1: GENERATE THE BINARY VARIABLE ---
* We will use a two-step approach for clarity and accuracy.

* 1a. Create the 'inst_delivery' variable and set its default value to 0 (No).
* The "if M15 != ." condition ensures that if the original place of delivery is
* missing, the new variable will also be missing.
gen inst_delivery = 0 if M15 != .

* 1b. Replace the value with 1 ONLY for facility-based deliveries.
* The inlist() function is a clean way to check if M15 is one of the specified facility codes.
replace inst_delivery = 1 if inlist(M15, 21, 22, 23, 24, 25, 26, 31, 36)


* --- STEP 2: LABEL THE NEW VARIABLE FOR CLEAR OUTPUTS ---
* This step is crucial for making your results easy to understand.

label var inst_delivery "Delivered in a Health Facility (Yes/No)"
label define facility_label 0 "No (Home/Other)" 1 "Yes (Health Facility)"
label values inst_delivery facility_label


* --- STEP 3: VERIFY THE RESULT ---
* This command is the most important check. It creates a table showing how each
* original category from M15 was coded into your new 'inst_delivery' variable.
* This allows you to confirm the code did exactly what you wanted.

tab inst_delivery



M15
























********************************************************************************
* FINAL STATA CODE TO CREATE THE POSTNATAL CARE (PNC) VARIABLE
*
* This script creates a single binary (0/1) variable named 'pnc_use'.
* It correctly combines information from M63 and M67 and applies the
* standard DHS definitions for a valid PNC check within 42 days.
********************************************************************************


* --- STEP 1: CLEAN THE SOURCE VARIABLES (M63 and M67) ---
* We will recode all the official "Don't Know/Missing" codes to Stata's
* missing value (.). This ensures they are excluded from the analysis.

* Define the list of all missing codes provided by DHS
local missing_codes 198 199 298 299 398 399 998 999

* Recode these values to missing for both variables
recode M63 (`missing_codes' = .)
recode M67 (`missing_codes' = .)


* --- STEP 2: CREATE A SINGLE COMBINED PNC VARIABLE ---
* We will create 'pnc_use' based on whether a valid check exists in either M63 or M67.

* 2a. Create the 'pnc_use' variable and set its default to 0 (No).
* This assumes that if a woman has no valid entry, she did not receive PNC.
gen pnc_use = 0

* 2b. Replace the value with 1 if there is ANY valid, non-missing entry in EITHER M63 or M67.
* The "!" symbol means "not". So "!missing()" means "is not missing".
replace pnc_use = 1 if !missing(M63) | !missing(M67)


* --- STEP 3: LABEL THE NEW VARIABLE FOR CLEAR OUTPUTS ---

label var pnc_use "Received Postnatal Care within 42 days (Yes/No)"
label define pnc_label 0 "No" 1 "Yes"
label values pnc_use pnc_label


* --- STEP 4: VERIFY THE RESULT ---
* This is a crucial check to see the final distribution and ensure it makes sense.
* The number of "Yes" cases should be roughly the sum of the valid entries
* you saw in your initial tables for M63 and M67.

tab pnc_use
, missing











keep V025 v024sl V106 V001 V005 V501 V151 B4 V212 V013 V208 BORD V136 V190 V012 V152 B11 M14 M15 inst_delivery pnc_use anc4_use literacy




drop if missing(V025 ,v024sl ,V106 ,V001 ,V005 ,V501 ,V151 ,B4 ,V212 ,V013 ,V208 ,BORD ,V136 ,V190 ,V012 ,V152 ,B11 ,M14 ,M15 ,inst_delivery ,pnc_use ,anc4_use ,literacy)















