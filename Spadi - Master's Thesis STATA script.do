*----------------------------------*
*      Masters' thesis project     *
*----------------------------------*
*         by Daniele Spadi         *
*----------------------------------*
*        Stata Version 19.5        *
*----------------------------------*
*       Last update: 16/09/25      *
*----------------------------------*





*-------------------------------------*
*     SECTION 0: DATA PREPARATION     *
*-------------------------------------*

clear

* Opening the 2021 EWCS dataset 
use "/Users/danpwr/Documents/Uni/Thesis/EWCS/2021/EWCS 2021 (Stata)/stata/stata13/ewcts_2021_isco2_nace2_nuts2.dta"

* Moving to our desired working directory
cd "/Users/danpwr/Documents/Uni/Thesis/Scripts"

* Let's take a first look at the dataset and prepare it
br
drop if age < 1 //this is to remove those who refused to share their age





*----------------------------------------------*
*     SECTION 1: EXPLORATORY DATA ANALYSIS     *
*----------------------------------------------*

* Now, let's look for the variables related to working hours
lookfor hours

* The two main variables we'll be using for now are:
tab usual_hours_week //Q24 | usual_hours_week | usual working hours per week
tab pref_hours_week //Q25 | pref_hours_week | preferred working hours per week

* First, we drop the cases where the working hours are lower than 20, thus only keeping the significant part of the data that is going to be useful to us.
drop if usual_hours_week < 20
drop if pref_hours_week < 20

* Recording usual hours per week, as per the results of our literature review
recode usual_hours_week (20/34 = 1) (35/40 = 2) (41/48 = 3) (49/59 = 4) (60/max = 5), gen (usual_hours_week_rec)

label def usual_hours_week_rec 1 "20-34 hours" 2 "35-40 hours" 3 "41-48 hours" 4 "49-59 hours" 5 "60+ hours"
label val usual_hours_week_rec usual_hours_week_rec

* Doing the same with preferred hours per week
recode pref_hours_week (20/34 = 1) (35/40 = 2) (41/48 = 3) (49/59 = 4) (60/max = 5), gen (pref_hours_week_rec)

label def pref_hours_week_rec 1 "20-34 hours" 2 "35-40 hours" 3 "41-48 hours" 4 "49-59 hours" 5 "60+ hours"
label val pref_hours_week_rec pref_hours_week_rec

* Let's see the difference
asdoc tab usual_hours_week_rec, save(tbl_usual_hours.doc), replace
asdoc tab pref_hours_week_rec, save(tbl_pref_hours.doc), replace

* Cross-examining the results to compare them
tab usual_hours_week_rec pref_hours_week_rec, column nofreq



* We are now interested in seeing the delta between usual and preferred work hours
tab prefhour1

* Let's get a closer, more detailed look
tab pref_vs_usual_hoursweek
// NOTE: the calculation made by the dataset to create this variable is [usual_hours_week - pref_hours_week]. The higher the value, the more employees would want to REDUCE their working hours.

* We therefore opt to re-code this variable the other way around, to make it more intuitive.
gen delta_hours_cont = pref_hours_week - usual_hours_week
tab delta_hours_cont
// This way, negative values are for those who want to work less, which is a lot easier to grasp at first glance.

* Recording the delta as a categorical variable
recode pref_vs_usual_hoursweek (min/-20 = 1) (-19.99/-10 = 2) (-9.99/-0.001 = 3) (0 = 4) (0.001/10 = 5) (10.001/20 = 6) (21/max = 7), gen (delta_hours)

label def delta_hours 1 "20+ more" 2 "10-20 more" 3 "0-10 more" 4 "No change" 5 "0-10 less" 6 "10-20 less" 7 "20+ less"
label val delta_hours delta_hours
label variable delta_hours "Work Hours Mismatch"

* Let's look at the results
tab delta_hours
asdoc tab delta_hours, save(tbl_delta_hours.doc), replace



* Let's also get a first look at our dependent variable: burnout
lookfor exhaust

fre exhaust_phys
fre exhaust_emot
// For the sake of this research, we will be focusing on emotional exhaustion only.

* We move to drop the missing values
drop if exhaust_emot < 0

* The dataset also created a curated variable called "burnout". Let's check 
lookfor burnout

// The dataset recodes both exhaustion variables into a single one by grouping together the following categories:
	* "No"  (0): Never, Rarely, Sometimes
	* "Yes" (1): Often, Always
// Since we want to have a more detailed answer than a "yes/no", we're not going to use it.

* Instead, we recode the variable into three categories.
recode exhaust_emot (1/2 = 1) (3 = 2) (4/5 = 3), gen (burn_e)

label def burn_e 1 "No burnout" 2 "Mild burnout" 3 "Severe burnout"
label val burn_e burn_e

asdoc tab burn_e, save(tbl_burnout.doc), replace



* Now let's introduce gender, to see potential differences between men and women
tab gender
// given the extremely low sample size of the "no-gender" variable, we decided to cut it due to poor statistical significance only.

drop if gender == 3

* Does gender make a difference in burnout presence?
tab burn_e gender, column nofreq

* Let's see the two genders separately and look at the results via a graph
tab burn_e if gender == 1, gen (burnm)
tab burn_e if gender == 2, gen (burnf)

graph bar burnm1 burnm2 burnm3 burnf1 burnf2 burnf3, over(gender, label(labsize(medlarge))) stack ///
    bar(1, color(149 213 178)) bar(2, color(82 183 136)) bar(3, color(27 67 50)) ///
	bar(4, color(149 213 178)) bar(5, color(82 183 136)) bar(6, color(27 67 50)) ///
    legend(order( 3 "Severe burnout" 2 "Mild burnout" 1 "No burnout") region(lstyle(none))) ///
    ytitle("Proportion", size(medium)) ///
    title("Emotional Exhaustion Levels by Gender", size(large)) ///
    blabel(bar, position(center) format(%4.2f) color(white) size(small)) ///
    graphregion(color(white)) plotregion(lcolor(white))

graph export "graph_burnout_general_gender.png", replace



* Let's now see the relationship between burnout and working hours
tab burn_e, gen (burn)
tab burn_e usual_hours_week_rec, column nofreq

graph bar burn1 burn2 burn3, ///
    over(usual_hours_week_rec) ///
    stack ///
    bar(1, color(149 213 178)) bar(2, color(82 183 136)) bar(3, color(27 67 50)) ///
    legend(order( 3 "Severe burnout" 2 "Mild burnout" 1 "No burnout") ///
    region(lstyle(none)) size(small)) ///
	title("Emotional Exhaustion and Weekly Work Hours", size(large)) ///
    blabel(bar, position(center) format(%4.2f) color(white) size(small)) ///
    graphregion(color(white)) plotregion(lcolor(white))

graph export "graph_burnout_workhours.png", replace

* Are there any differences across gender?
tab burn_e usual_hours_week_rec if gender == 1, column nofreq
tab burn_e usual_hours_week_rec if gender == 2, column nofreq

* Visualize the data on a graph
graph bar burnm1 burnm2 burnm3 burnf1 burnf2 burnf3, ///
    over(gender, label(labsize(small))) ///
    by(usual_hours_week_rec, note("") title("Emotional Exhaustion and Weekly Work Hours by Gender", size(large))) ///
    stack ///
    bar(1, color(149 213 178)) bar(2, color(82 183 136)) bar(3, color(27 67 50)) ///
	bar(4, color(149 213 178)) bar(5, color(82 183 136)) bar(6, color(27 67 50)) ///
    legend(order( 3 "Severe burnout" 2 "Mild burnout" 1 "No burnout") ///
           region(lstyle(none)) size(small)) ///
    blabel(bar, position(center) format(%4.2f) color(white) size(small)) ///
    graphregion(color(white)) plotregion(lcolor(white))
	
graph export "graph_burnout_workhours_gender.png", replace



* Let's work on gender some more

* Visualize how work hours are split between gender
tab usual_hours_week_rec gender, column nofreq
tab pref_hours_week_rec gender, column nofreq
tab delta_hours gender, column nofreq
// across all three, women seem to want to work a lower amount of total hours compared to men.

* To understand that, let's look at the variables that create the "doulbe burden" effect, which was mentioned in our literature

* Taking a look at household activities
tab time_total_care_week //hours spent caring for children/relatives per week
tab time_total_hour_housework_week //hours spent on housework duties per week
tab _v3 //total hours spent on household duties per week

* And divide them per gender. We're expecting women to have higher values
tab time_total_care_week if gender == 1
tab time_total_care_week if gender == 2

tab time_total_hour_housework_week if gender == 1
tab time_total_hour_housework_week if gender == 2

tab _v3 if gender == 1
tab _v3 if gender == 2

* Let's calculate the relative means to see the difference in further detail
mean time_total_care_week, over (gender)
mean time_total_hour_housework_week, over (gender)
mean _v3, over (gender)
// In fact, women seem to be affected by the "double burden" effect as expected: all three metrics have significantly higher values for women compared to men.



* Let's see if household-related variables have an influence. Let's start with children
lookfor chi
fre hh_children_dich

* Relabeling the variable. This will be useful for tables and graphs later
label def hh_children_dich 1 "No children" 2 "Children"
label val hh_children_dich hh_children_dich

* How does this relate to burnout?
asdoc tab burn_e hh_children_dich, column nofreq dec(2), save(tbl_parental_status.doc), replace

* Do values change depending on gender?
tab burn_e hh_children_dich if gender == 1, column nofreq
tab burn_e hh_children_dich if gender == 2, column nofreq

* Visualize the difference in a graph
graph bar burnm1 burnm2 burnm3 burnf1 burnf2 burnf3, ///
    over(hh_children_dich, label(labsize(small))) ///
    by(gender, note("") title("Emotional Exhaustion and Parental Status by Gender", size(large))) ///
    stack ///
    bar(1, color(149 213 178)) bar(2, color(82 183 136)) bar(3, color(27 67 50)) ///
    bar(4, color(149 213 178)) bar(5, color(82 183 136)) bar(6, color(27 67 50)) ///
    legend(order( 3 "Severe burnout" 2 "Mild burnout" 1 "No burnout") ///
           region(lstyle(none)) size(small)) ///
    blabel(bar, position(center) format(%4.2f) color(white) size(small)) ///
    graphregion(color(white)) plotregion(lcolor(white))

graph export "graph_burnout_parents_gender.png", replace

* Let's now analyze the age of the children present makes any difference
lookfor hh

fre hh_age_youngest_child

* Re-arrange and re-label
recode hh_age_youngest_child (3 = 1) (4 = 2) (2 = 3) (1 = 4)

label def hh_age_youngest_child 1 "no children" 2 "0-5 years old" 3 "6-11 years old" 4 "12-15 years old"
label val hh_age_youngest_child hh_age_youngest_child

tab hh_age_youngest_child

* Let's see its relationship with burnout
tab burn_e hh_age_youngest_child, column nofreq

graph bar burn1 burn2 burn3, ///
    over(hh_age_youngest_child) ///
    stack ///
    bar(1, color(149 213 178)) bar(2, color(82 183 136)) bar(3, color(27 67 50)) ///
    legend(order( 3 "Severe burnout" 2 "Mild burnout" 1 "No burnout") ///
    region(lstyle(none)) size(small)) ///
	title("Emotional Exhaustion and Household Children's Age", size(large)) ///
    blabel(bar, position(center) format(%4.2f) color(white) size(small)) ///
    graphregion(color(white)) plotregion(lcolor(white))

graph export "graph_burnout_children_age.png", replace

* let's now look for other household variables
lookfor hh

* We opt to focus on household size
tab hh_size

* Recoding the variable to group together higher numbers for simplicity
recode hh_size (7/max = 7), gen (hh_size_rec)

label def hh_size_rec 7 "7+"
label val hh_size_rec hh_size_rec

tab hh_size_rec

asdoc tab burn_e hh_size_rec, column nofreq dec(2), save(tbl_burnout_household_size.doc), replace



* We then move to check for age groups
lookfor age
tab age_groups

tab burn_e age_groups, column nofreq

* Display the distribution with a graph
graph bar burn1 burn2 burn3, over(age_groups) stack ///
    bar(1, color(149 213 178)) bar(2, color(82 183 136)) bar(3, color(27 67 50)) ///
    legend(order( 3 "Severe burnout" 2 "Mild burnout" 1 "No burnout") ///
    region(lstyle(none)) size(small)) ///
	title("Emotional Exhaustion across Age Groups", size(large)) ///
    blabel(bar, position(center) format(%4.2f) color(white) size(small)) ///
    graphregion(color(white)) plotregion(lcolor(white))

graph export "graph_burnout_agegroups.png", replace



* Let's see if education makes things different
lookfor edu //looking for variables related to education
fre ISCED_11

* Relabeling the variable for simplicity
label def ISCED_11 1 "Early childhood" 2 "Primary" 3 "Lower secondary" 4 "Upper secondary" 5 "Post-secondary, non-tertiary" 6 "Short-cycle tertiary" 7 "Bachelor or equivalent" 8 "Master or equivalent" 9 "Doctorate or equivalent"
label val ISCED_11 ISCED_11

* Does education influence burnout?
tab burn_e ISCED_11, column nofreq

* Look at the data with a graph
preserve
drop if ISCED_11 < 2 //dropping all observation with less than primary education due to their very low sample size

graph bar burn1 burn2 burn3, ///
    over(ISCED_11, label(angle(45) labsize(small))) ///
    stack ///
    bar(1, color(149 213 178)) bar(2, color(82 183 136)) bar(3, color(27 67 50)) ///
    legend(order( 3 "Severe burnout" 2 "Mild burnout" 1 "No burnout") ///
    region(lstyle(none)) size(small)) ///
	title("Emotional Exhaustion across Education Levels", size(large)) ///
    blabel(bar, position(center) format(%4.2f) color(white) size(small)) ///
    graphregion(color(white)) plotregion(lcolor(white))

graph export "graph_burnout_education.png", replace
restore





*--------------------------------------------------*
*     SECTION 2: WEEKLY WORK HOURS AND BURNOUT     *
*--------------------------------------------------*

* We start with an ordered logistic regression (referred to as 'ologit' from here) with emotional exhaustion as the dependent variable and work hours as the sole predictor
asdoc ologit exhaust_emot usual_hours_week, dec(3) tzok save(model_base.doc) replace

* Let's add covariates to check for any differences
asdoc ologit exhaust_emot usual_hours_week gender age ISCED_11 hh_children_dich hh_size, dec(3) tzok save(model_covariates.doc) replace

* We now switch the continuous variable related to work hours with its categorial equivalent
ologit exhaust_emot usual_hours_week_rec

* Let's set a reference category to improve comparisons
ologit exhaust_emot ib2.usual_hours_week_rec // Setting the 35-40 category as the reference, since it is the "normlaity"

* Adding covariates to check for further differences
asdoc ologit exhaust_emot ib2.usual_hours_week_rec gender age ISCED_11 hh_children_dich hh_size, dec(3) tzok save(model_covariates_cat.doc) replace



// From the next ologit model, we will start focusing on interactions. Interaction effects are great to see if the relationship between one independent and dependent variable changes depending on the level of another independent variable.

* Interaction 1: gender
asdoc ologit exhaust_emot ib2.usual_hours_week_rec##i.gender age ISCED_11 hh_children_dich hh_size, dec(3) tzok save(model_interaction_gender.doc) replace

* We also want to focus on both genders separately. First, let's start with men
ologit exhaust_emot ib2.usual_hours_week_rec age ISCED_11 hh_children_dich hh_size if gender == 1

* Let's design a curated graph for men
tab exhaust_emot if gender == 1, gen (brnm)

preserve
collapse (sum) brnm1 brnm2 brnm3 brnm4 brnm5, by(usual_hours_week_rec)
gen total = brnm1 + brnm2 + brnm3 + brnm4 + brnm5
foreach i of numlist 1/5 {
    gen pct_brnm`i' = round(100*brnm`i'/total, .01)
}

graph bar pct_brnm1 pct_brnm2 pct_brnm3 pct_brnm4 pct_brnm5, ///
	over(usual_hours_week_rec, label(angle(45) labsize(small))) stack ///
	bar(1, bcolor (144 224 239)) bar(2, bcolor (0 180 216)) bar(3, bcolor (0 119 182)) ///
	bar(4, bcolor (2 62 138)) bar(5, bcolor(3 4 94)) ///
	legend(order(5 "Always" 4 "Often" 3 "Sometimes" 2 "Rarely" 1 "Never") ///
	region (lstyle(none))) ///
	ytitle("Percentage", size(medium)) ///
	title("Distribution of Burnout Levels by Weekly Work Hours", size(large)) ///
	subtitle ("Male employees only", size (medlarge)) ///
	note ("Note: refusal and DK values omitted", size (small)) ///
	blabel(bar, position(center) format(%4.2f) color(white) size(vsmall)) ///
	graphregion(color(white)) plotregion(lcolor(white))

graph export "graph_burnout_men.png", replace
restore

* We then do the same thing with women
ologit exhaust_emot ib2.usual_hours_week_rec age ISCED_11 hh_children_dich hh_size if gender == 2

* And another separated graph, this time for women
tab exhaust_emot if gender == 2, gen (brnf)

preserve
collapse (sum) brnf1 brnf2 brnf3 brnf4 brnf5, by(usual_hours_week_rec)
gen total = brnf1 + brnf2 + brnf3 + brnf4 + brnf5
foreach i of numlist 1/5 {
    gen pct_brnf`i' = round(100*brnf`i'/total, .01)
}

graph bar pct_brnf1 pct_brnf2 pct_brnf3 pct_brnf4 pct_brnf5, ///
	over(usual_hours_week_rec, label(angle(45) labsize(small))) stack ///
	bar(1, bcolor (255 179 193)) bar(2, bcolor (255 117 143)) bar(3, bcolor (255 77 109)) ///
	bar(4, bcolor (201 24 74)) bar(5, bcolor(128 15 47)) ///
	legend(order(5 "Always" 4 "Often" 3 "Sometimes" 2 "Rarely" 1 "Never") ///
	region (lstyle(none))) ///
	ytitle("Percentage", size(medium)) ///
	title("Distribution of Burnout Levels by Weekly Work Hours", size(large)) ///
	subtitle ("Female employees only", size (medlarge)) ///
	note ("Note: refusal and DK values omitted", size (small)) ///
	blabel(bar, position(center) format(%4.2f) color(white) size(vsmall)) ///
	graphregion(color(white)) plotregion(lcolor(white))

graph export "graph_burnout_women.png", replace
restore



* Interaction 2: parental status
asdoc ologit exhaust_emot ib2.usual_hours_week_rec##i.hh_children_dich gender age ISCED_11 hh_size, dec(3) tzok save(model_interaction_parentstatus.doc) replace

* Given that both gender and parental status seem to influence burnout, let's try a three-way interaction
asdoc ologit exhaust_emot ib2.usual_hours_week_rec##i.gender##i.hh_children_dich age ISCED_11 hh_size, dec(3) tzok save(model_interaction_threeway.doc) replace

// We also want to check for age, though the initial analysis did not suggest it was a significant variable, as literature said otherwise

* Interaction 3: age
asdoc ologit exhaust_emot ib2.usual_hours_week_rec##ib3.age_groups gender ISCED_11 hh_children_dich hh_size, dec(3) tzok save(model_interaction_age.doc) replace





*----------------------------------------------------*
*     SECTION 3: WORK HOURS MISMATCH AND BURNOUT     *
*----------------------------------------------------*

// Now we turn to analyze the delta between preferred and usual work hours.

* Let's remind ourselves of the variables needed and what they look like
tab delta_hours_cont //continuous version, recoded at the start
tab delta_hours //categorical version

* How is the delta distributed across each usual work hour category?
asdoc tab delta_hours usual_hours_week_rec, column nofreq dec(2), save(tbl_delta_hours_cat_total.doc), replace //all categories together

// Using the continuous variable is not recommended here given that the halfway point is qualitatively different. Still, two ologit models were created for thoroughness.

* Continuous model with covariates
asdoc ologit exhaust_emot delta_hours_cont gender age ISCED_11 hh_children_dich hh_size, dec(3) tzok save(delta_model_covariates.doc) replace

* Quadratic (U-shape) specification
gen delta_hours_cont_sq = delta_hours_cont^2

asdoc ologit exhaust_emot delta_hours_cont delta_hours_cont_sq gender age ISCED_11 hh_children_dich hh_size, dec(3) tzok save(delta_model_squared.doc) replace // using both linear and squared coefficients to check for differences

* Let's move to our main independent variable - the categorical version of the delta
fre delta_hours //using fre command to check which category to pick as the reference point

* Implementing the first ologit model
asdoc ologit exhaust_emot ib4.delta_hours gender age ISCED_11 hh_children_dich hh_size, dec(3) tzok save(delta_model_cat.doc) replace //setting delta_hours==4 ('no mismatch') as the base



// It is now time for interactions. We will be doing the same three as in the first part of the in-depth analysis, to check for potential differences across the two.

* Interaction 1: gender
asdoc ologit exhaust_emot ib4.delta_hours##i.gender age ISCED_11 hh_children_dich hh_size, dec(3) tzok save(delta_model_gender.doc) replace 

* Again, let's consider the two genders separately. First with men
ologit exhaust_emot i.delta_hours age ISCED_11 hh_children_dich hh_size if gender == 1
margins delta_hours if gender == 1
marginsplot, noci ///
    plot1opts(lcolor("#90E0EF") mcolor("#90E0EF") msize(small)) ///
    plot2opts(lcolor("#00B4D8") mcolor("#00B4D8") msize(small)) ///
    plot3opts(lcolor("#0077B6") mcolor("#0077B6") msize(small)) ///
    plot4opts(lcolor("#023E8A") mcolor("#023E8A") msize(small)) ///
    plot5opts(lcolor("#03045E") mcolor("#03045E") msize(small)) ///
    title("Predicted Burnout Distribution by Work Hours Mismatch") ///
    subtitle("Male employees only") ///
    ytitle("Predicted Probability", size(medsmall)) ///
    xlabel(, angle(45) labsize(medsmall)) ///
    legend(order( 1 "Never" 2 "Rarely" 3 "Sometimes" 4 "Often" 5 "Always")) ///
    graphregion(color(white)) ///
    plotregion(lcolor(white))
graph export "margins_burnout_men_delta.png", replace

* And then with women
ologit exhaust_emot i.delta_hours age ISCED_11 hh_children_dich hh_size if gender == 2
margins delta_hours if gender == 2
marginsplot, noci ///
    plot1opts(lcolor("#FFB3C1") mcolor("#FFB3C1") msize(small)) ///
    plot2opts(lcolor("#FF758F") mcolor("#FF758F") msize(small)) ///
    plot3opts(lcolor("#FF4D6D") mcolor("#FF4D6D") msize(small)) ///
    plot4opts(lcolor("#C9184A") mcolor("#C9184A") msize(small)) ///
    plot5opts(lcolor("#800F2F") mcolor("#800F2F") msize(small)) ///
    title("Predicted Burnout Distribution by Work Hours Mismatch") ///
    subtitle("Female employees only") ///
    ytitle("Predicted Probability", size(medsmall)) ///
    xlabel(, angle(45) labsize(medsmall)) ///
    legend(order( 1 "Never" 2 "Rarely" 3 "Sometimes" 4 "Often" 5 "Always")) ///
    graphregion(color(white)) ///
    plotregion(lcolor(white))
graph export "margins_burnout_women_delta.png", replace



* Interaction 2: parental status
asdoc ologit exhaust_emot ib4.delta_hours##i.hh_children_dich gender age ISCED_11 hh_size, dec(3) tzok save(delta_model_parentstatus.doc) replace

* Again, we run an ologit with a three-way interactions using both gender and parental status
asdoc ologit exhaust_emot ib4.delta_hours##i.gender##i.hh_children_dich age ISCED_11 hh_size, dec(3) tzok save(delta_model_threeway.doc) replace



* Interaction 3: age
asdoc ologit exhaust_emot ib4.delta_hours##ib3.age_groups gender ISCED_11 hh_children_dich hh_size, dec(3) tzok save(delta_model_age.doc) replace





