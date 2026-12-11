# Biometry Programming Assignment: Analysis of a Dataset in R
# Attention: Timely submission is a prerequisite for participation in the exam.
#-------------------------------------------------------------------------
rm(list=ls())
require(OurTools)
require(MASS)

# The birthwt data frame has 189 rows and 10 columns. 
# The data were collected at Baystate Medical Center, Springfield, Mass during 1986.

help(birthwt)

# Prepare DAT

DAT<-birthwt #load the data into the data frame
colnames(DAT)<-toupper(colnames(DAT)) #convert column names to uppercase

# summary(DAT)

MissingRateTable(DAT,CLASS=T) #no missing values and correct data types (integer)

# Recode as Factors

## Race
DAT$Race <- factor(DAT$RACE, labels = c("white", "black", "other")) #create a new RACE column as a factor
Table(DAT$Race,DAT$RACE) #matrix counting the race values


DAT$White<-DAT$Race #create a new column named White with factor values
levels(DAT$White)<-c("white","nonwhite","nonwhite") #combine the values and rename the levels
Table(DAT$White,DAT$Race) #count the white and nonwhite categories


DAT<-MoveAfter(DAT,c("Race","White"),"RACE") #move the Race and White columns after RACE

## Smoke
DAT$Smoke <- factor(DAT$SMOKE, labels = c("nonSmoker", "Smoker")) #new column with strings instead of integer values for Smoke
Table(DAT$Smoke,DAT$SMOKE) #count the categories
DAT<-MoveAfter(DAT,"Smoke","SMOKE") #move the column after White

## PrematureLabours
DAT$PrematureLabours <- factor(DAT$PTL>0, labels = c("noPL", "PrematureLs")) #rename according to the specified rule
Table(DAT$PrematureLabour,DAT$PTL) #count the values
DAT<-MoveAfter(DAT,"PrematureLabours","PTL") #move the column

## Hypertension
DAT$Hypertension <- factor(DAT$HT>0, labels = c("noHT", "Hypertension"))
Table(DAT$Hypertension,DAT$HT)
DAT<-MoveAfter(DAT,"Hypertension","HT")

## UterineIrritability
DAT$UterineIrritability <- factor(DAT$UI>0, labels = c("noUI", "UterIrr"))
Table(DAT$UterineIrritability,DAT$UI)
DAT<-MoveAfter(DAT,"UterineIrritability","UI")

## Nvisits

DAT$Nvisits<-factor(DAT$FTV) #new column with factor values
levels(DAT$Nvisits)[-(1:2)] <- "2+" #take all categories except those in positions 1 and 2 (0 and 1) and label them "2+"

Table(DAT$Nvisits,DAT$FTV)
DAT<-MoveAfter(DAT,"Nvisits","FTV")

# Change units to kg
DAT$WeightMother<-DAT$LWT*.45
DAT<-MoveAfter(DAT,"WeightMother","LWT")

# Convert to factor
DAT$LOW<-factor(DAT$LOW)
levels(DAT$LOW)<-c("normal","low")
Table(DAT$LOW)


#----------------------------------------------------------------------------------
# Main research question:
# Which factors are associated with birth weight?
# a) Birth weight in [g]
DAT$BWT
# b) Dichotomized: LOW birth weight < 2500 g = reduction to a binary scale
DAT$LOW
#----------------------------------------------------------------------------------

# (0) Univariate data description = one-dimensional
# The following columns are available:
names(DAT)
#View(DAT)
# The following data types are available:
str(DAT)
MissingRateTable(DAT, CLASS=T) #-> there are no missing values

# (0.1) Describe all variables using an appropriate table according to their scale
# Division into scales:

## Extract the names of metric and factor columns

MetricVars <- colnames(DAT)[is.element(sapply(DAT, class),c("numeric","integer"))][-4][-4][-5][-5] #extract the factor columns by their positions #RACE, SMOKE, HT, UI
FactorVars <- colnames(DAT)[is.element(sapply(DAT, class),c("factor"))] #RACE, SMOKE, HT have been excluded through renaming

#----------------------------------------------------------------------------

## Describe the factor variables using the OurTools function
FactorsBySplit(DFR = DAT, COLUMNS = FactorVars, SPLIT = NULL, 
               LONGNAMES = NULL, PVALUE = F,
               NOZEROS = F, ALL = NULL, DIGITS = 1)
## A: It can be seen that there are no invalid values, since Nvalid is always 100%.
# Regarding birth weight, the dataset contains 130 babies with normal birth weight and 59 with low birth weight.

## Describe the metric variables using the OurTools function
MetricsBySplit(DFR = DAT, COLUMNS = MetricVars, SPLIT = NULL, 
               LONGNAMES = NULL, PVALUE = F,
               ALL = T, DIGITS = 2)
## A: Here too, there are 189 valid entries for every variable.
# BWT has a maximum of 4990 grams and a minimum of 709 grams.
# The mean is 2944.59 grams and the median is 2977 grams.


# (0.2) Visualize the metric variables and assess their scales
# -> "AGE" "LWT" "WeightMother" "PTL" "FTV" "BWT"

## Visualizations of the metric variables using OurTools functions:

NiceHist(DAT$AGE)
## B: A scale with one bar for each age is appropriate. Smoothing it further
## would make the bars easier to compare.
## Age is measured on a ratio scale.
# Most women are between 19 and 25 years old.
NiceHist(DAT$AGE, NCLASS = 20, ADJ=0.9)


NiceHist(DAT$LWT) #mother's weight in pounds at last menstrual period.
## B: The first scale uses 5-pound intervals and is therefore very detailed.
## A particularly noticeable peak occurs at 120 pounds. In the following plot,
## I have made the scale coarser. A second, smaller peak can now be seen above
## 180 pounds. Weight is measured on a ratio scale.
# Most women weigh between 100 and 130 pounds.
NiceHist(DAT$LWT, NCLASS=20)

NiceHist(DAT$WeightMother) #mother's weight in kg at last menstrual period. The histogram can be smoothed further.
## In the following plot, I have smoothed the distribution slightly
## to make it easier to interpret.
## Weight is measured on a ratio scale.
# Most women weigh between 45 and 60 kg.
NiceHist(DAT$WeightMother, NCLASS = 20)


# Number of previous premature labours
## B: There are only values of 0, 1, 2, and 3. Therefore, a bar plot is
## more suitable for visualization than a histogram. This is a ratio scale.
## Most women had no previous premature labours.
# According to information found online, having had one premature birth
# increases the risk of premature births in subsequent pregnancies.
barplot(table(DAT$PTL), xlab = "PTL", ylab = "Density")

# Number of physician visits during the first trimester
## Here too, the values are limited to the range 0, 1, 2, 3, 4, 5, and 6.
## This is a ratio scale. A bar plot is a better visualization method
## than a histogram. Most women had no physician visits during the first
## trimester of their pregnancy. This information provides insight into
## how closely the pregnancy was monitored in its early stages.
barplot(table(DAT$FTV), xlab = "FTV", ylab = "Density")

NiceHist(DAT$BWT) #birth weight in grams.
## B: This is a ratio scale. The histogram can be smoothed again
## to make it easier to interpret. Most babies weigh between 1700 and
## 4000 grams. There are only a few outliers above or below this range.
NiceHist(DAT$BWT, NCLASS = 30)



# (1) Factors influencing birth weight
# (1.1) Investigate the relationship between birth weight and
#       potentially predictive factor variables.
#       (One of these factor variables does not make sense to use. Which one?)

# Factors: "LOW" "Race" "White" "Smoke" "PrematureLabours" "Hypertension"
# "UterineIrritability" "Nvisits"
# LOW does not make sense, since this variable is derived from birth weight.
# Therefore, a relationship will inevitably exist, but comparing them is meaningless.

MetricBySplit(DAT$BWT, DAT$Race,PVALUE = T)
# The average birth weight of white babies is higher than that of
# babies with darker-skinned mothers.
MetricBySplit(DAT$BWT, DAT$White,PVALUE = T)
# The same pattern can be observed here as with RACE.
MetricBySplit(DAT$BWT, DAT$Smoke,PVALUE = T)
# Babies born to smokers are lighter on average than babies born to non-smokers.
MetricBySplit(DAT$BWT, DAT$PrematureLabours,PVALUE = T)
# Babies born to women with previous premature births are lighter on average.
MetricBySplit(DAT$BWT, DAT$Hypertension,PVALUE = T)
# Babies born to women with hypertension appear to be lighter. However, the p-value
# is not statistically significant.
MetricBySplit(DAT$BWT, DAT$UterineIrritability,PVALUE = T)
# Babies born to women with uterine irritability are also lighter on average.
MetricBySplit(DAT$BWT, DAT$Nvisits,PVALUE = T)
# Babies whose mothers had no physician visits during the first trimester
# appear to be lighter on average. However, the high p-value does not indicate
# a significant relationship.



# (1.2) Visualize using ECDFs and box plots
## ECDF: see section 1.1
## Function: BoxPlot from OurTools
## Interpretation of the box plot
# TODO: Include the p-value
#---------------------------------------------------------------------
### What exactly is a box plot?

# The box extends from Q1 to Q3. The median is shown as a line.
# The whiskers extend to the smallest and largest values within
# [Q1 - 1.5*(Q3-Q1), Q3 + 1.5*(Q3-Q1)].
# Values outside this range are displayed as outliers.
#---------------------------------------------------------------------
PlotMetricBySplit(DAT$BWT, DAT$LOW, TEST = "Means", DRAW_STEPS = T)
PlotMetricBySplit(DAT$BWT,DAT$LOW,TYPE="Boxplot",COL=c(4,3),
                  MLAB="Birth Weight in Grams")
## -> The comparison is again meaningless, since the LOW column
## is derived from BWT.

#---------------------------------------------------------------------
## RACE
PlotMetricBySplit(DAT$BWT, DAT$RACE, TEST = "Means", DRAW_STEPS = T)
## A: It can be seen that babies in race category 1 tend to weigh more than
## babies in categories 2 and 3. A large proportion of babies in category 1
## have the highest weights compared with the other three categories.
PlotMetricBySplit(DAT$BWT,DAT$RACE,TYPE="Boxplot",
                  MLAB="Birth Weight in Grams")
## -> Category 1 covers the widest range of weights. Categories 2 and 3 each
## contain one weight outlier.

#----------------------------------------------------------------------------
## White
PlotMetricBySplit(DAT$BWT, DAT$White, TEST = "Means", DRAW_STEPS = T)
## A: It can be seen that babies born to white mothers are heavier
## than those born to mothers with non-white skin color.
PlotMetricBySplit(DAT$BWT,DAT$White,TYPE="Boxplot",COL=c(4,3),
                  MLAB="Birth Weight in Grams")
## -> White covers the widest range of weights. There is one weight outlier
## in the nonwhite group.

#----------------------------------------------------------------------------
## Smoke
PlotMetricBySplit(DAT$BWT, DAT$Smoke, TEST = "Means", DRAW_STEPS = T)
## A: It can be seen that babies born to non-smoking mothers tend to be heavier
## than babies born to smoking mothers.
PlotMetricBySplit(DAT$BWT,DAT$Smoke,TYPE="Boxplot",COL=c(4,3),
                  MLAB="Birth Weight in Grams")
## -> NonSmoker covers a wider range of weights. There is one outlier
## in the Smoker group.

#----------------------------------------------------------------------------
## Premature Labours
PlotMetricBySplit(DAT$BWT, DAT$PrematureLabours, TEST = "Means", DRAW_STEPS = T)
## A: It can be seen that babies born without previous premature labours
## tended to be heavier, while babies born to women with previous premature
## labours tended to be lighter.
PlotMetricBySplit(DAT$BWT,DAT$PrematureLabours,TYPE="Boxplot",COL=c(4,3),
                  MLAB="Birth Weight in Grams")
## -> noPL covers a wider range of weights.

#----------------------------------------------------------------------------
## Hypertension
PlotMetricBySplit(DAT$BWT, DAT$Hypertension, TEST = "Means", DRAW_STEPS = T)
## A: It can be seen that babies born to mothers without hypertension were
# heavier than babies born to mothers with hypertension.
PlotMetricBySplit(DAT$BWT,DAT$Hypertension,TYPE="Boxplot",COL=c(4,3),
                  MLAB="Birth Weight in Grams")

## -> noHT covers a wider range of weights.

#----------------------------------------------------------------------------
## Uterine Irritability
PlotMetricBySplit(DAT$BWT, DAT$UterineIrritability, TEST = "Means", DRAW_STEPS = T)
## A: When no uterine irritability is present, babies are heavier than
## when uterine irritability is present.
PlotMetricBySplit(DAT$BWT,DAT$UterineIrritability,TYPE="Boxplot",COL=c(4,3),
                  MLAB="Birth Weight in Grams")

## -> noUI covers a wider range of weights.

#----------------------------------------------------------------------------
## NVisits
PlotMetricBySplit(DAT$BWT, DAT$Nvisits, TEST = "Means", DRAW_STEPS = T)
## A: For physician visits during the first trimester, the birth weights
## do not appear to differ clearly depending on whether a woman visited
## a physician 0, 1, or more than 2 times.
PlotMetricBySplit(DAT$BWT,DAT$Nvisits,TYPE="Boxplot",COL=c(4,3),
                  MLAB="Birth Weight in Grams")
## -> There is one outlier in the 2+ visits group.


# (1.3) Estimate the group differences
# Factors: "LOW" "Race" "White" "Smoke" "PrematureLabours" "Hypertension"
# "UterineIrritability" "Nvisits"
#----------------------------------------------------------------------------
# Group differences can be identified using the CompareMetricBySplit function.
# OneWayTest: Tests whether two or more samples from normal distributions have
# the same means. The variances are not necessarily assumed to be equal.
## Confidence interval and p-value
## A p-value of 0.05 is considered significant; this allows us to
## reject the null hypothesis that "there is a difference."
#----------------------------------------------------------------------------
CompareMetricBySplit(DAT,"BWT","LOW",DIGITS=1)
# -> p-value < 1e-04, well below 0.05, indicating a statistically significant difference.
CompareMetricBySplit(DAT,"BWT","Race",DIGITS=1)
# -> p-value of 0.00877, well below 0.05, indicating a statistically significant difference.
CompareMetricBySplit(DAT,"BWT","White",DIGITS=1)
# -> p-value of 0.00224, below 0.05, indicating a statistically significant difference.
CompareMetricBySplit(DAT,"BWT","Smoke",DIGITS=1)
# p-value of 0.007 is below 0.05, indicating a statistically significant difference.
CompareMetricBySplit(DAT,"BWT","PrematureLabours",DIGITS=1)
# p-value of 0.006 is below 0.05, indicating a statistically significant difference.
CompareMetricBySplit(DAT,"BWT","Hypertension",DIGITS=1)
# p-value of 0.133 is relatively high, providing no evidence of a difference.
CompareMetricBySplit(DAT,"BWT","UterineIrritability",DIGITS=1)
# p-value of 0.000455 is very low, indicating a statistically significant difference.
CompareMetricBySplit(DAT,"BWT","Nvisits",DIGITS=1)
# p-value of 0.203 is relatively high, providing no evidence of a difference.


# (1.4) Investigate the relationship between birth weight and
#       potentially predictive metric variables
#----------------------------------------------------------------------------
# MetricVars: "AGE" "LWT" "WeightMother" "PTL" "FTV" "BWT"
# cor: The correlation coefficient can take values between -1 and 1.
# Values below zero indicate a negative relationship between the variables,
# while values above zero indicate a positive relationship.
# The closer the correlation coefficient is to 1 (or -1),
# the stronger the relationship between the variables.
# A value of 0 indicates no linear correlation.
# TODO: T02 p.67 for interpretation of the correlation coefficient
#----------------------------------------------------------------------------
ScatterPlot(DAT$BWT,DAT$AGE)
cor(DAT$BWT,DAT$AGE,use="pairwise.complete.obs")

# -> A correlation of 0.0903 is close to 0, indicating a weak positive
# relationship.
ScatterPlot(DAT$BWT,DAT$LWT)
cor(DAT$BWT,DAT$LWT,use="pairwise.complete.obs")

# -> A correlation of 0.1857 indicates a weak positive relationship.
ScatterPlot(DAT$BWT,DAT$WeightMother)
cor(DAT$BWT,DAT$WeightMother,use="pairwise.complete.obs")
# -> A correlation of 0.1857 indicates a weak positive relationship.
ScatterPlot(DAT$BWT,DAT$PTL)
# The plot does not show a clear relationship. Most data points have a PTL
# value of 0. There are too few data points to establish a relationship.
cor(DAT$BWT,DAT$PTL,use="pairwise.complete.obs")
# -> A correlation of -0.1546534 indicates a weak negative relationship.
ScatterPlot(DAT$BWT,DAT$FTV)
cor(DAT$BWT,DAT$FTV,use="pairwise.complete.obs")
# -> A correlation of 0.05831777 indicates a very weak positive relationship.

# All metric variables appear to have limited predictive value with respect
# to birth weight, since their correlations are very weak. The scatter plots
# also showed that many data points share the same value, for example,
# the value 0 for PTL. This makes it difficult to identify a correlation.



# (2) Factors influencing low birth weight as a binary variable
# Factors: "Race" "White" "Smoke" "PrematureLabours" "Hypertension"
# "UterineIrritability" "Nvisits"

# (2.1) Investigate the relationship between the binary variable LOW and
#       potentially predictive factor variables
#----------------------------------------------------------------------------
# Odds ratio: A measure used to assess the strength of an association.
# More specifically, the odds ratio indicates the extent to which the
# presence or absence of characteristic A is associated with the presence
# or absence of another characteristic B.
# If the odds ratio is greater than 1, this may indicate an association
# between characteristic A and characteristic B, where the presence of
# characteristic A is associated with higher odds of characteristic B.
#----------------------------------------------------------------------------
BinaryAssociation((DAT),TYPE="OddsRatio")

CrossTabs(DAT$LOW, DAT$Race, TYPE="COL", PVALUE = T)
# With a value of 0.08, the null hypothesis is retained.
# There is therefore no strong association between LOW and Race.
mosaicplot(prop.table(table(DAT$Race, DAT$LOW)), col=c(3,2))

CrossTabs(DAT$LOW, DAT$White, TYPE="COL", PVALUE = T)
mosaicplot(prop.table(table(DAT$White, DAT$LOW)), col=c(3,2))
# A p-value of 0.042 indicates a statistically significant difference,
# since it is below the significance level of 0.05. There is an association
# between LOW and White. Compared with Race, this association arises because
# the "other" and "black" categories have been combined into a group called
# "nonwhite".

CrossTabs(DAT$LOW, DAT$Smoke, TYPE="COL", PVALUE = T)
mosaicplot(prop.table(table(DAT$Smoke, DAT$LOW)), col=c(3,2))
# The p-value is below 0.05, indicating an association between LOW and Smoke.

CrossTabs(DAT$LOW, DAT$PrematureLabours, TYPE="COL", PVALUE = T)
mosaicplot(prop.table(table(DAT$PrematureLabours, DAT$LOW)), col=c(3,2))
# A p-value of 0.000475 indicates a highly statistically significant
# difference between LOW and PrematureLabours.

CrossTabs(DAT$LOW, DAT$Hypertension, TYPE="COL", PVALUE = T)
mosaicplot(prop.table(table(DAT$Hypertension, DAT$LOW)), col=c(3,2))
# A p-value of 0.0763 means that the null hypothesis is retained.
# The difference between Hypertension and LOW does not appear to be statistically
# significant. However, it should also be noted that only 12 women in the
# dataset had hypertension, while most did not.

CrossTabs(DAT$LOW, DAT$UterineIrritability, TYPE="COL", PVALUE = T)
mosaicplot(prop.table(table(DAT$UterineIrritability, DAT$LOW)), col=c(3,2))
# A p-value of 0.0355 indicates a statistically significant difference
# between LOW and uterine irritability.

CrossTabs(DAT$LOW, DAT$Nvisits, TYPE="COL", PVALUE = T)
mosaicplot(prop.table(table(DAT$Nvisits, DAT$LOW)), col=c(3,2))
# A p-value of 0.281 means that the null hypothesis is retained, since
# there is no statistically significant difference between Nvisits and LOW.

# (2.3) Estimate the group differences
# A small p-value (typically < 0.05) indicates statistically significant
# differences between groups and therefore suggests rejecting the null
# hypothesis (that there is no difference).

CompareSuccessRatesBySplit(DAT,FAC="Race",SPLIT="LOW")
# A high p-value of 0.277 provides no evidence of a statistically significant difference.
CompareSuccessRatesBySplit(DAT,FAC="White",SPLIT="LOW")
# A low p-value below 0.04 indicates a statistically significant difference.
CompareSuccessRatesBySplit(DAT,FAC="Smoke",SPLIT="LOW")
# A low p-value below 0.03 indicates a statistically significant difference.
CompareSuccessRatesBySplit(DAT,FAC="PrematureLabours",SPLIT="LOW")
# A low p-value below 0.000475 indicates a statistically significant difference.
CompareSuccessRatesBySplit(DAT,FAC="Hypertension",SPLIT="LOW")
# A p-value of 0.0763 provides no evidence of a statistically significant difference.
CompareSuccessRatesBySplit(DAT,FAC="UterineIrritability",SPLIT="LOW")
# A low p-value below 0.0355 indicates a statistically significant difference.
CompareSuccessRatesBySplit(DAT,FAC="Nvisits",SPLIT="LOW")
# A high p-value of 0.249 provides no evidence of a difference.

# (2.4) Investigate the relationship between LOW and potentially predictive
#       metric variables
#       (One of the metric variables does not make sense to use. Which one?)
## MetricVars: "AGE" "LWT" "WeightMother" "PTL" "FTV" "BWT"
#----------------------------------------------------------------------------
# Relationship between a binary and a metric variable
# ECDF plot: Plot the empirical cumulative distribution functions of the
# binary and metric variables.
# Differences in the distributions may indicate an association.
#
#----------------------------------------------------------------------------
PlotMetricBySplit(DAT$AGE, DAT$LOW, TEST = "Means")
# The curves are relatively close together, suggesting that low birth weight
# can occur in both younger and older women.
t.test(DAT$AGE ~ DAT$LOW)
# p-value = 0.07834. Since it is greater than 0.05, this provides no evidence
# of a statistically significant relationship between AGE and LOW.

PlotMetricBySplit(DAT$WeightMother, DAT$LOW, TEST = "Means")
# The curves are relatively close together, but a slight difference between
# LWT and LOW can be observed. Women with lower body weight appear more likely
# to have babies with low birth weight, while women with higher body weight
# appear more likely to have babies with normal birth weight.
t.test(DAT$WeightMother ~ DAT$LOW)
# The p-value = 0.01308 indicates a statistically significant relationship
# between LOW and WeightMother.

PlotMetricBySplit(DAT$PTL, DAT$LOW, TEST = "Means")
# The PTL scale is very limited, making the ECDF plot difficult to interpret.
t.test(DAT$PTL ~ DAT$LOW)
# p-value = 0.01211, indicating a statistically significant relationship.

PlotMetricBySplit(DAT$FTV, DAT$LOW, TEST = "Means")
# The data points are very close together, making the ECDF plot
# uninformative for interpretation.
t.test(DAT$FTV ~ DAT$LOW)
# p-value = 0.3848. Since it is greater than 0.05, this provides no evidence
# of a statistically significant difference.

PlotMetricBySplit(DAT$BWT, DAT$LOW, TEST = "Means")
# Comparing the metric variable BWT with LOW is again meaningless,
# since LOW is calculated from BWT!
t.test(DAT$BWT ~ DAT$LOW) #also meaningless!

# Interpret your results.

# (3) Associations
# (3.1) Is there an association between Smoke and Race?
## Relationship between two categorical variables
# Comparison of the proportion of smokers by race
#----------------------------------------------------------------------------
# chisq.test(data$Smoke, data$Race) -> a small p-value indicates a statistically
# significant difference.
# Mosaic plot -> If a pattern can be identified in the distribution,
# this indicates a possible difference.
#----------------------------------------------------------------------------

# Visualization:
mosaicplot(table(DAT$Race, DAT$Smoke), col=c(3,2))
# A pattern can be observed. People categorized as "black" or "other"
# smoke less frequently than people categorized as "white".

# Numerical representation:
tt<-table(DAT$Race, DAT$Smoke)
prop.test(tt[,1],apply(tt,1,sum))
# -> The p-value of 1.865e-05 is very small, indicating a statistically
# significant difference between smoking status and RACE.
# The proportion test also shows that 45% of people in the "white" category,
# 61% in the "black" category, and 82% in the "other" category are non-smokers.
# There therefore appears to be an association.



# (3.2) Which binary variables are associated?
# Factors: "Race" "White" "Smoke" "PrematureLabours" "Hypertension"
# "UterineIrritability" "Nvisits"
BinaryAssociation((DAT),TYPE="YuleY")
# Yule's Y:
# Y > 0: positive association between the two variables
# Y < 0: negative association between the two variables
# Y = 0: no association between the two variables.

# All variables with a value above or below 0 are associated.
# Some associations are stronger than others.

# According to the results, HT and UI are strongly negatively associated.
# However, when examining this again using an odds ratio, it can be seen
# that there is no association here, since the value is 0!
BinaryAssociation((DAT),TYPE="OddsRatio")
# The strongest associations are between LOW and PrematureLabours,
# LOW and Hypertension, and UI and PrematureLabours.

# Submission: Executable, commented, and interpreted R script

#!! If you work together in groups:
#!!   A maximum of two people may work together.
#!!   Each person must be able to explain the script!!

# Deadline: MON 05.02.2023