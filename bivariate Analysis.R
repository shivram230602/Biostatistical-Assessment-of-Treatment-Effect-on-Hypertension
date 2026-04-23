data=read.csv(file.choose(),stringsAsFactors = TRUE)
data
## Cross tabulation
#Treatment group vs Response
table(data$Treatment_Group,data$Response)

#Gender vs Response
table(data$Gender,data$Response)

#Diabetes Status vs Response
table(data$Diabetes_Status,data$Response)

#Alcohol vs Response
table(data$Alcohol_Status,data$Response)


## Test of association chi square test
##Treatment group vs Response
#hypothesis
#H₀: Treatment Group and Response are independent.(No association)
# vs
#H₁: Treatment Group and Response are associated.

chisq.test(data$Treatment_Group,data$Response)

# Reject H0.
#interpretation
## There is  statistically significant association between Treatment Group and Response.


##Gender vs Response
#hypothesis
#H₀: Gender and Response are independent.(No association)
# vs
#H₁: Gender and Response are associated.
chisq.test(data$Gender,data$Response)
# Accept H0.
#interpretation
## There is no statistically significant association between Gender and Response.

##Alcohol vs Response
#hypothesis
#H₀: Alcohol and Response are independent.(No association)
# vs
#H₁: alcohol and Response are associated.

chisq.test(data$Alcohol_Status,data$Response)
# Reject H0.
#interpretation
## There is statistically significant association between Alcohol and Response.

##Smoking  vs Response
#hypothesis
#H₀: smoking and Response are independent.(No association)
# vs
#H₁: smoking and Response are associated.

chisq.test(data$Smoking_Status,data$Response)
# Reject H0.
#interpretation
## There is statistically significant association between smoking and Response.

## diabetes vs Response
#hypothesis
#H₀: diabetes and Response are independent.(No association)
# vs
#H₁: diabetes and Response are associated.

chisq.test(data$Response,data$Diabetes_Status)
# Reject H0.
#interpretation
## There is statistically significant association between diabetes and Response.

## Anova
# Hypothesis
# H0:The mean systolic BP is equal across all treatment groups.
#H1:At least one treatment group has a different mean systolic BP.
diff=data$Baseline_BP-data$BP_Week12
model=lm(diff~data$Treatment_Group,data = data)
summary(model)
anova(model)

#
#There is no statistically significant difference 
# in mean systolic blood pressure among the treatment groups (p = 0.7981).

# we Accept H0.

# Baseline vs BMI Category
# Hypothesis
#H0:The mean baseline BP is equal across all BMI categories vs
#H1: At least one BMI category has a different mean baseline BP.
data$BMI_Category = as.factor(data$BMI_Category)

model <- aov(Baseline_BP ~ BMI_Weight_Category, data = data)
summary(model)
TukeyHSD(model)
# interpretation
#There is a statistically  significant difference in mean baseline blood pressure across BMI categories (p = 0.00859).

## one sample t test

# one sample t test for placebo
#H0: Mean difference in BP for Placebo group = 0 vs
#H1:Mean difference in BP for Placebo group ≠ 0
data1=data[(data$Treatment_Group=="Placebo"),]
diff1=data1$Baseline_BP-data1$BP_Week12
t.test(diff1,mu=0)

#interpretation
#There was a significant reduction in systolic BP in the Placebo group (t = 26.68, p < 0.001), with a mean decrease of 21.47. mmHg.


#one sample t test Drug A
#H0: Mean difference in BP for Drug A group = 0 vs
#H1:Mean difference in BP for Drug A group ≠ 0
data1=data[(data$Treatment_Group=="Drug A"),]
diff1=data1$Baseline_BP-data1$BP_Week12
t.test(diff1,mu=0)
#interpretation
###There was a significant reduction in systolic BP in the Drug A group (t = 29.21, p < 0.0001), with a mean decrease of 22.18 mmHg.


#one sample t test Drug B
#H0: Mean difference in BP for Drug B group = 0 vs
#H1:Mean difference in BP for Drug B group ≠ 0
data1=data[(data$Treatment_Group=="Drug B"),]
diff1=data1$Baseline_BP-data1$BP_Week12
t.test(diff1,mu=0)
###There was a significant reduction in systolic BP in the Drug B group (t = 26.09, p < 0.0001), with a mean decrease of 22.05 mmHg.


## Paired t test

# Hypothesis
#H₀: Mean Baseline BP = Mean Week 12 BP vs
#H1: H₁: Mean Baseline BP ≠ Mean Week 12 BP

diff=data$Baseline_BP - data$BP_Week12
t.test(data$Baseline_BP, data$BP_Week12 ,paired = TRUE)

# interpretation
##There was a statistically significant reduction in systolic BP from baseline to Week 12 (t = 47.27, p < 0.0001), with a mean decrease of 21.90 mmHg



#independent t test

# Hypothesis
#H₀: Mean BP change is equal in males and females
#H₁: Mean BP change differs between males and females

t.test(diff~data$Gender)

##interpretation
## There was no statistically significant difference in mean BP reduction between females and males (t = -0.6262, p = 0.5313).
#The mean reduction was 21.61 mmHg in females and 22.19 mmHg in males

## Paired t test

# Hypothesis
#H₀: Mean Baseline BP = Mean Week 4 BP vs
#H1: H₁: Mean Baseline BP ≠ Mean Week 4 BP

diff=data$Baseline_BP - data$BP_Week4
t.test(data$Baseline_BP, data$BP_Week4 ,paired = TRUE)

#interpretation
#There was a statistically significant reduction in systolic BP from baseline to Week 4 (t = 21.41, p < 0.0001).
#The mean decrease in BP was 11.45 mmHg

#independent t test

# Hypothesis
#H₀: Mean BP change is equal in males and females
#H₁: Mean BP change differs between males and females

t.test(diff~data$Gender)

#interpretation
#There is no statistically significant difference in BP reduction between females and males (t = -1.0586, p = 0.2901).
#Females had a mean reduction of 10.885 mmHg, while males had 12.017 mmHg

