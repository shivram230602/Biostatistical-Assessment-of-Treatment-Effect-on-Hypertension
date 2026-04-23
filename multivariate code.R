data=read.csv(file.choose(),stringsAsFactors = TRUE)
data

##Repeated measure anova
#H₀: Mean BP is the same across treatment groups.
#H₁: At least one treatment group has a different mean BP.


# RM ANOVA COMPLETE CODE

# Load libraries
library(tidyr)
library(ez)
library(nortest)



data_long <- pivot_longer(data,
                          cols = c(Baseline_BP, BP_Week4, BP_Week8, BP_Week12),
                          names_to = "Time",
                          values_to = "BP")


# Convert variables to factors

data_long$Patient_ID <- as.factor(data_long$Patient_ID)
data_long$Treatment_Group <- as.factor(data_long$Treatment_Group)
data_long$Time <- as.factor(data_long$Time)


# Run RM ANOVA (ezANOVA)

ez_result <- ezANOVA(
  data = data_long,
  dv = BP,
  wid = Patient_ID,
  within = .(Time),
  between = .(Treatment_Group),
  detailed = TRUE,
  type = 3
)

print(ez_result)


# Assumption checks


# Normality test
shapiro.test(data_long$BP)

# QQ Plot
qqnorm(data_long$BP)
qqline(data_long$BP)

# Histogram + density
hist(data_long$BP,
     probability = TRUE,
     main = "Histogram of BP",
     xlab = "Blood Pressure",
     col = "lightblue")

lines(density(data_long$BP), col = "blue", lwd = 2)

# Anderson-Darling test
ad.test(data_long$BP)


# Alternative RM ANOVA (aov)

model <- aov(BP ~ Treatment_Group * Time +
               Error(Patient_ID/Time),
             data = data_long)

summary(model)


#BP significantly changed over time, but there was no significant difference between treatment groups and no significant treatment-by-time interaction.
#This suggests that all treatment groups showed similar BP trends over time.

#Cox model
library(survival)
data$Treatment_Group <- as.factor(data$Treatment_Group)

data$Treatment_Group=relevel(data$Treatment_Group,ref="Placebo")

cox_model <- coxph(Surv(Time_to_Event,Event) ~ Treatment_Group,
                   data = data)

summary(cox_model)


# ================================
# BINARY LOGISTIC REGRESSION
# ================================

# Convert categorical variables to factors
data$Gender <- as.factor(data$Gender)
data$Treatment_Group <- as.factor(data$Treatment_Group)
data$Smoking_Status <- as.factor(data$Smoking_Status)
data$Alcohol_Status <- as.factor(data$Alcohol_Status)
data$Diabetes_Status <- as.factor(data$Diabetes_Status)
data$BMI_Category <- as.factor(data$BMI_Weight_Category)


# Fit Logistic Regression Model

model_logit <- glm(Response ~ Age + Gender +BMI_Weight_Category + Smoking_Status +
                     Alcohol_Status + Diabetes_Status +
                     Cholesterol_Level + Treatment_Group + Baseline_BP,
                   family = binomial(link = "logit"),
                   data = data)

summary(model_logit)


# Odds Ratios (IMPORTANT)

exp(coef(model_logit))


# Confidence Intervals for OR

exp(confint(model_logit))


# Predicted Probabilities

pred_prob <- predict(model_logit, type = "response")


# Classification (0.5 cutoff)

pred_class <- ifelse(pred_prob > 0.5, 1, 0)


# Confusion Matrix

table(Predicted = pred_class, Actual = data$Response)


# Accuracy

mean(pred_class == data$Response)

remove.packages(c("rlang", "vctrs", "ggplot2", "survminer"))
install.packages(c("rlang", "vctrs", "ggplot2", "survminer"))
library(survival)
library(survminer)

ggsurvplot(
  survfit(Surv(Time_to_Event, Event) ~ Treatment_Group, data = data),
  data = data,
  pval = TRUE,
  conf.int = TRUE,
  risk.table = TRUE,
  legend.title = "Treatment",
  legend.labs = c("Control", "Drug A", "Drug B"),
  xlab = "Time",
  ylab = "Survival Probability",
  palette = c("#E7B800", "#2E9FDF", "#FC4E07")
)

