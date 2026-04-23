data=read.csv(file.choose())
data
# Univariate Analysis
##Gender Wise
freq <- table(data$Gender)
perc <- round(prop.table(freq) * 100, 2)

gender_table <- data.frame(
  Frequency = freq,
  Percentage = perc
)

gender_table

# pie chart
freq <- table(data$Gender)

pie(freq,
    labels = paste(names(freq),
                   round(prop.table(freq)*100,1), "%"),
    col = c("lightblue","pink"),
    main = "Gender Distribution")

##smoking status
freq <- table(data$Smoking_Status)
perc <- round(prop.table(freq) * 100, 2)

smokings_status_table <- data.frame(
  Frequency = freq,
  Percentage = perc
)

smokings_status_table

# pie chart
freq <- table(data$Smoking_Status)

pie(freq,
    labels = paste(names(freq),
                   round(prop.table(freq)*100,1), "%"),
    col =  c("lightblue","pink"),
    main = " smoking status Distribution")

##Alcohol Status

freq <- table(data$Alcohol_Status)
perc <- round(prop.table(freq) * 100, 2)

alcohol_status_table <- data.frame(
  Frequency = freq,
  Percentage = perc
)

alcohol_status_table

# pie chart
freq <- table(data$Alcohol_Status)

pie(freq,
    labels = paste(names(freq),
                   round(prop.table(freq)*100,1), "%"),
    col = c("lightblue","pink"),
    main = " alcohol status Distribution")



##Diabetes status 
freq <- table(data$Diabetes_Status)
perc <- round(prop.table(freq) * 100, 2)

Diabetes_status_table <- data.frame(
  Frequency = freq,
  Percentage = perc
)

Diabetes_status_table

# pie chart
freq <- table(data$Diabetes_Status)

pie(freq,
    labels = paste(names(freq),
                   round(prop.table(freq)*100,1), "%"),
    col =  c("lightblue","pink"),
    main = "Diabetes status Distribution")


##  event

freq <- table(data$Event)
perc <- round(prop.table(freq) * 100, 2)

event_table <- data.frame(
  Frequency = freq,
  Percentage = perc
)

event_table

# pie chart
freq <- table(data$Event)

pie(freq,
    labels = paste(names(freq),
                   round(prop.table(freq)*100,1), "%"),
    col =  c("lightblue","pink"),
    main = "event Distribution")

##Response
freq <- table(data$Response)
perc <- round(prop.table(freq) * 100, 2)

Response_table <- data.frame(
  Frequency = freq,
  Percentage = perc
)

Response_table

# pie chart
freq <- table(data$Response)

pie(freq,
    labels = paste(names(freq),
                   round(prop.table(freq)*100,1), "%"),
    col =  c("lightblue","pink"),
    main = "Response Distribution")

## Treatment Group

freq <- table(data$Treatment_Group)
perc <- round(prop.table(freq) * 100, 2)

Treatment_Group_table <- data.frame(
  Frequency = freq,
  Percentage = perc
)

Treatment_Group_table

# pie chart
freq <- table(data$Treatment_Group)

pie(freq,
    labels = paste(names(freq),
                   round(prop.table(freq)*100,1), "%"),
    col = c("lightblue","pink","red"),
    main = "Treatment Group Distribution")
# bar Plot
freq <- table(data$Treatment_Group)

barplot(freq,
        main = "Distribution of Treatment Group",
        xlab = "Treatment Group",
        ylab = "Frequency",
        col = c("skyblue", "orange", "lightgreen"))
summary(data$Age)


# for continuous variables Summary statistics
# Age
Mean = mean(data$Age, na.rm = TRUE)
Mean
Median = median(data$Age, na.rm = TRUE)
Median
SD = sd(data$Age, na.rm = TRUE)
SD
summary(data$Age)
# Box Plot
boxplot(data$Age,
        main = "Box Plot",
        col = "lightblue")

# Q-Q Plot
qqnorm(data$Age)
qqline(data$Age, col = "red")





#Cholesterol level
Mean = mean(data$Cholesterol_level, na.rm = TRUE)
Mean
Median = median(data$Cholesterol_level, na.rm = TRUE)
Median
SD = sd(data$Cholesterol_level, na.rm = TRUE)
SD
summary(data$Cholesterol_level)
# Box Plot
boxplot(data$Cholesterol_level,
        main = "Box Plot",
        col = "lightblue")

# Q-Q Plot
qqnorm(data$Cholesterol_level)
qqline(data$Cholesterol_level, col = "red")

##Baseline BP

Mean = mean(data$Baseline_BP, na.rm = TRUE)
Mean
Median = median(data$Baseline_BP, na.rm = TRUE)
Median
SD = sd(data$Baseline_BP, na.rm = TRUE)
SD
summary(data$Baseline_BP)
# Box Plot
boxplot(data$Baseline_BP,
        main = "Box Plot",
        col = "lightblue")

# Q-Q Plot
qqnorm(data$Baseline_BP)
qqline(data$Baseline_BP, col = "red")



##BP_Week4
Mean = mean(data$BP_Week4, na.rm = TRUE)
Mean
Median = median(data$BP_Week4, na.rm = TRUE)
Median
SD = sd(data$BP_Week4, na.rm = TRUE)
SD
summary(data$BP_Week4)
# Box Plot
boxplot(data$BP_Week4,
        main = "Box Plot",
        col = "lightblue")

# Q-Q Plot
qqnorm(data$BP_Week4)
qqline(data$BP_Week4, col = "red")

##BP_Week8
Mean = mean(data$BP_Week8, na.rm = TRUE)
Mean
Median = median(data$BP_Week8, na.rm = TRUE)
Median
SD = sd(data$BP_Week8, na.rm = TRUE)
SD
summary(data$BP_Week8)
# Box Plot
boxplot(data$BP_Week8,
        main = "Box Plot",
        col = "lightblue")

# Q-Q Plot
qqnorm(data$BP_Week8)
qqline(data$BP_Week8, col = "red")

##BP_Week12
Mean = mean(data$BP_Week12, na.rm = TRUE)
Mean
Median = median(data$BP_Week12, na.rm = TRUE)
Median
SD = sd(data$BP_Week12, na.rm = TRUE)
SD
summary(data$BP_Week12)
# Box Plot
boxplot(data$BP_Week12,
        main = "Box Plot",
        col = "lightblue")

# Q-Q Plot
qqnorm(data$BP_Week12)
qqline(data$BP_Week12, col = "red")


##Time to event
Mean = mean(data$Time_to_Event, na.rm = TRUE)
Mean
Median = median(data$Time_to_Event, na.rm = TRUE)
Median
SD = sd(data$Time_to_Event, na.rm = TRUE)
SD
summary(data$Time_to_Event)
# Box Plot
boxplot(data$Time_to_Event,
        main = "Box Plot",
        col = "lightblue")
# Histogram
hist(data$Time_to_Event)

