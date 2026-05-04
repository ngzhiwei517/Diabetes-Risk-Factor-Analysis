#MH3511 Lab Project Diabetes
library(haven)
library(dplyr)

diabetes_raw2023 <- read_xpt("LLCP2023XPT/LLCP2023.XPT",
                             col_select=c(DIABETE4,`_AGEG5YR`,SEXVAR,INCOME3,`_INCOMG1`,`_BMI5`,`_RFHYPE6`,
                                          `TOLDHI3`,SMOKE100,SMOKDAY2,CVDSTRK3,`_MICHD`,`_TOTINDA`,`_RFDRHV8`,
                                          MEDCOST1,`_RFHLTH`,MENTHLTH,PHYSHLTH,DIFFWALK, `_HLTHPL1`, `_EDUCAG`
                                          
                             ))
diabetes_raw2023
#Renaming for sanity
names(diabetes_raw2023)[names(diabetes_raw2023) == "_BMI5"] <- "BMI"
names(diabetes_raw2023)[names(diabetes_raw2023) == "SEXVAR"] <- "SEX"
names(diabetes_raw2023)[names(diabetes_raw2023) == "_EDUCAG"] <- "EDUCATION"
names(diabetes_raw2023)[names(diabetes_raw2023) == "DIABETE4"] <- "DIABETES"
names(diabetes_raw2023)[names(diabetes_raw2023) == "CVDSTRK3"] <- "STROKE"
names(diabetes_raw2023)[names(diabetes_raw2023) == "_HLTHPL1"] <- "INSURANCE"
names(diabetes_raw2023)[names(diabetes_raw2023) == "MEDCOST1"] <- "MEDCOST"
names(diabetes_raw2023)[names(diabetes_raw2023) == "_RFHYPE6"] <- "HIGH_BP"
names(diabetes_raw2023)[names(diabetes_raw2023) == "TOLDHI3"] <- "HIGH_CHOL"
names(diabetes_raw2023)[names(diabetes_raw2023) == "SMOKDAY2"] <- "SMOKE_DAY"
names(diabetes_raw2023)[names(diabetes_raw2023) == "_TOTINDA"] <- "PHYS_ACTIVITY"
names(diabetes_raw2023)[names(diabetes_raw2023) == "INCOME3"] <- "INCOME" #This is just raw 'if your earn less than this, not grouped
names(diabetes_raw2023)[names(diabetes_raw2023) == "_INCOMG1"] <- "INCOME_GROUP_CATEGORISED" 
names(diabetes_raw2023)[names(diabetes_raw2023) == "_RFDRHV8"] <- "HVY_ALCOHOL"
names(diabetes_raw2023)[names(diabetes_raw2023) == "_MICHD"] <- "CHD_MI" #coronary heart disease or myocardial infarction
names(diabetes_raw2023)[names(diabetes_raw2023) == "_RFHLTH"] <- "GENHLTH"
names(diabetes_raw2023)[names(diabetes_raw2023) == "_AGEG5YR"] <- "AGE_CATEGORISED"

diabetes_raw2023$SMOKE100<-ifelse(diabetes_raw2023$SMOKE100 == "2", 0, diabetes_raw2023$SMOKE100) #Respond no
diabetes_raw2023$SMOKE_DAY[is.na(diabetes_raw2023$SMOKE_DAY)] <-0
diabetes_raw2023
diabetes_removed_NA2023<-na.omit(diabetes_raw2023)

#Removing bad values from each column
diabetes_cleaned_2023<-diabetes_removed_NA2023[!(diabetes_removed_NA2023$PHYSHLTH %in% c(77,99)) 
                                               & !(diabetes_removed_NA2023$MENTHLTH %in% c(77,99))
                                               & !(diabetes_removed_NA2023$MEDCOST %in% c(7,9))
                                               & !(diabetes_removed_NA2023$HIGH_CHOL %in% c(7,9))
                                               & !(diabetes_removed_NA2023$STROKE %in% c(7,9))
                                               & !(diabetes_removed_NA2023$DIABETES %in% c(7,9))
                                               & !(diabetes_removed_NA2023$EDUCATION %in% c(9))
                                               & !(diabetes_removed_NA2023$INCOME %in% c(77,99))
                                               & !(diabetes_removed_NA2023$INCOME_GROUP_CATEGORISED %in% c(9)) #calculated incomelvls, may delete if yall no need
                                               & !(diabetes_removed_NA2023$DIFFWALK %in% c(7,9))
                                               & !(diabetes_removed_NA2023$SMOKE100 %in% c(7,9))
                                               & !(diabetes_removed_NA2023$SMOKE_DAY %in% c(7,9))
                                               & !(diabetes_removed_NA2023$GENHLTH %in% c(7,9))
                                               & !(diabetes_removed_NA2023$PHYS_ACTIVITY %in% c(9))
                                               & !(diabetes_removed_NA2023$MENTHLTH %in% c(77,99))
                                               & !(diabetes_removed_NA2023$PHYSHLTH %in% c(77,99))
                                               & !(diabetes_removed_NA2023$HIGH_BP %in% c(9))
                                               & !(diabetes_removed_NA2023$AGE_CATEGORISED %in% c(14))
                                               & !(diabetes_removed_NA2023$HVY_ALCOHOL %in% c(9))
                                               & !(diabetes_removed_NA2023$INSURANCE %in% c(9))
                                               ,]
diabetes_cleaned_2023$SEX <- ifelse(diabetes_cleaned_2023$SEX == "1", 0, diabetes_cleaned_2023$SEX) #Male 
diabetes_cleaned_2023$SEX <- ifelse(diabetes_cleaned_2023$SEX == "2", 1, diabetes_cleaned_2023$SEX) #Female
diabetes_cleaned_2023$MEDCOST <- ifelse(diabetes_cleaned_2023$MEDCOST == "2", 0, diabetes_cleaned_2023$MEDCOST)
diabetes_cleaned_2023$HIGH_CHOL <- ifelse(diabetes_cleaned_2023$HIGH_CHOL == "2", 0, diabetes_cleaned_2023$HIGH_CHOL)
diabetes_cleaned_2023$STROKE <- ifelse(diabetes_cleaned_2023$STROKE == "2", 0, diabetes_cleaned_2023$STROKE)
diabetes_cleaned_2023$PHYS_ACTIVITY <- ifelse(diabetes_cleaned_2023$PHYS_ACTIVITY == "2", 0, diabetes_cleaned_2023$PHYS_ACTIVITY)
diabetes_cleaned_2023$GENHLTH <- ifelse(diabetes_cleaned_2023$GENHLTH == "2", 0, diabetes_cleaned_2023$GENHLTH)
diabetes_cleaned_2023$HIGH_BP <- ifelse(diabetes_cleaned_2023$HIGH_BP == "1", 0, diabetes_cleaned_2023$HIGH_BP)
diabetes_cleaned_2023$HIGH_BP <- ifelse(diabetes_cleaned_2023$HIGH_BP == "2", 1, diabetes_cleaned_2023$HIGH_BP)
diabetes_cleaned_2023$CHD_MI <- ifelse(diabetes_cleaned_2023$CHD_MI == "2", 0, diabetes_cleaned_2023$CHD_MI)
diabetes_cleaned_2023$DIFFWALK <- ifelse(diabetes_cleaned_2023$DIFFWALK == "2", 0, diabetes_cleaned_2023$DIFFWALK)
diabetes_cleaned_2023$HVY_ALCOHOL <- ifelse(diabetes_cleaned_2023$HVY_ALCOHOL == "1", 0, diabetes_cleaned_2023$HVY_ALCOHOL)
diabetes_cleaned_2023$HVY_ALCOHOL <- ifelse(diabetes_cleaned_2023$HVY_ALCOHOL == "2", 1, diabetes_cleaned_2023$HVY_ALCOHOL)
diabetes_cleaned_2023$MENTHLTH <- ifelse(diabetes_cleaned_2023$MENTHLTH == "88", 0, diabetes_cleaned_2023$MENTHLTH)
diabetes_cleaned_2023$PHYSHLTH <- ifelse(diabetes_cleaned_2023$PHYSHLTH == "88", 0, diabetes_cleaned_2023$PHYSHLTH)
diabetes_cleaned_2023$INSURANCE <- ifelse(diabetes_cleaned_2023$INSURANCE == "2", 0, diabetes_cleaned_2023$INSURANCE)
diabetes_cleaned_2023$BMI <-diabetes_cleaned_2023$`BMI`/100
diabetes_cleaned_2023 <- diabetes_cleaned_2023[diabetes_cleaned_2023$DIABETES!= 2, ]
diabetes_cleaned_2023$DIABETES <- ifelse(diabetes_cleaned_2023$DIABETES == 1, 1, 0)
diabetes_cleaned_2023$'log(BMI)' <-log(diabetes_cleaned_2023$BMI)
View(diabetes_cleaned_2023)
write.csv(diabetes_cleaned_2023, "updated_diabetes_cleaned_2023.csv", row.names = FALSE)


#Graphs
diabetesData=read.csv("updated_diabetes_cleaned_2023.csv",header=T)
library(ggplot2)
values<- c(length(which(diabetesData$SEX==0)),length(which(diabetesData$SEX==1)))
group<-c("Male", "Female")
values_diabetes <-c(length(which(diabetesData$DIABETES==0)),length(which(diabetesData$DIABETES==1)))
group_diabetes <- c("No Diabetes", "Has Diabetes")

ggplot(diabetesData, aes(x = as.factor(MEDCOST), fill = as.factor(DIABETES))) +
  geom_bar(position = "stack", color = "black") + 
  scale_fill_manual(values = c("lightblue", "salmon"), name="Status",labels=c("No Diabetes","Has Diabetes")) +
  scale_x_discrete(labels=c("No Issue", "Has Issues"))+
  labs(title = "Reported Issues of Receiving Treatment due to Cost",
       fill="Presence of Diabetes",
       x = "Response",
       y = "Frequency") +
  theme(axis.text.x = element_text(angle = 0, vjust = 1, hjust = 1))

ggplot(diabetesData, aes(x = as.factor(INSURANCE), fill = as.factor(DIABETES))) +
  geom_bar(position = "stack", color = "black") + 
  scale_fill_manual(values = c("lightblue", "salmon"), name="Status",labels=c("No Diabetes","Has Diabetes")) +
  scale_x_discrete(labels=c("No Insurance", "Has Insurance"))+
  labs(title = "Reported Medical Insurance",
       fill="Presence of Diabetes",
       x = "Response",
       y = "Frequency") +
  theme(axis.text.x = element_text(angle = 0, vjust = 1, hjust = 1))


ggplot(diabetesData, aes(x = as.factor(HIGH_BP), fill = as.factor(DIABETES))) +
  geom_bar(position = "stack", color = "black") + 
  scale_fill_manual(values = c("lightblue", "salmon"), name="Status",labels=c("No Diabetes","Has Diabetes")) +
  scale_x_discrete(labels=c("No High BP", "Has High BP"))+
  labs(title = "Presence of High Blood Pressure Issues",
       fill="Presence of Diabetes",
       x = "Response",
       y = "Frequency") +
  theme(axis.text.x = element_text(angle = 0, vjust = 1, hjust = 1))

ggplot(diabetesData, aes(x = as.factor(HVY_ALCOHOL), fill = as.factor(DIABETES))) +
  geom_bar(position = "stack", color = "black") + 
  scale_fill_manual(values = c("lightblue", "salmon"), name="Status",labels=c("No Diabetes","Has Diabetes")) +
  scale_x_discrete(labels=c("No", "Has Yes"))+
  labs(title = "Heavy Alcohol Consumption",
       fill="Presence of Diabetes",
       x = "Response",
       y = "Frequency") +
  theme(axis.text.x = element_text(angle = 0, vjust = 1, hjust = 1))


ggplot(diabetesData, aes(x = as.factor(STROKE), fill = as.factor(DIABETES))) +
  geom_bar(position = "fill", color = "black") +
  scale_fill_manual(values = c("lightblue", "salmon"), name="Status",labels=c("No Diabetes","Has Diabetes"))+
  scale_x_discrete(labels=c("Never Diagnosed", "Had Stroke Diagnosis"))+
  scale_y_continuous(labels = scales::percent) +
  labs(title = "Proportion of Diabetes by Stroke History", y = "Percentage", x="Response")

ggplot(diabetesData, aes(x = as.factor(DIFFWALK), fill = as.factor(DIABETES))) +
  geom_bar(position = "stack", color = "black") +
  scale_fill_manual(values = c("lightblue", "salmon"), name="Status",labels=c("No Diabetes","Has Diabetes"))+
  scale_x_discrete(labels=c("No Difficulty", "Has Difficulty"))+
  labs(title = "Difficulty Walking or Climbing Stairs", y = "Frequency", x="Response")
theme(axis.text.x = element_text(angle = 0, vjust = 1, hjust = 1))

ggplot(diabetesData, aes(x = as.factor(SMOKE_DAY), fill = as.factor(DIABETES))) +
  geom_bar(position = "stack", color = "black") +
  scale_fill_manual(values = c("lightblue", "salmon"), name="Status",labels=c("No Diabetes","Has Diabetes"))+
  scale_x_discrete(labels=c("Everyday", "Some Days", "Not At All"))+
  labs(title = "Smoked in the Past", y = "Frequency", x="Response")
theme(axis.text.x = element_text(angle = 0, vjust = 1, hjust = 1))

ggplot(diabetesData, aes(x = as.factor(SMOKE100), fill = as.factor(DIABETES))) +
  geom_bar(position = "stack", color = "black") +
  scale_fill_manual(values = c("lightblue", "salmon"), name="Status",labels=c("No Diabetes","Has Diabetes"))+
  scale_x_discrete(labels=c("No", "Yes"))+
  labs(title = "Smoked at least 100 Cigarettes in their Lifetime", y = "Frequency", x="Response")
theme(axis.text.x = element_text(angle = 0, vjust = 1, hjust = 1))

ggplot(diabetesData, aes(x = as.factor(CHD_MI), fill = as.factor(DIABETES))) +
  geom_bar(position = "stack", color = "black") +
  scale_fill_manual(values = c("lightblue", "salmon"), name="Status",labels=c("No Diabetes","Has Diabetes"))+
  scale_x_discrete(labels=c("No", "Yes"))+
  labs(title = "History of Coronary Heart Disease/Myocardial Infarction", y = "Frequency", x="Response")
theme(axis.text.x = element_text(angle = 0, vjust = 1, hjust = 1))

ggplot(diabetesData, aes(x = as.factor(EDUCATION), fill = as.factor(DIABETES))) +
  geom_bar(position = "stack", color = "black") +
  scale_fill_manual(values = c("lightblue", "salmon"), name="Status",labels=c("No Diabetes","Has Diabetes"))+
  scale_x_discrete(labels=c("No HS", "Graduated HS", "Attended College", "Graduated College"))+
  labs(title = "Level of Education", y = "Frequency", x="Response")
theme(axis.text.x = element_text(angle = 0, vjust = 1, hjust = 1))


ggplot(diabetesData, aes(x = as.factor(PHYS_ACTIVITY), fill = as.factor(DIABETES))) +
  geom_bar(position = "stack", color = "black") +
  scale_fill_manual(values = c("lightblue", "salmon"), name="Status",labels=c("No Diabetes","Has Diabetes"))+
  scale_x_discrete(labels=c("None", "At least Once"))+
  labs(title = "Exercise in Past 30 Days", y = "Frequency", x="Response")
theme(axis.text.x = element_text(angle = 0, vjust = 1, hjust = 1))


ggplot(diabetesData, aes(x = as.factor(AGE_CATEGORISED), fill = as.factor(DIABETES))) +
  geom_bar(position = "stack",color="black") +
  scale_fill_manual(values = c("lightblue", "salmon"), name="Status",labels=c("No Diabetes","Has Diabetes")) +
  labs(x = "Age Category", 
       fill = "Diabetes Status",
       title = "Age Distribution by Diabetes Status") +
  theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1))

ggplot(diabetesData, aes(x = PHYSHLTH, fill = as.factor(DIABETES))) +
  geom_histogram(binwidth = 1, boundary = 0, color = "white") +
  # log10 scale for the y-axis
  scale_y_log10() + 
  scale_fill_manual(values = c("lightblue", "salmon"), name="Status",labels=c("No Diabetes","Has Diabetes")) +
  labs(
    title = "Number of Days Physical Health Not Good (Log Scale)",
    x = "Number of Days",
    y = "Frequency (Log10)",
    fill = "Diabetes Status"
  ) +
  theme_classic()

ggplot(diabetesData, aes(x = MENTHLTH, fill = as.factor(DIABETES))) +
  geom_histogram(binwidth = 1, boundary = 0, color = "white") +
  # log10 scale for the y-axis
  scale_y_log10() + 
  scale_fill_manual(values = c("lightblue", "salmon"), name="Status",labels=c("No Diabetes","Has Diabetes")) +
  labs(
    title = "Number of Days Mental Health Not Good (Log Scale)",
    x = "Number of Days",
    y = "Frequency (Log10)",
    fill = "Diabetes Status"
  ) +
  theme_classic()

orderIncome <-c("<$15k","$15k-$25k", "$25k-$35k", "$35k-$45k", "$45k-$55k", "$55k-$65k","$65k-$75k", ">$75k")
diabetesData$Income_Range <- factor(diabetesData$INCOME_GROUP_CATEGORISED, levels=orderIncome)
ggplot(diabetesData, aes(x = Income_Range, fill = as.factor(DIABETES))) +
  geom_bar(binwidth = 1, boundary = 0, color = "white") +
  scale_fill_manual(values = c("lightblue", "salmon"), name="Status",labels=c("No Diabetes","Has Diabetes")) +
  labs(
    title = "Distribution of Income",
    x = "Income Per Annum",
    y = "Frequency",
    fill = "Diabetes Status"
  ) +
  theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1))

ggplot(diabetesData, aes(x = BMI, fill = as.factor(DIABETES))) +
  geom_histogram(binwidth = 1, boundary = 0, color = "white") +
  # log10 scale for the y-axis
  scale_y_log10() + 
  scale_fill_manual(values = c("lightblue", "salmon"), name="Legend",labels=c("No Diabetes","Has Diabetes")) +
  labs(
    title = "Histogram of log(BMI)",
    x = "BMI",
    y = "Frequency (Log10)",
    fill = "Diabetes Status"
  ) +
  theme_classic()

ggplot(diabetesData, aes(x = BMI, fill = as.factor(DIABETES))) +
  geom_histogram(binwidth = 1, boundary = 0, color = "black") +
  scale_fill_manual(values = c("lightblue", "salmon"), name="Legend",labels=c("No Diabetes","Has Diabetes")) +
  labs(
    title = "Distribution of BMI", x = "BMI", y = "Frequency", fill = "Diabetes Status") +
  theme_classic()

ggplot(diabetesData,aes(x=BMI, fill=as.factor(DIABETES)))+
  geom_boxplot(outliers=TRUE, color="black")+
  scale_fill_manual(values = c("lightblue", "salmon"), name="Legend",labels=c("No Diabetes","Has Diabetes")) +
  labs(title = "Box-and-Whisker of log(BMI)", x = "Percentage", y = "log(BMI)") +
  theme_classic()

#Pie charts (SEX and DIABETES)
df <- data.frame(group,values)
dfd<-data.frame(group_diabetes,values_diabetes)
df$label<-paste0(df$values, " (", round(df$values / sum(df$values) * 100, 1), "%)")
dfd$label1<-paste0(dfd$values_diabetes, " (", round(dfd$values_diabetes / sum(dfd$values_diabetes) * 100, 1), "%)")

ggplot(df, aes(x = "", y = values,fill = group)) +
  geom_bar(stat = "identity", width = 1) +
  scale_fill_manual(values = c("lightblue", "salmon"), name="Legend",labels=c("Female","Male")) +
  coord_polar("y", start = 0) +
  geom_text(aes(label = label), colour='black', position = position_stack(vjust = 0.5)) +
  theme_void() +
  labs(title = "Distribution of Sex")


ggplot(dfd, aes(x = "", y = values_diabetes,fill = group_diabetes)) +
  geom_bar(stat = "identity", width = 1) +
  scale_fill_manual(values = c("lightblue", "salmon"), name="Legend",labels=c("Has Diabetes","No Diabetes")) +
  coord_polar("y", start = 0) +
  geom_text(aes(label = label1), colour='black', position = position_stack(vjust = 0.5)) +
  theme_void() +
  labs(title = "Distribution of Diabetes")

#========================================================================================#

diabetesData=read.csv("updated_diabetes_cleaned_2023.csv",header=T)

#Numerical Data
#One-Sample t-Test and Confidence Interval for Population Mean BMI
t.test(diabetesData$BMI,mu=25)
boxplot(diabetesData$BMI,main="BMI Distribution")

qqnorm(diabetesData$BMI,main="QQPlot of BMI")
qqline(diabetesData$BMI,col="red")

#Categorical Data
#Chi-Square Goodness of Fit
diabetesData$DIABETES_BIN=ifelse(diabetesData$DIABETES == 1, 1, 0)
freq=table(diabetesData$DIABETES_BIN)
expected=c(0.88,0.12)
expectedFreq=sum(freq)*expected

chisq.test(freq,p=expected)

barData=rbind(Observed=freq,Expected=expectedFreq)
barplot(barData,
        beside=TRUE,
        legend=TRUE,
        col=c("grey","white"),
        ylab="Frequency",
        main="Observed vs Expected Diabetes Distribution")

#Chi-square test of independence (Diabetes vs HBP)
highBP=diabetesData[,c("DIABETES_BIN","HIGH_BP")]
tableHPB=table(highBP)
chisq.test(tableHPB)

barplot(prop.table(tableHPB, 1),
        beside=FALSE,
        legend=TRUE,
        col=c("gray", "white"),
        ylab="Proportion",
        main ="High Blood Pressure vs Diabetes")


#Chi-square test of independence (Diabetes vs Smoking)
smoker=diabetesData[,c("DIABETES_BIN","SMOKE100")]
tableSmoker=table(smoker)
chisq.test(tableSmoker)

barplot(prop.table(tableSmoker, 1),
        beside=FALSE,
        legend=TRUE,
        col=c("gray", "white"),
        ylab="Proportion",
        main ="Smoker vs Diabetes")

#Chi-square test of independence (Diabetes vs PhysActivity)
pa=diabetesData[,c("DIABETES_BIN","PHYS_ACTIVITY")]
tablePa=table(pa)
chisq.test(tablePa)

barplot(prop.table(tablePa, 1),
        beside=FALSE,
        legend=TRUE,
        col=c("gray", "white"),
        ylab="Proportion",
        main ="Physical Activity vs Diabetes")

df<-diabetesData

str(df)

#check number of diabetes and non diabetes
table(df$DIABETES)

# Make sure DIABETES, HIGH_BP, HEALTH, INCOME_GROUP_CATEGORISED are correct types
df$DIABETES               <- as.factor(df$DIABETES)
df$HIGH_BP                <- as.factor(df$HIGH_BP)
df$INCOME_GROUP_CATEGORISED <- as.factor(df$INCOME_GROUP_CATEGORISED)

# ══════════════════════════════════════════════════════════════════════════════
# 3.2.3.1  Two-Sample T-Test: Diabetes vs BMI
# ══════════════════════════════════════════════════════════════════════════════
# Step 1: F-test for equality of variance
# H₀: σ²₀ = σ²₁  (variances of non-diabetics and diabetics are equal)
# H₁: σ²₀ ≠ σ²₁  (variances are not equal)
var.test(BMI ~ DIABETES, data = df)

#since p value<0.05, reject H0, there is sufficient evidence to conclude that variances are not equal
#Hence, we use Welch T test

# Step 2: Welch t-test 
# H₀: μ₀ = μ₁  (mean BMI of non-diabetics equals mean BMI of diabetics)
# H₁: μ₀ ≠ μ₁  (mean BMI differs between the two groups)
t.test(BMI ~ DIABETES, data = df, var.equal = FALSE)

# ══════════════════════════════════════════════════════════════════════════════
# 3.2.3.2  Two-Sample T-Test: High Blood Pressure vs BMI
# ══════════════════════════════════════════════════════════════════════════════
table(df$HIGH_BP)
# Step 1: F-test
# H₀: σ²₀ = σ²₁  (variances of the two groups are equal)
# H₁: σ²₀ ≠ σ²₁  (variances are not equal)
var.test(BMI ~ HIGH_BP, data = df)
# since p<0.05 ,we reject H0, there is sufficient evidence to conclude that variance are not equal

# Step 2: t-test 
t.test(BMI ~ HIGH_BP, data = df, var.equal = FALSE)





# ══════════════════════════════════════════════════════════════════════════════
# 3.2.3.3  Kruskal-Wallis Test: BMI vs Income Group
# ══════════════════════════════════════════════════════════════════════════════
# Check sample size per group
table(df$INCOME_GROUP_CATEGORISED)

# Boxplot 
boxplot(BMI ~ INCOME_GROUP_CATEGORISED, data = df,
        main = "BMI by Income Group",
        xlab = "Income Group",
        ylab = "BMI",
        col  = "lightblue")


# ── Variance check (all pairwise) ─────────────────────────────────────────────
groups <- 1:7
results <- data.frame(pair = character(), pvalue = numeric(), stringsAsFactors = FALSE)

for (i in groups) {
  for (j in groups) {
    if (i < j) {
      x <- df$BMI[df$INCOME_GROUP_CATEGORISED == i]
      y <- df$BMI[df$INCOME_GROUP_CATEGORISED == j]
      p <- var.test(x, y)$p.value
      results <- rbind(results, data.frame(
        pair = paste(i, "vs", j),
        pvalue = round(p, 5),
        stringsAsFactors = FALSE
      ))
    }
  }
}

print(results)

# All pairs p < 0.05 → variance assumption completely violated
# → Cannot use ANOVA → proceed with Kruskal-Wallis

# ── Kruskal-Wallis Test ───────────────────────────────────────────────────────
kruskal.test(BMI ~ INCOME_GROUP_CATEGORISED, data = df)
# ── Post-hoc: Pairwise Wilcoxon ────────────
pairwise.wilcox.test(df$BMI, df$INCOME_GROUP_CATEGORISED,
                     p.adjust.method = "none")


rm(list=ls())

#===============================================================================#
#CHANGE updated_diabetes to where your df is stored
diabetesData <- read.csv("updated_diabetes_cleaned_2023.csv")

# Quick sanity check
str(diabetesData)

# =========================
# 1) Create log(BMI) and remove original BMI and income
# ========================

diabetesData$BMI <- NULL
diabetesData$INCOME <- NULL
diabetesData<- diabetesData[diabetesData$DIABETES != 2, ]
diabetesData$DIABETES <- ifelse(diabetesData$DIABETES == 1, 1, 0)

# =========================
# 2) Keep numeric columns (incl. 0/1 binaries)
# =========================

diabetesNumeric <- diabetesData[sapply(diabetesData, is.numeric)]

str(diabetesNumeric)

# Outcome column name (yours is Diabetes)
outcome_name <- "DIABETES"

# =========================
# 3) Clean rows first (keep outcome meaningful)
# =========================

# Remove rows with any non-finite values across numeric columns (Inf, -Inf, NaN)
diabetesNumeric <- diabetesNumeric[apply(diabetesNumeric, 1, function(r) all(is.finite(r))), ]

# Remove rows with NA outcome specifically
diabetesNumeric <- diabetesNumeric[!is.na(diabetesNumeric[[outcome_name]]), ]

# Remove remaining NA rows (consistent dataset)
diabetesNumeric <- na.omit(diabetesNumeric)

# =========================
# 4) Remove zero-variance predictors BUT NEVER drop the outcome
# =========================
sd_vals <- sapply(diabetesNumeric, function(x) sd(x, na.rm = TRUE))
keep_cols <- (sd_vals > 0) | (names(sd_vals) == outcome_name)
diabetesNumeric <- diabetesNumeric[, keep_cols, drop = FALSE]
str(diabetesNumeric)
# =========================
# 5) Correlation matrix + clustered heatmap
# =========================
cor_matrix <- cor(diabetesNumeric, use = "pairwise.complete.obs")

# Drop variables that still cause NA/Inf correlations (but keep outcome)
keep_mat <- apply(cor_matrix, 1, function(r) all(is.finite(r))) | rownames(cor_matrix) == outcome_name
cor_matrix <- cor_matrix[keep_mat, keep_mat]


#install.packages(c("ggplot2", "reshape2"))  # run once
library(ggplot2)
library(reshape2)


# ---- CLUSTERING ----
dist_mat <- as.dist(1 - cor_matrix)
hc <- hclust(dist_mat)
order_vars <- hc$labels[hc$order]
cor_mat2 <- cor_matrix[order_vars, order_vars]

# hide diagonal
diag(cor_mat2) <- NA

m <- melt(cor_mat2, na.rm = TRUE)

ggplot(m, aes(x = Var2, y = Var1, fill = value)) +
  geom_tile(color = "white", linewidth = 0.3) +
  geom_text(aes(label = ifelse(abs(value) >= 0.35, sprintf("%.2f", value), "")),
            size = 3) +
  scale_fill_gradient2(low = "#3b4cc0", mid = "white", high = "#b40426",
                       midpoint = 0, limits = c(-1, 1), name = "Correlation") +
  coord_fixed() +
  labs(title = "Clustered Correlation Heatmap of Diabetes Dataset") +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    axis.title = element_blank(),
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid = element_blank()
  )

#We notice high correlation between smoke_100 and smoke_day which introduces multicollinearity so we remove smoke_100
diabetesNumeric <- diabetesNumeric[, !(names(diabetesNumeric) %in% c("SMOKE100"))]
# =========================
# 5) Correlation matrix + clustered heatmap
# =========================
cor_matrix <- cor(diabetesNumeric, use = "pairwise.complete.obs")

# Drop variables that still cause NA/Inf correlations (but keep outcome)
keep_mat <- apply(cor_matrix, 1, function(r) all(is.finite(r))) | rownames(cor_matrix) == outcome_name
cor_matrix <- cor_matrix[keep_mat, keep_mat]


# ---- CLUSTERING ----
dist_mat <- as.dist(1 - cor_matrix)
hc <- hclust(dist_mat)
order_vars <- hc$labels[hc$order]
cor_mat2 <- cor_matrix[order_vars, order_vars]

# hide diagonal
diag(cor_mat2) <- NA

m <- melt(cor_mat2, na.rm = TRUE)

ggplot(m, aes(x = Var2, y = Var1, fill = value)) +
  geom_tile(color = "white", linewidth = 0.3) +
  geom_text(aes(label = ifelse(abs(value) >= 0.35, sprintf("%.2f", value), "")),
            size = 3) +
  scale_fill_gradient2(low = "#3b4cc0", mid = "white", high = "#b40426",
                       midpoint = 0, limits = c(-1, 1), name = "Correlation") +
  coord_fixed() +
  labs(title = "Clustered Correlation Heatmap of Diabetes Dataset") +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    axis.title = element_blank(),
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid = element_blank()
  )


#Now we move on to logistic regression

# =========================
# 6) Correlation with Diabetes (ranked, keeps sign)
# =========================
diab_cor <- cor_matrix[outcome_name, ]
diab_cor <- diab_cor[names(diab_cor) != outcome_name]

ranked_table <- data.frame(
  Variable = names(diab_cor),
  Correlation = as.numeric(diab_cor),
  AbsCorrelation = abs(as.numeric(diab_cor))
)
ranked_table <- ranked_table[order(-ranked_table$AbsCorrelation), ]
print(head(ranked_table, 20))

# Choose top N features
N <- 10
top_vars <- ranked_table$Variable[1:N]
top_vars

# =========================
# 7) Logistic regression with top features (interpretation-focused)
# =========================
formula_top <- as.formula(paste(outcome_name, "~", paste(top_vars, collapse = " + ")))
model <- glm(formula_top, data = diabetesNumeric, family = binomial)

summary(model)

# Odds ratios + 95% CI (interpretation-ready)
OR_CI <- exp(cbind(OR = coef(model), confint(model)))
print(OR_CI)

# =========================
# 8) Multicollinearity check (VIF)
# =========================
library(car)
print(vif(model))

# =========================
# 9) ROC + AUC (optional)
# =========================
library(pROC)
prob <- predict(model, type = "response")
roc_obj <- roc(diabetesNumeric[[outcome_name]], prob)
plot(roc_obj, main = "ROC Curve (Logistic Regression)")
print(auc(roc_obj))
best_coords <- coords(
  roc_obj,
  x = "best",
  best.method = "youden",
  ret = c("threshold", "sensitivity", "specificity")
)

print(best_coords)

best_threshold <- as.numeric(best_coords["threshold"])
best_threshold
# ==========================
# 10) Evaluation function
# ==========================
evaluate_threshold <- function(prob, actual, threshold = 0.5) {
  
  pred_class <- ifelse(prob >= threshold, 1, 0)
  conf_mat <- table(Predicted = pred_class, Actual = actual)
  
  tp <- ifelse("1" %in% rownames(conf_mat) && "1" %in% colnames(conf_mat), conf_mat["1","1"], 0)
  fp <- ifelse("1" %in% rownames(conf_mat) && "0" %in% colnames(conf_mat), conf_mat["1","0"], 0)
  fn <- ifelse("0" %in% rownames(conf_mat) && "1" %in% colnames(conf_mat), conf_mat["0","1"], 0)
  tn <- ifelse("0" %in% rownames(conf_mat) && "0" %in% colnames(conf_mat), conf_mat["0","0"], 0)
  
  accuracy  <- (tp + tn) / (tp + tn + fp + fn)
  precision <- ifelse((tp + fp) == 0, NA, tp / (tp + fp))
  recall    <- ifelse((tp + fn) == 0, NA, tp / (tp + fn))
  f1        <- ifelse(is.na(precision) || is.na(recall) || (precision + recall) == 0,
                      NA,
                      2 * precision * recall / (precision + recall))
  
  list(
    threshold = threshold,
    conf_mat = conf_mat,
    accuracy = accuracy,
    precision = precision,
    recall = recall,
    f1 = f1
  )
}

# Evaluate at default threshold 0.5
results_05 <- evaluate_threshold(prob, diabetesNumeric[[outcome_name]], threshold = 0.5)

cat("=== Threshold = 0.5 ===\n")
print(results_05$conf_mat)
cat("Accuracy :", results_05$accuracy, "\n")
cat("Precision:", results_05$precision, "\n")
cat("Recall   :", results_05$recall, "\n")
cat("F1-score :", results_05$f1, "\n\n")

# Evaluate at best ROC threshold
results_best <- evaluate_threshold(prob, diabetesNumeric[[outcome_name]], threshold = best_threshold)

cat("=== Best Threshold from ROC ===\n")
cat("Threshold:", best_threshold, "\n")
print(results_best$conf_mat)
cat("Accuracy :", results_best$accuracy, "\n")
cat("Precision:", results_best$precision, "\n")
cat("Recall   :", results_best$recall, "\n")
cat("F1-score :", results_best$f1, "\n")



comparison <- data.frame(
  Threshold = c(0.5, best_threshold),
  Accuracy = c(results_05$accuracy, results_best$accuracy),
  Precision = c(results_05$precision, results_best$precision),
  Recall = c(results_05$recall, results_best$recall),
  F1_Score = c(results_05$f1, results_best$f1)
)

print(comparison)



