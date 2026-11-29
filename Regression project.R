
# STEP 1: Install required packages

# Select CRAN mirror
options(repos = c(CRAN = "https://cloud.r-project.org"))

# Required packages
packages <- c(
  "dplyr",
  "ggplot2",
  "readr",
  "tidyr"
)

# Check which packages are missing
missing_packages <- packages[
  !vapply(packages, requireNamespace,
          logical(1), quietly = TRUE)
]

# Install missing packages
if (length(missing_packages) > 0) {
  install.packages(
    missing_packages,
    dependencies = c("Depends", "Imports", "LinkingTo")
  )
}

# Load packages
for (pkg in packages) {
  library(pkg, character.only = TRUE)
}

# Check installation
sapply(packages, requireNamespace, quietly = TRUE)

library(readr)

hmda_raw <- read_csv(file.choose())

dim(hmda_raw)
head(hmda_raw)

# Display all column names
names(hmda_raw)

# Check the structure and variable types
str(hmda_raw)

# View summary statistics
summary(hmda_raw)

# Check mortgage application outcomes
table(hmda_raw$action_taken, useNA = "ifany")

# Check loan purpose
table(hmda_raw$loan_purpose, useNA = "ifany")

# Check loan amounts
summary(hmda_raw$loan_amount, na.rm = TRUE)

# Check applicant income
summary(hmda_raw$income, na.rm = TRUE)

c("action_taken", "loan_amount", "income",
  "debt_to_income_ratio", "loan_to_value_ratio",
  "loan_purpose", "loan_type", "occupancy_type",
  "property_value") %in% names(hmda_raw)
library(dplyr)

# Inspect the variables for our project
hmda_raw %>%
  select(
    action_taken,
    loan_amount,
    income,
    debt_to_income_ratio,
    loan_to_value_ratio,
    loan_purpose,
    loan_type,
    occupancy_type,
    property_value
  ) %>%
  glimpse()

# Count missing values in the selected variables
hmda_raw %>%
  summarise(
    across(
      c(loan_amount, income, debt_to_income_ratio,
        loan_to_value_ratio, property_value),
      ~ sum(is.na(.x))
    )
  )

# Inspect the distribution of income
quantile(
  hmda_raw$income,
  probs = c(0, 0.01, 0.25, 0.50, 0.75, 0.99, 1),
  na.rm = TRUE
)

# Check the categorical variables
table(hmda_raw$loan_type, useNA = "ifany")
table(hmda_raw$occupancy_type, useNA = "ifany")
table(hmda_raw$lien_status, useNA = "ifany")

library(dplyr)

hmda_project <- hmda_raw %>%
  filter(
    loan_type == 1,
    loan_purpose == 1,
    occupancy_type == 1,
    lien_status == 1
  ) %>%
  mutate(
    originated = if_else(action_taken == 1, 1L, 0L)
  )

# Number of observations remaining
dim(hmda_project)

# Check the response distribution
table(hmda_project$originated)

# Percentage originated versus denied
prop.table(table(hmda_project$originated)) * 100

# Examine variable types
sapply(
  hmda_project[, c(
    "loan_amount",
    "income",
    "debt_to_income_ratio",
    "loan_to_value_ratio",
    "property_value"
  )],
  class
)

# Examine debt-to-income ratio categories
table(
  hmda_project$debt_to_income_ratio,
  useNA = "ifany"
)

# Check missing values after filtering
hmda_project %>%
  summarise(
    across(
      c(
        loan_amount,
        income,
        debt_to_income_ratio,
        loan_to_value_ratio,
        property_value
      ),
      ~ sum(is.na(.x))
    )
  )

# STEP 6: Inspect important variables

# Check variable types
sapply(
  hmda_project[, c(
    "loan_amount",
    "income",
    "debt_to_income_ratio",
    "loan_to_value_ratio",
    "property_value"
  )],
  class
)

# Check debt-to-income ratio categories
table(
  hmda_project$debt_to_income_ratio,
  useNA = "ifany"
)

# Count missing values
hmda_project %>%
  summarise(
    across(
      c(
        loan_amount,
        income,
        debt_to_income_ratio,
        loan_to_value_ratio,
        property_value
      ),
      ~ sum(is.na(.x))
    )
  )

# Display missing values vertically
missing_count <- sapply(
  hmda_project[, c(
    "loan_amount",
    "income",
    "debt_to_income_ratio",
    "loan_to_value_ratio",
    "property_value"
  )],
  function(x) sum(is.na(x))
)

print(missing_count)

# Check the data types
sapply(
  hmda_project[, c(
    "loan_amount",
    "income",
    "debt_to_income_ratio",
    "loan_to_value_ratio",
    "property_value"
  )],
  class
)

# Examine debt-to-income ratio categories
table(hmda_project$debt_to_income_ratio, useNA = "ifany")

# Check LTV values
head(
  sort(unique(hmda_project$loan_to_value_ratio)),
  30
)

# Check property value entries
head(
  sort(unique(hmda_project$property_value)),
  30
)

# Check non-numeric entries in LTV
unique(
  hmda_project$loan_to_value_ratio[
    !is.na(hmda_project$loan_to_value_ratio) &
      is.na(suppressWarnings(
        as.numeric(hmda_project$loan_to_value_ratio)
      ))
  ]
)

# Check non-numeric entries in property value
unique(
  hmda_project$property_value[
    !is.na(hmda_project$property_value) &
      is.na(suppressWarnings(
        as.numeric(hmda_project$property_value)
      ))
  ]
)

hmda_project %>%
  group_by(originated) %>%
  summarise(
    n = n(),
    missing_income = sum(is.na(income)),
    missing_dti = sum(is.na(debt_to_income_ratio)),
    missing_ltv = sum(is.na(loan_to_value_ratio)),
    missing_property = sum(is.na(property_value)),
    .groups = "drop"
  ) %>%
  print(width = Inf)

library(dplyr)

hmda_project <- hmda_project %>%
  mutate(
    ltv_numeric = suppressWarnings(
      as.numeric(loan_to_value_ratio)
    ),
    
    property_value_numeric = suppressWarnings(
      as.numeric(property_value)
    )
  )

hmda_project %>%
  summarise(
    original_ltv_missing = sum(is.na(loan_to_value_ratio)),
    numeric_ltv_missing = sum(is.na(ltv_numeric)),
    
    original_property_missing = sum(is.na(property_value)),
    numeric_property_missing = sum(is.na(property_value_numeric))
  ) %>%
  print(width = Inf)

summary(
  hmda_project[, c(
    "loan_amount",
    "income",
    "ltv_numeric",
    "property_value_numeric"
  )]
)
library(dplyr)

# Dataset 1: Multiple Linear Regression
hmda_mlr <- hmda_project %>%
  filter(originated == 1)

# Dataset 2: Logistic Regression
hmda_logit <- hmda_project

# Check dimensions
dim(hmda_mlr)
dim(hmda_logit)

library(ggplot2)

# Histogram of loan amount
ggplot(hmda_mlr, aes(x = loan_amount)) +
  geom_histogram(
    bins = 50,
    fill = "steelblue",
    color = "white"
  ) +
  labs(
    title = "Distribution of Mortgage Loan Amount",
    x = "Loan Amount (USD)",
    y = "Frequency"
  ) +
  theme_minimal()

ggplot(hmda_mlr, aes(x = log(loan_amount))) +
  geom_histogram(
    bins = 50,
    fill = "darkgreen",
    color = "white"
  ) +
  labs(
    title = "Distribution of Log Mortgage Loan Amount",
    x = "Log(Loan Amount)",
    y = "Frequency"
  ) +
  theme_minimal()

library(dplyr)
library(ggplot2)

# Prepare data for exploratory analysis
hmda_eda <- hmda_mlr %>%
  filter(
    !is.na(income),
    income > 0,
    !is.na(property_value_numeric),
    property_value_numeric > 0,
    loan_amount > 0
  ) %>%
  mutate(
    log_loan = log(loan_amount),
    log_income = log(income),
    log_property = log(property_value_numeric)
  )

# Number of observations retained
nrow(hmda_eda)

ggplot(hmda_eda,
       aes(x = log_income, y = log_loan)) +
  geom_point(alpha = 0.08, size = 0.5) +
  geom_smooth(method = "lm", se = FALSE,
              color = "red") +
  labs(
    title = "Relationship Between Income and Loan Amount",
    x = "Log(Income)",
    y = "Log(Loan Amount)"
  ) +
  theme_minimal()

ggplot(hmda_eda,
       aes(x = log_property, y = log_loan)) +
  geom_point(alpha = 0.08, size = 0.5) +
  geom_smooth(method = "lm", se = FALSE,
              color = "red") +
  labs(
    title = "Relationship Between Property Value and Loan Amount",
    x = "Log(Property Value)",
    y = "Log(Loan Amount)"
  ) +
  theme_minimal()

cor(
  hmda_eda[, c(
    "log_loan",
    "log_income",
    "log_property"
  )],
  method = "pearson"
)

# Fit the multiple linear regression model

model1 <- lm(
  log_loan ~ log_income + log_property,
  data = hmda_eda
)

# Display regression results
summary(model1)

# Calculate VIF for the two predictors

r <- cor(
  hmda_eda$log_income,
  hmda_eda$log_property
)

VIF <- 1 / (1 - r^2)

VIF

# Display four standard regression diagnostic plots

par(mfrow = c(2, 2))

plot(model1)

# Restore normal plotting layout
par(mfrow = c(1, 1))

# Install only if necessary
if (!requireNamespace("lmtest", quietly = TRUE)) {
  install.packages("lmtest")
}

library(lmtest)

# Breusch-Pagan test
bptest(model1)

# Calculate Cook's distance
cook <- cooks.distance(model1)

# Number of observations
n <- nobs(model1)

# Common screening threshold
threshold <- 4 / n

# Count potentially influential observations
sum(cook > threshold, na.rm = TRUE)

# Five largest Cook's distances
head(sort(cook, decreasing = TRUE), 5)

# Plot Cook's distance
plot(
  cook,
  type = "h",
  main = "Cook's Distance",
  xlab = "Observation Index",
  ylab = "Cook's Distance"
)

abline(h = threshold, col = "red", lty = 2)

# Install required packages if necessary
packages <- c("sandwich", "lmtest")

for (pkg in packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg)
  }
}

library(sandwich)
library(lmtest)

# Conventional OLS coefficient table
summary(model1)$coefficients

# Heteroscedasticity-robust standard errors (HC3)
robust_results <- coeftest(
  model1,
  vcov. = vcovHC(model1, type = "HC3")
)

robust_results

# Identify the five most influential observations
top5 <- order(cook, decreasing = TRUE)[1:5]

# Inspect their values
hmda_eda[top5, c(
  "loan_amount",
  "income",
  "property_value_numeric",
  "ltv_numeric",
  "log_loan",
  "log_income",
  "log_property"
)]

# Influence diagnostics for the five observations
data.frame(
  observation = top5,
  cooks_distance = cook[top5],
  leverage = hatvalues(model1)[top5],
  studentized_residual = rstudent(model1)[top5]
)

# Identify five largest Cook's distances
top5 <- order(cooks.distance(model1), decreasing = TRUE)[1:5]

# Fit a sensitivity model excluding these observations
model1_sensitivity <- lm(
  log_loan ~ log_income + log_property,
  data = hmda_eda[-top5, ]
)

# Compare estimated coefficients
comparison <- data.frame(
  Predictor = names(coef(model1)),
  Original = coef(model1),
  Without_Top5 = coef(model1_sensitivity)
)

comparison$Percentage_Change <- 100 *
  (comparison$Without_Top5 - comparison$Original) /
  comparison$Original

print(comparison, row.names = FALSE)

library(lmtest)
library(sandwich)

coeftest(
  model1,
  vcov. = vcovHC(model1, type = "HC3")
)

# Check which additional predictors exist

candidate_variables <- c(
  "loan_term",
  "debt_to_income_ratio",
  "derived_dwelling_category",
  "construction_method",
  "total_units",
  "applicant_age",
  "county_code",
  "interest_rate"
)

candidate_variables %in% names(hmda_mlr)

# Display the available candidate variables

available <- candidate_variables[
  candidate_variables %in% names(hmda_mlr)
]

# Check their data types
sapply(hmda_mlr[available], class)

# Check missing values
sapply(
  hmda_mlr[available],
  function(x) sum(is.na(x))
)

table(hmda_mlr$derived_dwelling_category, useNA = "ifany")

table(hmda_mlr$applicant_age, useNA = "ifany")

table(hmda_mlr$total_units, useNA = "ifany")

library(dplyr)

hmda_model2_data <- hmda_eda %>%
  mutate(
    # Applicant age as a categorical variable
    age_group = factor(
      if_else(applicant_age == "8888",
              "Unknown", applicant_age)
    ),
    
    # Housing units: one versus multiple
    units_group = factor(
      if_else(total_units == "1",
              "Single Unit", "Multiple Units")
    ),
    
    # DTI as a categorical variable
    dti_group = factor(debt_to_income_ratio)
  ) %>%
  filter(
    !is.na(dti_group)
  )

# Check remaining observations
nrow(hmda_model2_data)

# Check categorical variables
table(hmda_model2_data$age_group)
table(hmda_model2_data$units_group)
table(hmda_model2_data$dti_group)

model2 <- lm(
  log_loan ~ log_income +
    log_property +
    age_group +
    dti_group +
    units_group,
  data = hmda_model2_data
)

summary(model2)

# Refit baseline model using identical observations
model1_common <- lm(
  log_loan ~ log_income + log_property,
  data = hmda_model2_data
)

# Compare model performance
data.frame(
  Model = c("Baseline", "Expanded"),
  R_squared = c(
    summary(model1_common)$r.squared,
    summary(model2)$r.squared
  ),
  Adjusted_R2 = c(
    summary(model1_common)$adj.r.squared,
    summary(model2)$adj.r.squared
  ),
  AIC = c(
    AIC(model1_common),
    AIC(model2)
  )
)

# Partial F-test
anova(model1_common, model2)

library(lmtest)
library(sandwich)

# Breusch-Pagan test for Model 2
bptest(model2)

# HC3 robust coefficient estimates
robust_model2 <- coeftest(
  model2,
  vcov. = vcovHC(model2, type = "HC3")
)

robust_model2

# Robust comparison of nested models
waldtest(
  model1_common,
  model2,
  vcov = function(x) vcovHC(x, type = "HC3"),
  test = "F"
)

par(mfrow = c(2, 2))

plot(model2)

par(mfrow = c(1, 1))

data.frame(
  Dataset = c(
    "Originated loans",
    "Baseline EDA sample",
    "Expanded model sample"
  ),
  
  Observations = c(
    nrow(hmda_mlr),
    nrow(hmda_eda),
    nrow(hmda_model2_data)
  )
)

# Display each diagnostic plot separately

par(mfrow = c(1, 1))

plot(model2, which = 1)
plot(model2, which = 2)
plot(model2, which = 3)
plot(model2, which = 5)

library(lmtest)

bptest(model2)

library(lmtest)
library(sandwich)

# Robust coefficient inference
coeftest(
  model2,
  vcov. = vcovHC(model2, type = "HC3")
)

library(dplyr)

hmda_model3_data <- hmda_model2_data %>%
  mutate(
    dti_broad = case_when(
      dti_group %in% c("<20%", "20%-<30%") ~ "Below 30%",
      dti_group %in% c("30%-<36%", "36", "37", "38", "39") ~ "30%-<40%",
      dti_group %in% c("40", "41", "42", "43", "44", "45",
                       "46", "47", "48", "49") ~ "40%-<50%",
      dti_group %in% c("50%-60%", ">60%") ~ "50% or higher",
      dti_group == "Exempt" ~ "Exempt",
      TRUE ~ NA_character_
    ),
    dti_broad = factor(
      dti_broad,
      levels = c(
        "Below 30%",
        "30%-<40%",
        "40%-<50%",
        "50% or higher",
        "Exempt"
      )
    )
  )

table(hmda_model3_data$dti_broad, useNA = "ifany")

model3 <- lm(
  log_loan ~ log_income +
    log_property +
    age_group +
    dti_broad +
    units_group,
  data = hmda_model3_data
)

summary(model3)

# Ensure the models use identical observations
model2_common <- lm(
  log_loan ~ log_income + log_property +
    age_group + dti_group + units_group,
  data = hmda_model3_data
)

# Compare model fit
data.frame(
  Model = c("Model 2", "Model 3"),
  Adjusted_R2 = c(
    summary(model2_common)$adj.r.squared,
    summary(model3)$adj.r.squared
  ),
  AIC = c(AIC(model2_common), AIC(model3))
)

# Nested-model comparison
anova(model3, model2_common)

library(sandwich)
library(car)

# HC3 robust covariance matrix for the detailed model
V2 <- vcovHC(model2_common, type = "HC3")

# Test whether all detailed DTI coefficients are zero
dti_test <- linearHypothesis(
  model2_common,
  c(
    "dti_group>60% = 0",
    "dti_group20%-<30% = 0",
    "dti_group30%-<36% = 0",
    "dti_group36 = 0",
    "dti_group37 = 0",
    "dti_group38 = 0",
    "dti_group39 = 0",
    "dti_group40 = 0",
    "dti_group41 = 0",
    "dti_group42 = 0",
    "dti_group43 = 0",
    "dti_group44 = 0",
    "dti_group45 = 0",
    "dti_group46 = 0",
    "dti_group47 = 0",
    "dti_group48 = 0",
    "dti_group49 = 0",
    "dti_group50%-60% = 0"
  ),
  vcov. = V2,
  test = "F"
)

dti_test
names(coef(model2_common))

# Install sandwich if necessary
if (!requireNamespace("sandwich", quietly = TRUE)) {
  install.packages("sandwich")
}

library(sandwich)


# Residuals and fitted values from Model 2
res2 <- residuals(model2)
fit2 <- fitted(model2)

# Four standard diagnostic plots
par(mfrow = c(2, 2))

plot(model2, which = 1)  # Residuals vs Fitted
plot(model2, which = 2)  # Normal Q-Q
plot(model2, which = 3)  # Scale-Location
plot(model2, which = 5)  # Residuals vs Leverage

par(mfrow = c(1, 1))

# Numerical summary of residuals
summary(res2)

# Number of large studentized residuals
stud_res2 <- rstudent(model2)

sum(abs(stud_res2) > 3)
# HC3 robust covariance matrix
V2 <- vcovHC(model2_common, type = "HC3")

# Identify all DTI coefficients, excluding the reference category
coef_names <- names(coef(model2_common))
dti_names <- grep("^dti_group", coef_names, value = TRUE)

# Construct the restriction matrix: all DTI coefficients equal zero
R <- matrix(
  0,
  nrow = length(dti_names),
  ncol = length(coef_names),
  dimnames = list(NULL, coef_names)
)

for (i in seq_along(dti_names)) {
  R[i, dti_names[i]] <- 1
}

# HC3 robust Wald statistic
b <- coef(model2_common)
Rb <- R %*% b
RVRT <- R %*% V2 %*% t(R)

W <- as.numeric(t(Rb) %*% solve(RVRT, Rb))
q <- nrow(R)
F_stat <- W / q
p_value <- pf(
  F_stat,
  df1 = q,
  df2 = df.residual(model2_common),
  lower.tail = FALSE
)

# Print results
cat("Number of DTI coefficients tested:", q, "\n")
cat("Robust Wald F-statistic:", F_stat, "\n")
cat("Denominator degrees of freedom:", df.residual(model2_common), "\n")
cat("p-value:", format.pval(p_value), "\n")

# Cook's distance
cook2 <- cooks.distance(model2)

# Sample size
n2 <- nobs(model2)

# Common screening threshold
threshold2 <- 4 / n2

# Number of observations exceeding the threshold
sum(cook2 > threshold2)

# Five largest Cook's distances
head(sort(cook2, decreasing = TRUE), 5)

# Identify the corresponding observation positions
top5 <- order(cook2, decreasing = TRUE)[1:5]

# Examine their studentized residuals and leverage
data.frame(
  Observation = names(cook2)[top5],
  Cooks_Distance = cook2[top5],
  Studentized_Residual = stud_res2[top5],
  Leverage = hatvalues(model2)[top5]
)

# Refit Model 2 excluding its five most influential observations
model2_sensitivity <- lm(
  formula(model2),
  data = model.frame(model2)[-top5, ]
)

# Compare the two main coefficients
original <- coef(model2)[c("log_income", "log_property")]

without_top5 <- coef(model2_sensitivity)[
  c("log_income", "log_property")
]

comparison <- data.frame(
  Original = original,
  Without_Top5 = without_top5,
  Percentage_Change = 100 * (without_top5 - original) / original
)

round(comparison, 4)

png("model2_diagnostics.png",
    width = 1400,
    height = 1100,
    res = 150)

par(mfrow = c(2, 2),
    mar = c(4, 4, 3, 2))

plot(model2, which = c(1, 2, 3, 5))

dev.off()

# Identify the age groups of the five influential observations
model.frame(model2)[top5,
                    c("age_group", "dti_group", "units_group")
]


library(dplyr)

# Create the initial logistic regression dataset
hmda_logit <- hmda_project %>%
  mutate(
    originated = if_else(action_taken == 1, 1L, 0L),
    
    age_group = factor(
      if_else(applicant_age == "8888",
              "Unknown", applicant_age)
    ),
    
    units_group = factor(
      if_else(total_units == "1",
              "Single Unit", "Multiple Units")
    ),
    
    dti_group = factor(debt_to_income_ratio)
  )

# Check sample size
dim(hmda_logit)

# Check outcome distribution
table(hmda_logit$originated)

# Outcome percentages
round(prop.table(table(hmda_logit$originated)) * 100, 2)

# Missing values in candidate predictors
sapply(
  hmda_logit[, c(
    "income",
    "debt_to_income_ratio",
    "applicant_age",
    "total_units",
    "property_value",
    "loan_to_value_ratio",
    "loan_term"
  )],
  function(x) sum(is.na(x))
)

# Missing income by outcome
table(
  hmda_logit$originated,
  is.na(hmda_logit$income)
)

# Missing DTI by outcome
table(
  hmda_logit$originated,
  is.na(hmda_logit$debt_to_income_ratio)
)

# Distribution of DTI categories
table(
  hmda_logit$debt_to_income_ratio,
  useNA = "ifany"
)

library(dplyr)

# Overall missing values
sapply(
  hmda_logit[, c(
    "income",
    "debt_to_income_ratio",
    "applicant_age",
    "total_units",
    "property_value",
    "loan_to_value_ratio",
    "loan_term"
  )],
  function(x) sum(is.na(x))
)

# Missing income by loan outcome
table(
  Outcome = hmda_logit$originated,
  Missing_Income = is.na(hmda_logit$income)
)

summary(hmda_logit$income)

# Income distribution separately for denied and originated loans
hmda_logit %>%
  group_by(originated) %>%
  summarise(
    n = n(),
    missing_income = sum(is.na(income)),
    median_income = median(income, na.rm = TRUE),
    mean_income = mean(income, na.rm = TRUE),
    min_income = min(income, na.rm = TRUE),
    max_income = max(income, na.rm = TRUE)
  )

# DTI categories versus loan outcome
table(
  DTI = hmda_logit$debt_to_income_ratio,
  Outcome = hmda_logit$originated,
  useNA = "ifany"
)

summary(hmda_logit$income)

sum(hmda_logit$income < 0, na.rm = TRUE)

sum(hmda_logit$income == 0, na.rm = TRUE)

table(
  DTI = hmda_logit$debt_to_income_ratio,
  Outcome = hmda_logit$originated,
  useNA = "ifany"
)

library(dplyr)

hmda_logit1 <- hmda_logit %>%
  filter(
    !is.na(income),
    income > 0,
    !is.na(debt_to_income_ratio),
    !is.na(age_group),
    !is.na(units_group)
  ) %>%
  mutate(
    dti_group = factor(debt_to_income_ratio),
    age_group = droplevels(age_group),
    units_group = droplevels(units_group)
  )

# Check the resulting sample
dim(hmda_logit1)

# Check outcome counts and percentages
table(hmda_logit1$originated)
round(prop.table(table(hmda_logit1$originated)) * 100, 2)

logit1 <- glm(
  originated ~ income + age_group + dti_group + units_group,
  data = hmda_logit1,
  family = binomial(link = "logit")
)

summary(logit1)

# Odds ratios and 95% confidence intervals
or_table <- data.frame(
  Term = names(coef(logit1)),
  Odds_Ratio = exp(coef(logit1)),
  Lower_95 = exp(confint.default(logit1)[, 1]),
  Upper_95 = exp(confint.default(logit1)[, 2]),
  p_value = summary(logit1)$coefficients[, 4]
)

or_table <- or_table[or_table$Term != "(Intercept)", ]

or_table[, -1] <- round(or_table[, -1], 4)

or_table

# Likelihood-ratio test against an intercept-only model
logit_null <- glm(
  originated ~ 1,
  data = hmda_logit1,
  family = binomial(link = "logit")
)

anova(logit_null, logit1, test = "Chisq")

set.seed(123)

# Randomly split the data
n <- nrow(hmda_logit1)
train_id <- sample(seq_len(n), size = floor(0.8 * n))

train_data <- hmda_logit1[train_id, ]
test_data  <- hmda_logit1[-train_id, ]

# Fit the model on training data only
logit_train <- glm(
  originated ~ income + age_group + dti_group + units_group,
  data = train_data,
  family = binomial(link = "logit")
)

# Predict probabilities on the held-out test data
pred_prob <- predict(
  logit_train,
  newdata = test_data,
  type = "response"
)

# Classify using a 0.5 threshold
pred_class <- ifelse(pred_prob >= 0.5, 1, 0)

# Confusion matrix
table(
  Actual = test_data$originated,
  Predicted = pred_class
)

# Test-set accuracy
mean(pred_class == test_data$originated)

# Test-set sensitivity and specificity
cm <- table(
  Actual = factor(test_data$originated, levels = c(0, 1)),
  Predicted = factor(pred_class, levels = c(0, 1))
)

sensitivity <- cm["1", "1"] / sum(cm["1", ])
specificity <- cm["0", "0"] / sum(cm["0", ])

c(
  Accuracy = mean(pred_class == test_data$originated),
  Sensitivity = sensitivity,
  Specificity = specificity
)

# Install pROC only if it is not already installed
if (!requireNamespace("pROC", quietly = TRUE)) {
  install.packages("pROC")
}

library(pROC)

# ROC curve using held-out test data
roc_obj <- roc(
  response = test_data$originated,
  predictor = pred_prob,
  levels = c(0, 1),
  direction = "<"
)

# Calculate AUC
auc_value <- auc(roc_obj)
print(auc_value)

# Plot ROC curve
plot(
  roc_obj,
  main = "ROC Curve: Logistic Regression Model 1",
  col = "blue",
  lwd = 2
)

# Add the no-discrimination reference line
abline(a = 0, b = 1, lty = 2, col = "gray")

plot(
  roc_obj,
  legacy.axes = TRUE,
  xlim = c(0, 1),
  ylim = c(0, 1),
  asp = 1,
  main = "ROC Curve: Logistic Regression Model 1",
  xlab = "1 - Specificity (False Positive Rate)",
  ylab = "Sensitivity",
  col = "blue",
  lwd = 2
)

abline(a = 0, b = 1, lty = 2, col = "gray")

# Sensitivity and specificity at several thresholds
thresholds <- c(0.10, 0.20, 0.30, 0.40, 0.50)

threshold_results <- do.call(
  rbind,
  lapply(thresholds, function(th) {
    predicted <- ifelse(pred_prob >= th, 1, 0)
    
    cm <- table(
      Actual = factor(test_data$originated, levels = c(0, 1)),
      Predicted = factor(predicted, levels = c(0, 1))
    )
    
    data.frame(
      Threshold = th,
      Accuracy = sum(diag(cm)) / sum(cm),
      Sensitivity = cm["1", "1"] / sum(cm["1", ]),
      Specificity = cm["0", "0"] / sum(cm["0", ])
    )
  })
)

round(threshold_results, 3)

logit2 <- glm(
  originated ~ log(income) + age_group + dti_group + units_group,
  data = train_data,
  family = binomial(link = "logit")
)

summary(logit2)

# Predict on the same held-out test set
pred_prob2 <- predict(
  logit2,
  newdata = test_data,
  type = "response"
)

# AUC comparison
roc2 <- roc(
  response = test_data$originated,
  predictor = pred_prob2,
  levels = c(0, 1),
  direction = "<"
)

auc(roc_obj)
auc(roc2)

# Classify test observations using threshold 0.5
pred_class2 <- ifelse(pred_prob2 >= 0.5, 1, 0)

# Confusion matrix
cm2 <- table(
  Actual = factor(test_data$originated, levels = c(0, 1)),
  Predicted = factor(pred_class2, levels = c(0, 1))
)

cm2

# Performance metrics
c(
  Accuracy = sum(diag(cm2)) / sum(cm2),
  Sensitivity = cm2["1", "1"] / sum(cm2["1", ]),
  Specificity = cm2["0", "0"] / sum(cm2["0", ])
)

roc.test(roc_obj, roc2, paired = TRUE, method = "delong")

# Examine thresholds that balance sensitivity and specificity
best_threshold <- coords(
  roc2,
  x = "best",
  best.method = "youden",
  ret = c("threshold", "sensitivity", "specificity"),
  transpose = FALSE
)

best_threshold

# Extract the selected threshold
threshold2 <- as.numeric(best_threshold["threshold"])

# Classify test-set observations
pred_class_best <- ifelse(pred_prob2 >= threshold2, 1, 0)

# Confusion matrix
cm_best <- table(
  Actual = factor(test_data$originated, levels = c(0, 1)),
  Predicted = factor(pred_class_best, levels = c(0, 1))
)

cm_best

# Performance metrics
c(
  Accuracy = sum(diag(cm_best)) / sum(cm_best),
  Sensitivity = cm_best["1", "1"] / sum(cm_best["1", ]),
  Specificity = cm_best["0", "0"] / sum(cm_best["0", ])
)

# Brier score for Logistic Model 2
brier2 <- mean(
  (pred_prob2 - test_data$originated)^2
)

brier2

# Compare with a constant-probability baseline
baseline_prob <- mean(train_data$originated)

brier_baseline <- mean(
  (baseline_prob - test_data$originated)^2
)

brier_baseline

library(dplyr)
library(ggplot2)

calibration_data <- data.frame(
  actual = test_data$originated,
  predicted = pred_prob2
) %>%
  mutate(group = ntile(predicted, 10)) %>%
  group_by(group) %>%
  summarise(
    mean_predicted = mean(predicted),
    observed_rate = mean(actual),
    n = n(),
    .groups = "drop"
  )

calibration_data

ggplot(
  calibration_data,
  aes(x = mean_predicted, y = observed_rate)
) +
  geom_point(size = 3, color = "blue") +
  geom_line(color = "blue") +
  geom_abline(
    intercept = 0,
    slope = 1,
    linetype = "dashed",
    color = "red"
  ) +
  coord_equal(xlim = c(0, 1), ylim = c(0, 1)) +
  labs(
    title = "Calibration Plot: Logistic Model 2",
    x = "Mean Predicted Probability",
    y = "Observed Origination Rate"
  ) +
  theme_minimal()