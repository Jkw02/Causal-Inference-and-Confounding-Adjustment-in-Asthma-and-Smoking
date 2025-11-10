
# Load packages
library(tidyverse)
library(haven)
library(broom)

# Set working directory
setwd(" ")

# Load dataset
asthma <- read_dta("Asthma.dta")

# Crude logistic regression model
model1.glm <- glm(asthma ~ smoke, 
                  family = binomial(link = 'logit'),
                  data = asthma)
model1.glm

# Adjusted logistic regression model
model2.glm <- glm(asthma ~ smoke + as.factor(parental_smoke) + male +
                    as.factor(num_attacks) + lung + bronchitis + as.factor(ses),
                  family = binomial(link = 'logit'),
                  data = asthma)
model2.glm

# Odds ratios and confidence intervals
tidy(model2.glm, exponentiate = TRUE, conf.int = TRUE)
tidy(model1.glm, exponentiate = TRUE, conf.int = TRUE)

# Model excluding parental smoking
model3.glm <- glm(asthma ~ smoke + male + as.factor(ses) +
                    as.factor(num_attacks) + bronchitis + lung,
                  family = binomial(link = 'logit'),
                  data = asthma)
tidy(model3.glm, exponentiate = TRUE, conf.int = TRUE)

# Model excluding socio-economic status
model4.glm <- glm(asthma ~ smoke + as.factor(parental_smoke) + male +
                    as.factor(num_attacks) + lung + bronchitis,
                  family = binomial(link = 'logit'),
                  data = asthma)
tidy(model4.glm, exponentiate = TRUE, conf.int = TRUE)
