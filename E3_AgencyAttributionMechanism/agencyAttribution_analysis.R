
## ================================================================================================================
##                                 Harvard Business School, Ethical Intelligence Lab
## ================================================================================================================
##                                DATA ANALYSIS | AV LABEL STUDY | AGENCY ATTRIBUTION MECHANISM              
## ================================================================================================================

## clear workspace
rm(list = ls()) 

# options(download.file.method="libcurl")

## install packages
if (!require(pacman)) {install.packages("pacman")}
pacman::p_load('tidyverse',       # most stuff
               'ggsignif',
               'grid', # plotting significance bars
               'lme4',            # functions for fitting linear regression models
               'ggforce',         # make ggplot even fancier
               'ggpubr',          # arrange plots in a grid, if needed
               'ltm',             # Cronbach Alpha
               'assertthat',      # allows me to check whether a variable is a string, with is.string
               'emmeans',         # contrast analysis for regression models
               'stats',           # use function to adjust for multiple comparisons
               'filesstrings',    # create and move files
               'simr',            # power analysis for mixed models
               'compute.es',      # effect size package
               'effsize',         # another effect size package
               'pwr',             # package for power calculation
               'nlme',            # get p values for mixed effect model
               'DescTools',        # get Cramer's V
               'rstatix',
               'effects',
               "Hmisc", 
               "sjstats"
)


## ================================================================================================================
##                                Exclusions               
## ================================================================================================================

# Read full dataset
setwd(dirname(rstudioapi::getActiveDocumentContext()$path))
df <- read_csv("data.csv")
# Remove first two rows that were headers
df <- df[-c(1,2),]

# Numericize and only include those who finished
df |>
  mutate_if(all.is.numeric, as.numeric) |>
  filter( Finished == 1) -> df

# ATTENTION CHECKS
n_initial <- nrow(df)
df |>
  filter(att_1 == 2, att_2 == 2) -> df

## Number of participants
n_recruited <- nrow(df); n_recruited

# COMPREHENSION CHECKS
df |>
  filter(comp_1 == 2 & comp_2 == 4 ) |>
  filter(`comp_3...33` == 3 | `comp_3...28` == 3) -> df

## Final Sample
n_final <- nrow(df); n_final

## Nummber excluded
n_recruited - n_final

## ================================================================================================================
##                                Preprocessing               
## ================================================================================================================

auto <- df[,c("auto_verb", "auto_explanation", "auto_magnitude_5", "perceived_automation", "age", "gender")]
co <- df[, c("co_verb", "co_explanation", "co_magnitude_5", "capability_copilot", "age", "gender")]

auto$condition <- "auto"
co$condition <- "co"

column_names <- c("verb", "explanation", "magnitude", "capability", "age", "gender", "condition")
colnames(auto) <- column_names
colnames(co) <- column_names

df <- rbind(auto, co)

df |>
  drop_na() -> d

rm(auto,co)

## ================================================================================================================
##                                Participants Characteristics               
## ================================================================================================================

mean(as.numeric(d$age), na.rm=T) # filtering the ones who put year
prop_male <- prop.table(table(d$gender))[[1]]; prop_male
table(d$license)[1]/sum(table(d$license))

## ================================================================================================================
##                                Analysis               
## ================================================================================================================

## Capability
t.test(d[d$condition == "auto", ]$capability, d[d$condition == "co", ]$capability)

sd(d[d$condition == "auto", ]$capability)
sd(d[d$condition == "co", ]$capability)

cohen.d(d[d$condition == "auto", ]$capability, d[d$condition == "co", ]$capability)

## Choice of verbs
d$cause <- ifelse(d$verb == 1, 1, 0)
d$help <- ifelse(d$verb == 2, 1, 0)
d$prevent <- ifelse(d$verb == 3, 1, 0)

## Cause
prop.table(table(d$cause, d$condition), margin = 2)    # within-condition proportions (64.2% vs. 6.9%)
chisq.test(table(d$cause, d$condition))                 # preregistered test: chi2(1) = 88.09

## Help
prop.table(table(d$help, d$condition), margin = 2)     # within-condition proportions (33.3% vs. 91.5%)
chisq.test(table(d$help, d$condition))                  # preregistered test: chi2(1) = 88.82

## Prevent
prop.table(table(d$prevent, d$condition), margin = 2)  # within-condition proportions (0.8% vs. 0.8%)
chisq.test(table(d$prevent, d$condition))               # preregistered test: chi2(1) = 0.00

## Causal Magnitude
t.test(d[d$condition == "auto",]$magnitude, d[d$condition == "co",]$magnitude)

sd(d[d$condition == "auto", ]$magnitude)
sd(d[d$condition == "co", ]$magnitude)

cohen.d(d[d$condition == "auto", ]$magnitude, d[d$condition == "co", ]$magnitude)

## correlation
cor(d$capability, d$magnitude)

## ================================================================================================================
##                    Exploratory (not preregistered): Agency Beyond Perceived Capability
## ================================================================================================================
## Does the label effect on causal magnitude remain when controlling for perceived automation level?
d$label <- ifelse(d$condition == "auto", 1, 0) # Autopilot = 1, Copilot = 0

## Unadjusted label effect (29.33 points)
mean(d[d$label == 1, ]$magnitude) - mean(d[d$label == 0, ]$magnitude)

## Adjusted label effect (b = 17.52, SE = 2.13, 95% CI [13.32, 21.72]; about 60% of the unadjusted effect)
adj_mod <- lm(magnitude ~ label + capability, data = d)
summary(adj_mod)
confint(adj_mod)

## Moderation by perceived automation level (mean-centered; interaction b = -0.54, p = .747)
d$capability_c <- d$capability - mean(d$capability)
summary(lm(magnitude ~ label * capability_c, data = d))

## Choice of "cause", controlling for perceived automation level (logistic; b = 2.57, SE = 0.45)
summary(glm(cause ~ label + capability, data = d, family = "binomial"))

## Descriptive: mean causal magnitude by label at each perceived automation level
d |>
  group_by(capability, condition) |>
  summarise(mean_magnitude = mean(magnitude), n = n(), .groups = "drop")

## ================================================================================================================
##                                      End of Analysis
## ================================================================================================================
