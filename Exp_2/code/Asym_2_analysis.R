# PREAMBLE
# R options
Sys.setenv(LANG = "en") #--> english error messages
#options(scipen=999) #turn off scientific notation
options(width = 200) #wider console output

# # set local directory (if needed)
# setwd(dirname(rstudioapi::getActiveDocumentContext()$path))

requiredPackages <- c(
  #statistical modeling:
  "lme4", #HLM
  "lmerTest", #extends lme4 output by p-values (etc.)
  "truncnorm", #truncated normal
  "simr", #power simulation for HLM
  "bayestestR", #BFs for HLMs
  # basic R extensions:
  "psych",
  "effects",
  "emmeans",
  "osfr", #connection to project located on osf.io
  "tidyverse" #tidyverse
)
isPackageInstalled <- requiredPackages %in% rownames(installed.packages())
if(any(!isPackageInstalled)){install.packages(requiredPackages[!isPackageInstalled], dependencies=T)}
lapply(requiredPackages, library, character.only=T)
rm(requiredPackages, isPackageInstalled)



############
### DATA ###
############

# loading
df_wide_raw <- read.table('data/rdata_amc02_2026-11-30_17-13.csv', header = T, sep = "\t", dec = ".", quote = "\"")
N_raw <- nrow(df_wide_raw)

# anonymization etc.
df_wide_raw$SERIAL <- NULL #SoSci Survey identifier
df_wide_raw$REF <- NULL #SoSci Survey identifier
df_wide_raw$FO01_RV1 <- NULL #Prolific identifier
df_wide_raw$FO01_RV2 <- NULL #Prolific identifier
df_wide_raw$FO01_RV3 <- NULL #Prolific identifier

## logical format
df_wide_raw$DE02_01a <- ifelse(df_wide_raw$DE02_01a == FALSE, 1, 2) #prefer not to say
df_wide_raw <- df_wide_raw %>%
  mutate(across(where(is.logical), as.integer))

## remove incomplete study
df_wide_raw <- df_wide_raw %>% filter(FINISHED==1) 
(1 - nrow(df_wide_raw)/N_raw) * 100 #relative reduction in sample size
N_raw <- nrow(df_wide_raw)

## remove for technical reasons
#df_wide_raw <- df_wide_raw %>% filter(FO01sJS==1) #JS activated

## remove for no consent
df_wide_raw <- df_wide_raw %>% filter(FO03==2) #uninformed consent
df_wide_raw <- df_wide_raw %>% filter(FO05==2) #informed consent
(1 - nrow(df_wide_raw)/N_raw) * 100 #relative reduction in sample size
N_raw <- nrow(df_wide_raw)

# export
write.table(df_wide_raw, 'data/Asym_2_final_raw.csv', row.names = FALSE, sep = ";", dec = ".")

# loading anonymous data
df_wide <- read.table('data/Asym_2_final_raw.csv', header = T, sep = ";", dec = ".", quote = "\"")

# variables
## judgments
df_wide <- df_wide %>% 
  mutate_at(.vars=vars(starts_with('E1'), starts_with('E2')), ~ -(.x-2))

## conditions
df_wide <- df_wide %>%
  rename(condition_order = IV01_02)
#Note: Rest (i.e., separation) only possible for long data (see below)

## sample sizes
N <- nrow(df_wide)
M <- 10 #number of items

# preregistered filtering 
## complete study
df_wide <- df_wide %>% filter(FINISHED==1)
(1 - nrow(df_wide)/N) * 100 #relative reduction in sample size
N <- nrow(df_wide)

## failed to answer any of the dilemma judgment questions
df_wide <- df_wide %>% filter_at(vars(starts_with('E2')), all_vars(!is.na(.)))
(1 - nrow(df_wide)/N) * 100 #relative reduction in sample size
N <- nrow(df_wide)

## attention check failed
df_wide <- df_wide %>% filter(FO06==5)
(1 - nrow(df_wide)/N) * 100 #relative reduction in sample size
N <- nrow(df_wide)

# export
write.csv(df_wide, 'data/Asym_2_processed.csv', row.names = FALSE)

# variables II
## items
df_wide <- df_wide %>%
  rename(item_order = IV01_01)
  # separate(IV01_01, c(paste0('item_order',0,seq(1,9)),'item_order.10'), '_')

## judgments
df_wide <- df_wide %>% 
  rename_at(vars(starts_with("E1")), ~str_replace(., "E1", "initial_judgment.")) %>%
  rename_at(vars(starts_with("E2")), ~str_replace(., "E2", "final_judgment."))



#################
### WIDE>LONG ###
#################

df_long <- df_wide %>% 
  pivot_longer(c(starts_with('initial_judgment.')
                 , starts_with('final_judgment.')
                 #, starts_with('item_order.')
                 )
               , names_to = c(".value", "ITEM")
               , names_pattern = "(.+)\\.(.+)"
               ) %>%
  mutate_at(.vars=c('ITEM'
                    #,'item_order'
                    )
            , ~ as.numeric(.x)
            ) %>% 
  mutate(ITEM = ITEM - 1) %>% #SoSci: item numbering starts at 0 not 1
  mutate(item_order = strsplit(item_order, "_")
         , condition_order = strsplit(condition_order, "_")
         ) %>% 
  rowwise() %>% mutate(trial = which(ITEM == item_order) - 1
                       , condition = condition_order[trial+1] #TODO: check if this is correct (in SoSci code that produces condition_order)
                       ) %>% ungroup() %>% #starting counting at 0 --> more meaningful intercept for post-hoc analyses including trial number below
  #mutate(ITEM = factor(ITEM)) %>% #done below after consensus matching
  mutate(CASE = factor(CASE))

# judgments
df_long <- df_long %>% 
  #mutate_at(.vars=c('initial_judgment','final_judgment'), ~ -(.x-2)) %>% #already implemented above in df_wide
  mutate(initial_judgment_verb = factor(ifelse(initial_judgment==1, 'consequentialist', 'deontological'), levels=c('deontological','consequentialist'))
         , final_judgment_verb = factor(ifelse(final_judgment==1, 'consequentialist', 'deontological'), levels=c('deontological','consequentialist'))
         )

## contrasts
contrasts(df_long$initial_judgment_verb) <- contrasts(df_long$initial_judgment_verb)-.5

### Also define as individual factor (for BF testing below)
df_long <- df_long %>%
  mutate(initial_judgment_contrConsequentialist = case_when(
            initial_judgment_verb == "deontological" ~ -0.5
            , initial_judgment_verb == "consequentialist" ~  0.5
          ))

# conditions
df_long <- df_long %>% 
  mutate(condition = factor(condition, levels=c('control','deontological','consequentialist'))
         , condition_num = case_when(condition=='control' ~ -1
                                               , condition=='deontological' ~ 0
                                               , condition=='consequentialist' ~ 1
                                               )
         )
df_long %>% group_by(condition) %>% summarize(n()/10)

## contrasts
# contrasts(df_long$condition) <- contrasts(df_long$condition) - .5 #This was preregistered for Study 1, but the following coding (preregistered for Study 2) is more appropriate (for the Intercept constituting the grand mean)

### Hypothesis matrix transformation according to Schad et al. (2020)
number_of_levels = 3

#### "1. Write down the hypotheses"
#mu_control = mu_deon
#mu_control = mu_cons
#GM = (mu_control + mu_deon + mu_cons)/number_of_levels = 0

#### "2. Extract the weights and write them into what we will call a hypothesis matrix"
HypoMtrx <- rbind(
  GM = c(control = 1/number_of_levels, deontological = 1/number_of_levels, consequentialist = 1/number_of_levels)
  , condition_contrDeontological = c(control = -1, deontological = 1, consequentialist = 0)
  , condition_contrConsequentialist = c(control = -1, deontological = 0, consequentialist = 1)
)
HypoMtrx

#### "3. Apply the generalized matrix inverse to the hypothesis matrix to create the contrast matrix"
ginv2 <- function(x) {
  provideDimnames(MASS::ginv(x)
                  , base = dimnames(x)[2:1]
  )
}
ContrMtrx <- ginv2(HypoMtrx)
ContrCdng <- ContrMtrx[,2:number_of_levels]
ContrCdng

#### Apply appropriate contrast-coding to data
##### First, define as individual factors (for BF testing below)
df_long <- df_long %>%
  left_join(
    ContrCdng %>% 
      as.data.frame() %>% 
      rownames_to_column("condition") %>% 
      mutate(condition = factor(condition, levels=c('control','deontological','consequentialist')))
    , by = "condition"
  )

##### Then, add contrasts to single factor (better for quick exploratory modeling)
contrasts(df_long$condition) <- contrasts(df_long$condition) - 1/3

## advice/consensus
dilemmas <- read.table('experimenting/dilemmas.csv', header=T, sep=";", dec=".", quote="\"", fileEncoding='UTF-8-BOM')
df_long <- left_join(df_long, dilemmas %>% 
                       rename(ITEM = key
                              , consensus = majority_num
                              ) %>%
                       select(ITEM, consensus)
                     , by='ITEM'
                     ) %>% 
  mutate(consensus = ifelse(condition == 'control', NA, consensus)) #TODO/ALT: control coded as .5
  
# item factor
df_long <- df_long %>% mutate(ITEM = factor(ITEM))

# final data export
save(df_wide, df_long, file="data/final_data_amc02.RData")



####################
### DESCRIPTIVES ###
####################

# meta
## duration
hist(df_wide$TIME_SUM/60)

# demographic
## age
hist(df_wide$DE02_01)
mean(df_wide$DE02_01); sd(df_wide$DE02_01)
median(df_wide$DE02_01); IQR(df_wide$DE02_01)

## gender
table(df_wide$DE01)

# experimental
describe(df_long$initial_judgment)
describe(df_long$final_judgment)

df_long %>% 
  summarize('shift_rate'=sum(final_judgment != initial_judgment) / n()) #rel. share of judgment shifts

df_long %>%
  pivot_longer(cols = c(initial_judgment, final_judgment)
               , names_pattern = "(.*)_(.*)"
               , names_to = c("phase", ".value")
               ) %>%
  mutate(phase = factor(phase, levels = c("initial", "final"), labels = c("initial", "final"))) %>%
  mutate(condition = factor(condition, levels = c("deontological", "control", "consequentialist"), labels = c("deontological", "control", "consequentialist"))) %>%
  ggplot(aes(x = phase, y = judgment, fill = condition)) +
    stat_summary(fun.y = mean, geom = "bar", width = 0.5, position = position_dodge(.75)) +
    stat_summary(fun.data = mean_cl_normal, geom = "errorbar", width = 0.25, linewidth = .5, position = position_dodge(.75)) + 
    scale_fill_manual(values = c("deontological" = "blue", "control" = "darkgray", "consequentialist" = "red")) +
    coord_cartesian(ylim = c(0, 1), xlim = c(0.5, 2.5), expand = F) +
    labs(x = "Judgment phase", y = "Proportion of consequentialist judgments", fill = "Majority condition") +
    #facet_grid(~ phase, labeller = label_both) +
    theme_bw()
ggsave("output/Figure3.png", width = 16.5, height = 8, units = "cm", dpi = 1200)

## "An Asymmetric Moral Conformity Effect: Subjects Conform to Deontological But Not Consequentialist Majorities"?
df_long %>% 
  group_by(condition) %>% 
  summarize('shift_rate'=sum(final_judgment != initial_judgment) / n())

### type of judgment shift (if at all)
df_long <- df_long %>% mutate(type = case_when(final_judgment > initial_judgment ~ 'consequentialist_shift'
                                     , final_judgment < initial_judgment ~ 'deontological_shift'
                                     , (final_judgment == initial_judgment) & (initial_judgment == 1) ~ 'consequentialist_hold'
                                     , (final_judgment == initial_judgment) & (initial_judgment == 0) ~ 'deontological_hold'
                                     ))
df_long %>% 
  group_by(type) %>% 
  summarize(n() / nrow(df_long))

df_long <- df_long %>% mutate(type2 = case_when((final_judgment == initial_judgment) & (condition_num == initial_judgment) ~ 'hold_advised'
                                     , (final_judgment == initial_judgment) & (condition_num != initial_judgment) ~ 'hold_unadvised'
                                     , (final_judgment != initial_judgment) & (condition_num != initial_judgment) ~ 'shift_advised'
                                     , (final_judgment != initial_judgment) & (condition_num == initial_judgment) ~ 'shift_unadvised'
                                     ))
df_long %>% 
  group_by(type2) %>% 
  summarize(n() / nrow(df_long))



##############
### HLMing ###
##############

transFac <- (sqrt(3)/pi) #factor to transform LOR to Cohen's d

# influence of manipulation on IV?
## using separate factors (to enable individual BF testing)
gllmm_ph1 <- glmer(initial_judgment_verb ~ (1|CASE) + (1|ITEM) + condition_contrDeontological + condition_contrConsequentialist
                   , data = df_long
                   , family = binomial(link='logit')
                   , control = glmerControl(optimizer='bobyqa')
                   ) #reference category = JAS-control
summary(gllmm_ph1)
fixef(gllmm_ph1) * transFac #Cohen's d

### BF testing of null effects
gllmm_ph1_noDeontological <- update(
  gllmm_ph1,
  . ~ . - condition_contrDeontological
)
#summary(gllmm_ph1_noDeontological)
bf_models(gllmm_ph1_noDeontological, gllmm_ph1, denominator = 2)
#--> Strong evidence for a null effect of deontological majority

gllmm_ph1_noConsequentialist <- update(
  gllmm_ph1,
  . ~ . - condition_contrConsequentialist
)
#summary(gllmm_ph1_noConsequentialist)
bf_models(gllmm_ph1_noConsequentialist, gllmm_ph1, denominator = 2)
#--> Strong evidence for a null effect of consequentialist majority

# H1-E1
gllmm_H1E1 <- glmer(final_judgment ~ (1|CASE) + (1|ITEM) 
                    + initial_judgment_contrConsequentialist
                    + condition_contrDeontological
                    + condition_contrConsequentialist
                    + condition_contrDeontological_x_initial_judgment_contrConsequentialist
                    + condition_contrConsequentialist_x_initial_judgment_contrConsequentialist
                  , data = df_long %>% 
                    mutate(
                      condition_contrDeontological_x_initial_judgment_contrConsequentialist = condition_contrDeontological * initial_judgment_contrConsequentialist
                      , condition_contrConsequentialist_x_initial_judgment_contrConsequentialist = condition_contrConsequentialist * initial_judgment_contrConsequentialist
                    )
                  , family = binomial(link='logit')
                  , control = glmerControl(optimizer='bobyqa')
                  ) #reference category = original-control
summary(gllmm_H1E1)
fixef(gllmm_H1E1) * transFac #Cohen's d

## BF testing of null effects
gllmm_H1E1_noInitialJudgment <- update(
  gllmm_H1E1,
  . ~ . - initial_judgment_contrConsequentialist
)
#summary(gllmm_H1E1_noInitialJudgment)
bf_models(gllmm_H1E1_noInitialJudgment, gllmm_H1E1, denominator = 2)
#--> Decisive evidence against a null effect of initial judgment

gllmm_H1E1_noDeontological <- update(
  gllmm_H1E1,
  . ~ . - condition_contrDeontological
)
#summary(gllmm_H1E1_noDeontological)
bf_models(gllmm_H1E1_noDeontological, gllmm_H1E1, denominator = 2)
#--> Anectodal evidence for a null effect of deontological majority

gllmm_H1E1_noConsequentialist <- update(
  gllmm_H1E1,
  . ~ . - condition_contrConsequentialist
)
#summary(gllmm_H1E1_noConsequentialist)
bf_models(gllmm_H1E1_noConsequentialist, gllmm_H1E1, denominator = 2)
#--> Decisive evidence against a null effect of consequentialist majority

gllmm_H1E1_noDeontologicalxInitialJudgment <- update(
  gllmm_H1E1,
  . ~ . - condition_contrDeontological_x_initial_judgment_contrConsequentialist
)
#summary(gllmm_H1E1_noDeontologicalxInitialJudgment)
bf_models(gllmm_H1E1_noDeontologicalxInitialJudgment, gllmm_H1E1, denominator = 2)
#--> Strong evidence for a null effect of deontological majority x initial_judgment

gllmm_H1E1_noConsequentialistxInitialJudgment <- update(
  gllmm_H1E1,
  . ~ . - condition_contrConsequentialist_x_initial_judgment_contrConsequentialist
)
#summary(gllmm_H1E1_noConsequentialistxInitialJudgment)
bf_models(gllmm_H1E1_noConsequentialistxInitialJudgment, gllmm_H1E1, denominator = 2)
#--> Moderate evidence for a null effect of consequentialist majority x initial_judgment

## E2a
gllmm_E2a <- glmer(final_judgment ~ (1|CASE) + (1|ITEM) 
                    + initial_judgment
                    + condition_contrDeontological
                    + condition_contrConsequentialist
                    + condition_contrDeontological_x_initial_judgment
                    + condition_contrConsequentialist_x_initial_judgment
                  , data = df_long %>%
                    mutate(
                      initial_judgment = -(initial_judgment-1) #switch around reference level of initial judgment
                      , condition_contrDeontological_x_initial_judgment = condition_contrDeontological * initial_judgment
                      , condition_contrConsequentialist_x_initial_judgment = condition_contrConsequentialist * initial_judgment
                    )
                  , family = binomial(link='logit')
                  , control = glmerControl(optimizer='bobyqa')
                  ) #reference category = original-control
summary(gllmm_E2a)
fixef(gllmm_E2a) * transFac #Cohen's d

### BF testing of null effects
gllmm_E2a_noInitialJudgment <- update(
  gllmm_E2a,
  . ~ . - initial_judgment
)
#summary(gllmm_E2a_noInitialJudgment)
bf_models(gllmm_E2a_noInitialJudgment, gllmm_E2a, denominator = 2)
#--> Decisive evidence against a null effect of initial judgment

gllmm_E2a_noDeontological <- update(
  gllmm_E2a,
  . ~ . - condition_contrDeontological
)
#summary(gllmm_E2a_noDeontological)
bf_models(gllmm_E2a_noDeontological, gllmm_E2a, denominator = 2)
#--> Decisive evidence against a null effect of deontological majority

## E2b
gllmm_E2b <- glmer(final_judgment ~ (1|CASE) + (1|ITEM) 
                    + initial_judgment
                    + condition_contrDeontological
                    + condition_contrConsequentialist
                    + condition_contrDeontological_x_initial_judgment
                    + condition_contrConsequentialist_x_initial_judgment
                  , data = df_long %>%
                    mutate(
                      condition_contrDeontological_x_initial_judgment = condition_contrDeontological * initial_judgment
                      , condition_contrConsequentialist_x_initial_judgment = condition_contrConsequentialist * initial_judgment
                    )
                  , family = binomial(link='logit')
                  , control = glmerControl(optimizer='bobyqa')
                  ) #reference category = original-control
summary(gllmm_E2b)
fixef(gllmm_E2b) * transFac #Cohen's d

### BF testing of null effects
gllmm_E2b_noInitialJudgment <- update(
  gllmm_E2b,
  . ~ . - initial_judgment
)
#summary(gllmm_E2b_noInitialJudgment)
bf_models(gllmm_E2b_noInitialJudgment, gllmm_E2b, denominator = 2)
#--> Decisive evidence against a null effect of initial judgment

gllmm_E2b_noDeontological <- update(
  gllmm_E2b,
  . ~ . - condition_contrDeontological
)
#summary(gllmm_E2b_noDeontological)
bf_models(gllmm_E2b_noDeontological, gllmm_E2b, denominator = 2)
#--> Strong evidence for a null effect of deontological majority

gllmm_E2b_noConsequentialist <- update(
  gllmm_E2b,
  . ~ . - condition_contrConsequentialist
)
#summary(gllmm_E2b_noConsequentialist)
bf_models(gllmm_E2b_noConsequentialist, gllmm_E2b, denominator = 2)
#--> Decisive evidence against a null effect of consequentialist majority

# H3
## data preparation
load('data/final_data_amc01.RData', data_amc01 <- new.env())
data_amc01$df_long$experiment <- 'amc01'
df_long$experiment <- 'amc02'
df_comb <- bind_rows(data_amc01$df_long, df_long) %>% 
  mutate(consensus_consistency = ifelse(experiment == 'amc01', 1, 0)
         , consensus_consistency_verb = factor(ifelse(consensus_consistency == 1, 'high', 'low'), levels = c("low", "high"), labels = c("low", "high"))
         , experiment = as.factor(experiment)
         )

### contrasts
contrasts(df_comb$condition) <- contrasts(df_long$condition)
contrasts(df_comb$consensus_consistency_verb) <- contrasts(df_comb$consensus_consistency_verb)-.5
df_comb <- df_comb %>%
  mutate(consensus_consistency_contrLow = case_when(
      consensus_consistency_verb == "low" ~ -.5
      , consensus_consistency_verb == "high" ~ .5
    ))

## HLMing
gllmm_H3 <- glmer(initial_judgment_verb ~ (1|CASE) + (1|ITEM) 
                    + consensus_consistency_contrLow
                    + condition_contrDeontological
                    + condition_contrConsequentialist
                    + condition_contrDeontological_x_consensus_consistency_contrLow
                    + condition_contrConsequentialist_x_consensus_consistency_contrLow
                  , data = df_comb %>% 
                    mutate(
                      condition_contrDeontological_x_consensus_consistency_contrLow = condition_contrDeontological * consensus_consistency_contrLow
                      , condition_contrConsequentialist_x_consensus_consistency_contrLow = condition_contrConsequentialist * consensus_consistency_contrLow
                    )
                  , family = binomial(link='logit')
                  , control = glmerControl(optimizer='bobyqa')
                  ) #reference category = original-control
summary(gllmm_H3)
fixef(gllmm_H3) * transFac #Cohen's d

### BF testing of null effects
gllmm_H3_noConsensusConsistency <- update(
  gllmm_H3,
  . ~ . - consensus_consistency_contrLow
)
#summary(gllmm_H3_noConsensusConsistency)
bf_models(gllmm_H3_noConsensusConsistency, gllmm_H3, denominator = 2)
#--> Anecdotal evidence against a null effect of consensus consistency

gllmm_H3_noDeontological <- update(
  gllmm_H3,
  . ~ . - condition_contrDeontological
)
#summary(gllmm_H3_noDeontological)
bf_models(gllmm_H3_noDeontological, gllmm_H3, denominator = 2)
#--> Strong evidence for a null effect of deontological majority

gllmm_H3_noConsequentialist <- update(
  gllmm_H3,
  . ~ . - condition_contrConsequentialist
)
#summary(gllmm_H3_noConsequentialist)
bf_models(gllmm_H3_noConsequentialist, gllmm_H3, denominator = 2)
#--> Decisive evidence against a null effect of consequentialist majority

gllmm_H3_noDeontologicalxConsensusConsistency <- update(
  gllmm_H3,
  . ~ . - condition_contrDeontological_x_consensus_consistency_contrLow
)
#summary(gllmm_H3_noDeontologicalxConsensusConsistency)
bf_models(gllmm_H3_noDeontologicalxConsensusConsistency, gllmm_H3, denominator = 2)
#--> Moderate evidence for a null effect of deontological majority x consensus consistency

gllmm_H3_noConsequentialistxConsensusConsistency <- update(
  gllmm_H3,
  . ~ . - condition_contrConsequentialist_x_consensus_consistency_contrLow
)
#summary(gllmm_H3_noConsequentialistxConsensusConsistency)
bf_models(gllmm_H3_noConsequentialistxConsensusConsistency, gllmm_H3, denominator = 2)
#--> Decisive evidence against a null effect of consequentialist majority x consensus consistency


#########################
### POST-HOC ANALYSES ###
#########################

# (planned) contrasts for H3-testing
gllmm_H3_amc01 <- glmer(initial_judgment_verb ~ (1|CASE) + (1|ITEM) + condition * consensus_consistency
                        , data = df_comb %>% 
                          mutate(consensus_consistency = -(consensus_consistency-1)) #switch around reference level of consensus consistency
                        , family = binomial(link='logit')
                        , control = glmerControl(optimizer='bobyqa')
                        ) #reference category = JAS-control
summary(gllmm_H3_amc01)
fixef(gllmm_H3_amc01) * transFac #Cohen's d

gllmm_H3_amc02 <- glmer(initial_judgment_verb ~ (1|CASE) + (1|ITEM) + condition * consensus_consistency
                        , data = df_comb
                        , family = binomial(link='logit')
                        , control = glmerControl(optimizer='bobyqa')
                        ) #reference category = JAS-control
summary(gllmm_H3_amc02)
fixef(gllmm_H3_amc02) * transFac #Cohen's d

# continuous consensus information
## H1-E1
df_long %>% 
  ggplot(aes(x = consensus)) + 
    geom_histogram() +
    facet_wrap(~condition, nrow = 1)

gllmm_H1E1_ph2 <- glmer(final_judgment ~ (1|CASE) + (1|ITEM) 
                          + initial_judgment_contrConsequentialist * consensus_consequentialist
                      , data = df_long %>% 
                        mutate(consensus_consequentialist = ifelse(condition == 'deontological', 1-consensus, consensus)) #= continuous measure of how consequentialist the majority is (i.e., even if it is leaning deontological overall (i.e., < 0.5), higher values still indicate more people chose the consequentialist option compared to lower values)
                      , family = binomial(link='logit')
                      , control = glmerControl(optimizer='bobyqa')
                    )
summary(gllmm_H1E1_ph2)

### moderation analysis
gllmm_H1E1_ph3 <- glmer(final_judgment ~ (1|CASE) + (1|ITEM) 
                            + initial_judgment_contrConsequentialist * consensus
                            + condition_contrConsequentialist * consensus
                            + condition_contrConsequentialist_x_initial_judgment_contrConsequentialist
                        , data = df_long %>% 
                            mutate(
                              condition_contrConsequentialist = ifelse(condition == 'consequentialist', .5, -.5)
                              , condition_contrConsequentialist_x_initial_judgment_contrConsequentialist = condition_contrConsequentialist * initial_judgment_contrConsequentialist
                            )
                        , family = binomial(link='logit')
                        , control = glmerControl(optimizer='bobyqa')
                      )
summary(gllmm_H1E1_ph3)

