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
df_wide_raw <- read.table('data/rdata_5489153678925_2026-11-30_17-11.csv', header = T, sep = "\t", dec = ".", quote = "\"")
df_wide_raw <- df_wide_raw %>% mutate(replication = factor((PO01 %in% c(7,8,9))*1)) #add replication indicator
N_raw <- df_wide_raw %>% group_by(replication) %>% summarize(n())

# anonymization etc.
df_wide_raw$SERIAL <- NULL #SoSci Survey identifier
df_wide_raw$REF <- NULL #SoSci Survey identifier
df_wide_raw$FO01_RV1 <- NULL #Bilendi identifier

## logical format
df_wide_raw$DE02_01a <- ifelse(df_wide_raw$DE02_01a == FALSE, 1, 2) #prefer not to say
df_wide_raw <- df_wide_raw %>%
  mutate(across(where(is.logical), as.integer))

## remove incomplete study
df_wide_raw <- df_wide_raw %>% filter(FINISHED==1) 
# (1 - nrow(df_wide_raw)/N_raw) * 100 #relative reduction in sample size
# N_raw <- nrow(df_wide_raw)
left_join(df_wide_raw %>% group_by(replication) %>% summarize(n()), N_raw, by = "replication") %>% 
  mutate('rel_reduction' = (1 - `n().x`/`n().y`) * 100) %>% as.data.frame()
N_raw <- df_wide_raw %>% group_by(replication) %>% summarize(n())

## remove for technical reasons
#df_wide_raw <- df_wide_raw %>% filter(FO01sJS==1) #JS activated

## remove for no consent
df_wide_raw <- df_wide_raw %>% filter(FO03==2) #uninformed consent
df_wide_raw <- df_wide_raw %>% filter(FO05==2) #informed consent
left_join(df_wide_raw %>% group_by(replication) %>% summarize(n()), N_raw, by = "replication") %>% 
  mutate('rel_reduction' = (1 - `n().x`/`n().y`) * 100) %>% as.data.frame()
N_raw <- df_wide_raw %>% group_by(replication) %>% summarize(n())

# export
write.table(df_wide_raw, 'data/Asym_1_final_raw.csv', row.names = FALSE, sep = ";", dec = ".")

# loading anonymous data
df_wide <- read.table('data/Asym_1_final_raw.csv', header = T, sep = ";", dec = ".", quote = "\"")

# variables
## judgments
df_wide <- df_wide %>% 
  mutate_at(.vars=vars(starts_with('E1'), starts_with('E2')), ~ -(.x-2))

## conditions
df_wide <- df_wide %>%
  mutate(condition = factor(case_when(PO01 %in% c(1,2,7) ~ 'deontological'
                                                  , PO01 %in% c(3,4,8) ~ 'consequentialist'
                                                  , PO01 %in% c(5,6,9) ~ 'control'
                                                  ), levels=c('control','deontological','consequentialist'))
         , condition_num = case_when(condition=='control' ~ -1
                                               , condition=='deontological' ~ 0
                                               , condition=='consequentialist' ~ 1
                                               )
         )

## sample sizes
N <- df_wide %>% group_by(replication) %>% summarize(n())
N_cond <- df_wide %>% group_by(replication, condition) %>% summarize(n())
M <- 10 #number of items

# preregistered filtering
## complete study
df_wide <- df_wide %>% filter(FINISHED==1) 
left_join(df_wide %>% group_by(replication) %>% summarize(n()), N, by = 'replication') %>% 
  mutate('rel_reduction' = (1 - `n().x`/`n().y`) * 100) %>% as.data.frame()
N <- df_wide %>% group_by(replication) %>% summarize(n())

## failed to answer any of the dilemma judgment questions
df_wide <- df_wide %>% filter_at(vars(starts_with('E2')), all_vars(!is.na(.)))
left_join(df_wide %>% group_by(replication) %>% summarize(n()), N, by = 'replication') %>% 
  mutate('rel_reduction' = (1 - `n().x`/`n().y`) * 100) %>% as.data.frame()
N <- df_wide %>% group_by(replication) %>% summarize(n())

## attention check failed
df_wide <- df_wide %>% filter(FO06==5) 
left_join(df_wide %>% group_by(replication) %>% summarize(n()), N, by = 'replication') %>% 
  mutate('rel_reduction' = (1 - `n().x`/`n().y`) * 100) %>% as.data.frame()
N <- df_wide %>% group_by(replication) %>% summarize(n())

# export
write.csv(df_wide %>% filter(replication == 1), 'data/Asym_1_processed_dataset2.csv', row.names = FALSE)
write.csv(df_wide %>% filter(replication == 0), 'data/Asym_1_processed_dataset1.csv', row.names = FALSE)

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
  mutate(item_order = strsplit(item_order, "_")) %>% 
  rowwise() %>% mutate(trial = which(ITEM == item_order) - 1) %>% ungroup() %>% #starting counting at 0 --> more meaningful intercept for post-hoc analyses including trial number below
  #mutate(ITEM = factor(ITEM)) %>% #done below after consensus matching
  mutate(CASE = factor(CASE))

# judgments
df_long <- df_long %>% 
  #mutate_at(.vars=c('initial_judgment','final_judgment'), ~ -(.x-2)) %>% #already implemented above in df_wide
  mutate(initial_judgment_verb = factor(ifelse(initial_judgment==1, 'consequentialist', 'deontological'), levels=c('deontological','consequentialist'))
         , final_judgment_verb = factor(ifelse(final_judgment==1, 'consequentialist', 'deontological'), levels=c('deontological','consequentialist'))
         )
  
## contrasts
contrasts(df_long$replication) <- contrasts(df_long$replication)-.5
contrasts(df_long$initial_judgment_verb) <- contrasts(df_long$initial_judgment_verb)-.5
# contrasts(df_long$condition) <- contrasts(df_long$condition) - .5 #This was preregistered, but the coding below is more appropriate (for the Intercept constituting the grand mean)

### Also define as individual factors (for BF testing below)
df_long <- df_long %>%
  mutate(replication_contrTRUE = case_when(
            replication == 0 ~ -0.5
            , replication == 1 ~  0.5
          )
          , initial_judgment_contrConsequentialist = case_when(
            initial_judgment_verb == "deontological" ~ -0.5
            , initial_judgment_verb == "consequentialist" ~  0.5
          ))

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
save(df_wide, df_long, file="data/final_data_amc01.RData")



####################
### DESCRIPTIVES ###
####################

# meta
## duration
hist(df_wide$TIME_SUM/60)

# demographic
## age
hist(df_wide[df_long$replication == 1,]$DE02_01)
mean(df_wide[df_long$replication == 1,]$DE02_01, na.rm = T); sd(df_wide[df_long$replication == 1,]$DE02_01, na.rm = T)
median(df_wide[df_long$replication == 1,]$DE02_01, na.rm = T); IQR(df_wide[df_long$replication == 1,]$DE02_01, na.rm = T)

hist(df_wide[df_long$replication == 0,]$DE02_01)
mean(df_wide[df_long$replication == 0,]$DE02_01, na.rm = T); sd(df_wide[df_long$replication == 0,]$DE02_01, na.rm = T)
median(df_wide[df_long$replication == 0,]$DE02_01, na.rm = T); IQR(df_wide[df_long$replication == 0,]$DE02_01, na.rm = T)

## gender
table(df_long[df_long$replication == 1,]$DE01)/M

table(df_long[df_long$replication == 0,]$DE01)/M

# experimental
describe(df_long$initial_judgment)
describe(df_long$final_judgment)

df_long %>% 
  filter(replication == 0) %>% 
  summarize('shift_rate'=sum(final_judgment != initial_judgment) / n()) #rel. share of judgment shifts

## replication
df_long %>%
  filter(replication == 1) %>%
  mutate(phase = factor("final")) %>%
  mutate(condition = factor(condition, levels = c("deontological", "control", "consequentialist"), labels = c("deontological", "control", "consequentialist"))) %>%
  ggplot(aes(x = phase, y = final_judgment, fill = condition)) +
    stat_summary(fun.y = mean, geom = "bar", width = .5, position = position_dodge(.75)) +
    stat_summary(fun.data = mean_cl_normal, geom = "errorbar", width = 0.25, linewidth = .5, position = position_dodge(.75)) + 
    scale_fill_manual(values = c("deontological" = "blue", "control" = "darkgray", "consequentialist" = "red")) +
    coord_cartesian(ylim = c(0, 1), xlim = c(0.5, 1.5), expand = F) +
    labs(x = "Judgment phase", y = "Proportion of consequentialist judgments", fill = "Majority") +
    theme_bw() +
    theme(
        axis.title.x = element_blank(), # Removes the x-axis title
        axis.text.x  = element_blank(), # Removes the x-axis text/labels
        axis.ticks.x = element_blank()  # Removes the x-axis tick marks
      )
ggsave("output/Figure1.png", width = 16.5, height = 8, units = "cm", dpi = 1200)

## advice taking
df_long %>%
  filter(replication == 0) %>% 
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
ggsave("output/Figure2.png", width = 16.5, height = 8, units = "cm", dpi = 1200)

## "An Asymmetric Moral Conformity Effect: Subjects Conform to Deontological But Not Consequentialist Majorities"?
df_long %>% 
  filter(replication == 0) %>% 
  group_by(condition) %>% 
  summarize('shift_rate'=sum(final_judgment != initial_judgment) / n())

### type of judgment shift (if at all)
df_long <- df_long %>% mutate(type = case_when(final_judgment > initial_judgment ~ 'consequentialist_shift'
                                     , final_judgment < initial_judgment ~ 'deontological_shift'
                                     , (final_judgment == initial_judgment) & (initial_judgment == 1) ~ 'consequentialist_hold'
                                     , (final_judgment == initial_judgment) & (initial_judgment == 0) ~ 'deontological_hold'
                                     ))
df_long %>% 
  filter(replication == 0) %>% 
  group_by(type) %>% 
  summarize(n() / nrow(df_long))

df_long <- df_long %>% mutate(type2 = case_when((final_judgment == initial_judgment) & (condition_num == initial_judgment) ~ 'hold_advised'
                                     , (final_judgment == initial_judgment) & (condition_num != initial_judgment) ~ 'hold_unadvised'
                                     , (final_judgment != initial_judgment) & (condition_num != initial_judgment) ~ 'shift_advised'
                                     , (final_judgment != initial_judgment) & (condition_num == initial_judgment) ~ 'shift_unadvised'
                                     ))
df_long %>% 
  filter(replication == 0) %>%
  group_by(type2) %>% 
  summarize(n() / nrow(df_long))



##############
### HLMing ###
##############

transFac <- (sqrt(3)/pi) #factor to transform LOR to Cohen's d

# replication
## H3
gllmm_H3 <- glmer(final_judgment ~ (1|CASE) + (1|ITEM) + condition_contrDeontological + condition_contrConsequentialist
                  , data = df_long %>% 
                    filter(replication == 1)
                  , family = binomial(link='logit')
                  , control = glmerControl(optimizer='bobyqa')
                  ) #reference category = original-control
summary(gllmm_H3)
fixef(gllmm_H3) * transFac #Cohen's d

### BF testing of null effects
gllmm_H3_noDeontological <- update(
  gllmm_H3,
  . ~ . - condition_contrDeontological
)
summary(gllmm_H3_noDeontological)
bf_models(gllmm_H3_noDeontological, gllmm_H3, denominator = 2)
#--> Anectodal evidence for a null effect of deontological majority

gllmm_H3_noConsequentialist <- update(
  gllmm_H3,
  . ~ . - condition_contrConsequentialist
)
summary(gllmm_H3_noConsequentialist)
bf_models(gllmm_H3_noConsequentialist, gllmm_H3, denominator = 2)
#--> Moderate evidence for a null effect of consequentialist majority

# JAS
## H1-E1
gllmm_H1E1 <- glmer(final_judgment ~ (1|CASE) + (1|ITEM) 
                    + initial_judgment_contrConsequentialist
                    + condition_contrDeontological
                    + condition_contrConsequentialist
                    + condition_contrDeontological_x_initial_judgment_contrConsequentialist
                    + condition_contrConsequentialist_x_initial_judgment_contrConsequentialist
                  , data = df_long %>% 
                    filter(replication == 0) %>%
                    mutate(
                      condition_contrDeontological_x_initial_judgment_contrConsequentialist = condition_contrDeontological * initial_judgment_contrConsequentialist
                      , condition_contrConsequentialist_x_initial_judgment_contrConsequentialist = condition_contrConsequentialist * initial_judgment_contrConsequentialist
                    )
                  , family = binomial(link='logit')
                  , control = glmerControl(optimizer='bobyqa')
                  ) #reference category = original-control
summary(gllmm_H1E1)
fixef(gllmm_H1E1) * transFac #Cohen's d

### BF testing of null effects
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
#--> Moderate evidence for a null effect of consequentialist majority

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
                    filter(replication == 0) %>%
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
#--> Anectodal evidence for a null effect of deontological majority

gllmm_E2a_noConsequentialist <- update(
  gllmm_E2a,
  . ~ . - condition_contrConsequentialist
)
#summary(gllmm_E2a_noConsequentialist)
bf_models(gllmm_E2a_noConsequentialist, gllmm_E2a, denominator = 2)
#--> Moderate evidence for a null effect of consequentialist majority

## E2b
gllmm_E2b <- glmer(final_judgment ~ (1|CASE) + (1|ITEM) 
                    + initial_judgment
                    + condition_contrDeontological
                    + condition_contrConsequentialist
                    + condition_contrDeontological_x_initial_judgment
                    + condition_contrConsequentialist_x_initial_judgment
                  , data = df_long %>% 
                    filter(replication == 0) %>%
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
#--> Strong evidence for a null effect of consequentialist majority



#########################
### POST-HOC ANALYSES ###
#########################

# H3 in JAS-data
gllmm_H3.1 <- glmer(final_judgment ~ (1|CASE) + (1|ITEM) + condition_contrDeontological + condition_contrConsequentialist
                    , data = df_long %>% 
                        filter(replication == 0)
                    , family = binomial(link='logit')
                    , control = glmerControl(optimizer='bobyqa')
                    ) #reference category = JAS-control
summary(gllmm_H3.1)
fixef(gllmm_H3.1) * transFac #Cohen's d

# influence of manipulation on IV?
gllmm_ph1 <- glmer(initial_judgment_verb ~ (1|CASE) + (1|ITEM) + condition_contrDeontological + condition_contrConsequentialist
                   , data = df_long %>% filter(replication == 0) #%>% filter(trial==0)
                   , family = binomial(link='logit')
                   , control = glmerControl(optimizer='bobyqa')
                   ) #reference category = JAS-control
summary(gllmm_ph1)
fixef(gllmm_ph1) * transFac #Cohen's d

## BF testing of null effects
gllmm_ph1_noDeontological <- update(
  gllmm_ph1,
  . ~ . - condition_contrDeontological
)
#summary(gllmm_ph1_noDeontological)
bf_models(gllmm_ph1_noDeontological, gllmm_ph1, denominator = 2)
#--> Anectodal evidence for a null effect of deontological majority

gllmm_ph1_noConsequentialist <- update(
  gllmm_ph1,
  . ~ . - condition_contrConsequentialist
)
#summary(gllmm_ph1_noConsequentialist)
bf_models(gllmm_ph1_noConsequentialist, gllmm_ph1, denominator = 2)
#--> Moderate evidence for a null effect of consequentialist majority

# ## effect of manipulation on IE --> cannot use IE for assessing shift --> replicate all analyses with trial number as predictor
# ### H1-E1
# gllmm_H1E1_ph <- update(gllmm_H1E1, . ~ . + trial + condition:trial + initial_judgment_verb:trial)
# summary(gllmm_H1E1_ph)

# ### E2a
# gllmm_E2a_ph <- update(gllmm_E2a, . ~ . + trial + condition:trial + initial_judgment:trial)
# summary(gllmm_E2a_ph)

# ### E2b
# gllmm_E2b_ph <- update(gllmm_E2b, . ~ . + trial + condition:trial + initial_judgment:trial)
# summary(gllmm_E2b_ph)

# time effect 
#df_long$trial <- scale(df_long$trial) #z-standardization for proper/better random intercept interpretation

## "value expression"
gllmm_ph1.2 <- update(gllmm_ph1, . ~ . + condition * trial)
summary(gllmm_ph1.2)

### Sig. effect of condition at intercept (i.e., where trial = 0, i.e., no majorities encountered yet) very surprising --> check same model for first two initial judgments only (i.e., descriptive norm cannot exist yet)
df_long %>% 
  filter(replication == 0) %>% 
  # filter(trial < 2) %>%
  # filter(trial == 0) %>%
  group_by(CASE) %>% 
  mutate(initial_judgment = sum(initial_judgment)) %>% 
  group_by(condition) %>% 
  summarize(mean_cl_normal(initial_judgment)) %>% 
  ggplot(aes(x = condition, y = y)) + 
    geom_col() +
    geom_errorbar(aes(ymin = ymin, ymax = ymax), width = .2)
df_long %>% 
  filter(replication == 0) %>% 
  group_by(condition, trial) %>% 
  summarize(mean_cl_normal(initial_judgment)) %>% 
  ggplot(aes(x = condition, y = y)) + 
    geom_col() +
    geom_errorbar(aes(ymin = ymin, ymax = ymax), width = .2) +
    facet_wrap(~trial, nrow = 2)
gllmm_ph1.3 <- update(gllmm_ph1.2, data = gllmm_ph1.2@frame %>% filter(trial < 2))
summary(gllmm_ph1.3)

# continuous consensus information
## H1-E1
df_long %>% 
  ggplot(aes(x = consensus)) + 
    geom_histogram() +
    facet_wrap(~condition, nrow = 1)

gllmm_H3_ph2 <- glmer(final_judgment ~ (1|CASE) + (1|ITEM) 
                          + consensus_consequentialist
                      , data = df_long %>% 
                        filter(replication == 1) %>%
                        mutate(consensus_consequentialist = ifelse(condition == 'deontological', 1-consensus, consensus)) #= continuous measure of how consequentialist the majority is (i.e., even if it is leaning deontological overall (i.e., < 0.5), higher values still indicate more people chose the consequentialist option compared to lower values)
                      , family = binomial(link='logit')
                      , control = glmerControl(optimizer='bobyqa')
                    )
summary(gllmm_H3_ph2)

gllmm_H1E1_ph2 <- glmer(final_judgment ~ (1|CASE) + (1|ITEM) 
                          + initial_judgment_contrConsequentialist * consensus_consequentialist
                      , data = df_long %>% 
                        filter(replication == 0) %>%
                        mutate(consensus_consequentialist = ifelse(condition == 'deontological', 1-consensus, consensus)) #= continuous measure of how consequentialist the majority is (i.e., even if it is leaning deontological overall (i.e., < 0.5), higher values still indicate more people chose the consequentialist option compared to lower values)
                      , family = binomial(link='logit')
                      , control = glmerControl(optimizer='bobyqa')
                    )
summary(gllmm_H1E1_ph2)

### moderation analysis
gllmm_H1E1_ph2 <- glmer(final_judgment ~ (1|CASE) + (1|ITEM) 
                          + initial_judgment_contrConsequentialist * consensus
                          + condition_contrConsequentialist * consensus
                          + condition_contrConsequentialist_x_initial_judgment_contrConsequentialist
                      , data = df_long %>% 
                        filter(replication == 0) %>%
                          mutate(
                            condition_contrConsequentialist = ifelse(condition == 'consequentialist', .5, -.5)
                            , condition_contrConsequentialist_x_initial_judgment_contrConsequentialist = condition_contrConsequentialist * initial_judgment_contrConsequentialist
                          )
                      , family = binomial(link='logit')
                      , control = glmerControl(optimizer='bobyqa')
                    )
summary(gllmm_H1E1_ph2)

# mega-analysis
gllmm_ph2 <- glmer(final_judgment ~ (1|CASE) + (1|ITEM) 
                    + replication_contrTRUE
                    + condition_contrDeontological
                    + condition_contrConsequentialist
                    + condition_contrDeontological_x_replication_contrTRUE
                    + condition_contrConsequentialist_x_replication_contrTRUE
                  , data = df_long %>% 
                    mutate(
                      condition_contrDeontological_x_replication_contrTRUE = condition_contrDeontological * replication_contrTRUE
                      , condition_contrConsequentialist_x_replication_contrTRUE = condition_contrConsequentialist * replication_contrTRUE
                    )
                  , family = binomial(link='logit')
                  , control = glmerControl(optimizer='bobyqa')
                  ) #reference category = original-control
summary(gllmm_ph2)
fixef(gllmm_ph2) * transFac #Cohen's d

## BF testing of null effects
gllmm_ph2_noReplication <- update(
  gllmm_ph2,
  . ~ . - replication_contrTRUE
)
#summary(gllmm_ph2_noReplication)
bf_models(gllmm_ph2_noReplication, gllmm_ph2, denominator = 2)
#--> Anecdotal evidence against a null effect of consensus consistency

gllmm_ph2_noDeontological <- update(
  gllmm_ph2,
  . ~ . - condition_contrDeontological
)
#summary(gllmm_ph2_noDeontological)
bf_models(gllmm_ph2_noDeontological, gllmm_ph2, denominator = 2)
#--> Strong evidence for a null effect of deontological majority

gllmm_ph2_noConsequentialist <- update(
  gllmm_ph2,
  . ~ . - condition_contrConsequentialist
)
#summary(gllmm_ph2_noConsequentialist)
bf_models(gllmm_ph2_noConsequentialist, gllmm_ph2, denominator = 2)
#--> Decisive evidence against a null effect of consequentialist majority

gllmm_ph2_noDeontologicalxReplication <- update(
  gllmm_ph2,
  . ~ . - condition_contrDeontological_x_replication_contrTRUE
)
#summary(gllmm_ph2_noDeontologicalxReplication)
bf_models(gllmm_ph2_noDeontologicalxReplication, gllmm_ph2, denominator = 2)
#--> Moderate evidence for a null effect of deontological majority x consensus consistency

gllmm_ph2_noConsequentialistxReplication <- update(
  gllmm_ph2,
  . ~ . - condition_contrConsequentialist_x_replication_contrTRUE
)
#summary(gllmm_ph2_noConsequentialistxReplication)
bf_models(gllmm_ph2_noConsequentialistxReplication, gllmm_ph2, denominator = 2)
#--> Decisive evidence against a null effect of consequentialist majority x consensus consistency




########################
### POWER SIMULATION ###
########################

# # power simulation for Study 2 (WS-manipulation of consensus)
# #IMPORTANT: done as WS-adaption to power simulation for Study 1 (i.e., in separate script)
# 
# seed = 42
# set.seed(seed)
# 
# ## effect sizes
# ### using observed effect sizes
# #### transforming LOR to Cohen's d
# transFac <- (sqrt(3)/pi)^(-1)
# dmm_H1E1 <- fixef(gllmm_H1E1) * transFac^(-1)
# dmm_H1E1 #CAUTION: better not use those (esp. for H1), as initial judgment was not independent of manipulation in Study 1!
# 
# #### random effects
# theta_H1E1 <- VarCorr(gllmm_H1E1)
# theta_H1E1
# 
# ### making same assumptions as for power simulation for Study 1
# dmm <- c('H1'=0.9, 'H2'=-0.3, 'E1'=0.3, 'E2a'=-0.3, 'E2b'=-0.3)
# LOR <- dmm * transFac
# 
# para <- NULL
# para$theta <- c('CASE.(Intercept)' = 1, 'ITEM.(Intercept)' = 1) #NOTE: sd=1 implies standard normal REs
# para$beta <- c('(Intercept)' = 0
#                , 'conditiondeontological' = LOR[['H2']]
#                , 'conditionconsequentialist' = -LOR[['H2']]
#                , 'initial_judgment_verbconsequentialist' = LOR[['H1']] #large effect
#                , 'conditiondeontological:initial_judgment_verbconsequentialist' = 0
#                , 'conditionconsequentialist:initial_judgment_verbconsequentialist' = 0
#                )
# para
# 
# ## simulating the dependent variable
# ##moralAT:
# df_long$final_judgment_sim <- simulate(~ (1|CASE) + (1|ITEM) + condition*initial_judgment_verb
#                                   , newdata = df_long
#                                   , newparams = para
#                                   , family = binomial(link = 'logit')
#                                   , seed = seed
#                                   )
# # df_long$final_judgment <- df_long$final_judgment_sim[,1]
# # 
# # summary(df_long$final_judgment)
# # df_long %>% summarize('shift_rate'=sum(final_judgment != initial_judgment) / n()) #rel. share of judgment shifts
# # df_long %>% group_by(condition) %>% summarize('shift_rate'=sum(final_judgment != initial_judgment) / n())


