setwd("~/Desktop/dissertation/data")
forge.3 <- read.csv("forge_7.csv")
thomas.2 <- read.csv("thomas2.csv")
SRDP <- read.csv("SRDP.csv")

#install.packages("stringdist")
#install.packages("dplyr")
#install.packages("texreg")
#install.packages("ggplot2")

library(ggplot2)
library(stringdist)
library(dplyr)
library(texreg)

#Merging Thomas with FORGE

fix_encoding <- function(x) {
  x %>%
    str_replace_all("Ð", "-") %>%   
    str_trim()
}

thomas_forge_4 <- thomas.2 %>%
  inner_join(forge.3, by = "sideb", suffix = c("_thomas", "_forge"))

thomas.3 <- thomas.2 %>%
              group_by(sideb,number_episode) %>%
                 mutate(terrorist_sum = sum(count_state))

thomas_forge_4 <- thomas_forge_4 %>%
  group_by(sideb,number_episode) %>%
  mutate(terrorist_sum = sum(count_state))


#Creating subset of data for groups that have used terrorism

thomas_terror <- thomas_forge_4[thomas_forge_4$terrorist_sum > 0, ]
table(thomas_terror)

#Variables for H1 & H2

thomas_forge_4$terrorist <- ifelse(thomas_forge_4$terrorist_sum > 0, 1, 0)

thomas_terror$success <- as.numeric(thomas_terror$strong_number_of_concessions==1 |
                        thomas_terror$weak_number_ofconcessions==1 |
                        thomas_terror$pol_strong_number_of_concessions==1)

thomas_terror$negotiations <- as.numeric(thomas_terror$negotiations==1)

thomas_terror$secession <- as.numeric(thomas_terror$secession==1)

thomas_terror$empire <- as.numeric(thomas_terror$empire==1)

thomas_terror$regime_change <- as.numeric(thomas_terror$goalchange==1 | thomas_terror$goaldem==1)

thomas_terror$policy_change <- as.numeric(thomas_terror$goalrights==1 | thomas_terror$goalrep==1 | thomas_terror$goalauto==1)


#Trends H1 

model_success_H1 <- glm(success~secession,data=thomas_terror,family="binomial") 

model_neg_H1 <- glm(negotiations~secession, data = thomas_terror, family="binomial")
screenreg(list("Negotiations"=model_neg_H1, "Concessions"=model_success_H1), custom.coef.map = list ("secession" = "Terrorist secessionism"))


#Robustness checks for H1 by using SRDP
H1_SRDP_model <- glm(success_SRDP~terrorist_secess, data = SRDP, family = "binomial")
screenreg(list("H1 SRDP" = H1_SRDP_model), custom.coef.map = list ("terrorist_secess" = "Terrorist secessionism"))


#H1 plot 
ggplot(thomas_terror, aes(x=as.factor(secession), fill=as.factor(negotiations))) +
  geom_bar(position="fill") +
  scale_x_discrete(labels=c("0"="Non-Secessionist Terrorist", 
                            "1"="Secessionist Terrorist")) +
  scale_y_continuous(labels=scales::percent) +
  scale_fill_manual(values=c("grey70", "steelblue"),
                    labels=c("No Negotiations", "Negotiations")) +
  labs(x="Group Type", y="Percentage", fill="Outcome",
       title="Negotiations Rate for Secessionist vs Non-Secessionist Terrorism") +
  theme_minimal()

ggplot(thomas_terror, aes(x=as.factor(secession), fill=as.factor(success))) +
  geom_bar(position="fill") +
  scale_x_discrete(labels=c("0"="Non-Secessionist Terrorist", 
                            "1"="Secessionist Terrorist")) +
  scale_y_continuous(labels=scales::percent) +
  scale_fill_manual(values=c("grey70", "steelblue"),
                    labels=c("No Concessions", "Concessions")) +
  labs(x="Group Type", y="Percentage", fill="Outcome",
       title="Concessions Rate for Secessionist vs Non-Secessionist Terrorism") +
  theme_minimal()

ggplot(thomas_terror, aes(x=as.factor(secession), y=success, 
                           fill=as.factor(secession))) +
  geom_violin(alpha=0.4) +                          
  geom_jitter(width=0.2, height=0.02, alpha=0.2,   
              colour="grey30") +
  scale_x_discrete(labels=c("0"="Non-Secessionist", "1"="Secessionist")) +
  scale_fill_manual(values=c("grey70", "steelblue")) +
  labs(x="Terror Type", y="Concessions",
       fill="Terror Type",
       title="Distribution of Concessions by Terror Type") +
  theme_minimal() +
  theme(legend.position="none") #violin plot 

ggplot(thomas_terror, aes(x=as.factor(secession), y=negotiations, 
                          fill=as.factor(secession))) +
  geom_violin(alpha=0.4) +                          
  geom_jitter(width=0.2, height=0.02, alpha=0.2,   
              colour="grey30") +
  scale_x_discrete(labels=c("0"="Non-Secessionist", "1"="Secessionist")) +
  scale_fill_manual(values=c("grey70", "steelblue")) +
  labs(x="Terror Type", y="Negotiations",
       fill="Terror Type",
       title="Distribution of Negotiations by Terror Type") +
  theme_minimal() +
  theme(legend.position="none") 


#H1 Confounding variables
model_H1_confounders <- glm(success~secession+rebel_strength_new+intensity+lngdp, data = thomas_terror, family="binomial")

model_H1_confounders_2 <- glm(negotiations~secession+rebel_strength_new+intensity+lngdp, data = thomas_terror, family="binomial")
screenreg(list("Confounders Negotiations"=model_H1_confounders_2, "Confounders Concessions"=model_H1_confounders),
          custom.coef.map = list ("secession" = "Terrorist secessionism", "rebel_strength_new" = "Rebel strength", "intensity" = "Intensity of conflict", "lngdp" = "Logged GDP"))     


#H1 over time
model_time <- glm(success ~ secession + number_episode + 
                    I(number_episode^2) + I(number_episode^3),
                  data=thomas_terror, family="binomial")
model_time_neg <- glm(negotiations ~ secession + number_episode + 
                    I(number_episode^2) + I(number_episode^3),
                  data=thomas_terror, family="binomial")
screenreg(list("Concessions and time"=model_time, "Negotiations and time"=model_time_neg), custom.coef.map = list("secession"="Terorrist secession"))


thomas_terror$sec <- ifelse(thomas_terror$secession==1, 
                               "Secessionist", 
                               "Non-Secessionist") #labelling Secessionist VS non-Secessionists

secess_time_all <- aggregate(cbind(success, negotiations) ~ number_episode + sec, 
                             data=thomas_terror, 
                             FUN=mean, 
                             na.rm=TRUE) #aggregating time into one variable for secession

ggplot(secess_time_all, aes(x=number_episode, y=success)) +
  geom_point(colour="steelblue", alpha=0.6) +
  geom_smooth(method="glm",
              method.args=list(family="binomial"),
              colour="firebrick",
              se=TRUE) +
  scale_y_continuous(labels=scales::percent) +
  labs(x="Number of conflict episodes", y="Concessions Rate",
       title="Concessions Rate of Secessionist Groups Over Time") +
  theme_minimal()

ggplot(secess_time_all, aes(x=number_episode, y=negotiations)) +
  geom_point(colour="steelblue", alpha=0.6) +
  geom_smooth(method="glm",
              method.args=list(family="binomial"),
              colour="firebrick",
              se=TRUE) +
  scale_y_continuous(labels=scales::percent) +
  labs(x="Number of conflict episodes", y="Negotiations Rate",
       title="Negotiations Rate of Secessionist Groups Over Time") +
  theme_minimal()

#Statistics H2

model_conc_goals <- glm(success ~ secession + empire + regime_change + 
                         policy_change,
                       data=thomas_terror, family="binomial")
model_neg_goals <- glm(negotiations ~ secession + empire + regime_change + 
                          policy_change,
                        data=thomas_terror, family="binomial")
screenreg(list("Negotiations"=model_neg_goals, "Concessions" = model_conc_goals),
          custom.coef.map = list("secession" = "Secessionism", "empire"="Empire", "regime_change"= "Regime change", "policy_change" = "Policy change"))


#Descriptives H2

goals_summary <- data.frame(
  goal = c("Secession", "Empire", "Regime Change", "Policy Change"),
  success_rate = c(mean(thomas_terror$success[thomas_terror$secession==1], na.rm=TRUE),
                   mean(thomas_terror$success[thomas_terror$empire==1], na.rm=TRUE),
                   mean(thomas_terror$success[thomas_terror$regime_change==1], na.rm=TRUE),
                   mean(thomas_terror$success[thomas_terror$policy_change==1], na.rm=TRUE)),
  neg_rate = c(mean(thomas_terror$negotiations[thomas_terror$secession==1], na.rm=TRUE),
               mean(thomas_terror$negotiations[thomas_terror$empire==1], na.rm=TRUE),
               mean(thomas_terror$negotiations[thomas_terror$regime_change==1], na.rm=TRUE),
               mean(thomas_terror$negotiations[thomas_terror$policy_change==1], na.rm=TRUE)),
  n = c(sum(thomas_terror$secession==1, na.rm=TRUE),
        sum(thomas_terror$empire==1, na.rm=TRUE),
        sum(thomas_terror$regime_change==1, na.rm=TRUE),
        sum(thomas_terror$policy_change==1, na.rm=TRUE))
)

ggplot(goals_summary, aes(x=goal, y=success_rate)) +
  geom_bar(stat="identity", fill="steelblue", alpha=0.7) +
  geom_text(aes(label=paste0("n=", n)), vjust=-0.5) +
  scale_y_continuous(labels=scales::percent) +
  labs(x="Goal", y="Success Rate",
       title="Success Rate by Goal (Terrorist Groups)") +
  theme_minimal()

ggplot(goals_summary, aes(x=goal, y=neg_rate)) +
  geom_bar(stat="identity", fill="steelblue", alpha=0.7) +
  geom_text(aes(label=paste0("n=", n)), vjust=-0.5) +
  scale_y_continuous(labels=scales::percent) +
  labs(x="Goal", y="Negotiations Rate",
       title="Negotiation Rate by Goal (Terrorist Groups)") +
  theme_minimal()


#Spuriousness check with Thomas dataset

thomas_forge_4$terrorist <- ifelse(thomas_forge_4$terrorist_sum > 0, 1, 0)
table(thomas_forge_4$terrorist, useNA="always")

thomas_forge_4$success_OG <- as.numeric(thomas_forge_4$strong_number_of_concessions==1 |
                                       thomas_forge_4$weak_number_ofconcessions==1 |
                                       thomas_forge_4$pol_strong_number_of_concessions==1)
secession_general <- as.numeric(thomas_forge_4$secession==1)

thomas_forge_4$negotiations_OG <- as.numeric(thomas_forge_4$negotiations==1)

model_terrorist <- glm(success_OG ~ terrorist, 
                       data=thomas_forge_4, 
                       family="binomial")

screenreg(list("Model Terrorist" = model_terrorist),
          custom.coef.map = list("terrorist" = "Terrorism")) #NB: terrorist in general (not secessionist specifically)

model_terrorist_neg <- glm(negotiations_OG ~ secession_general*terrorist, 
                           data=thomas_forge_4, 
                           family="binomial")
model_terrorist_secession <- glm(success_OG ~ secession_general*terrorist, 
                       data=thomas_forge_4, 
                       family="binomial") #NB: models with interaction term

screenreg(list("Spurious test Concessions" = model_terrorist_secession, "Spurious test Negotiations" = model_terrorist_neg),
          custom.coef.map = list("terrorist" = "Terrorism", "secession_general"="Secessionist groups", "secession_general:terrorist"="Secessionist terrorists"))


#Spuriousness check with SRDP dataset
SRDP <- read.csv("SRDP.csv")

SRDP$terrorist_secess <- as.numeric(SRDP$X.6==1 & (SRDP$X.16==1 | SRDP$X.17==1 | SRDP$X.18==1 | SRDP$X.19==1))                        
SRDP$success_SRDP <- as.numeric(SRDP$X.26==1)
SRDP$peaceful_secess <- as.numeric(SRDP$X.6==1 & (SRDP$X.20==1 | SRDP$X.21==1 | SRDP$X.23==1 | SRDP$X.24==1 | SRDP$X.25==1))
SRDP$violent_secess <- as.numeric(SRDP$X.6==1 & (SRDP$X.12==1 | SRDP$X.13==1))
SRDP$mixed_any <- as.numeric((SRDP$terrorist_secess + SRDP$violent_secess + SRDP$peaceful_secess) > 1)


tactics_stats <- glm(success_SRDP~terrorist_secess+peaceful_secess+violent_secess, data = SRDP, family = "binomial")
screenreg(list("Tactics Model"= tactics_stats),
          custom.coef.map = list("terrorist_secess"="Terrorist secessionists", "peaceful_secess"="Non-violent secessionists",
                                 "violent_secess"="Guerrilla secessionists"))

tactics_summary <- data.frame(
  tactic = c("Mixed Method", "Terrorist", "Guerrilla/Violent", "Non-Violent"),
  success_rate = c(mean(SRDP$success_SRDP[SRDP$mixed_any==1], na.rm=TRUE),
                   mean(SRDP$success_SRDP[SRDP$terrorist_secess==1], na.rm=TRUE),
                   mean(SRDP$success_SRDP[SRDP$violent_secess==1], na.rm=TRUE),
                   mean(SRDP$success_SRDP[SRDP$peaceful_secess==1], na.rm=TRUE)),
  n = c(sum(SRDP$mixed_any==1, na.rm=TRUE),
        sum(SRDP$terrorist_secess==1, na.rm=TRUE),
        sum(SRDP$violent_secess==1, na.rm=TRUE),
        sum(SRDP$peaceful_secess==1, na.rm=TRUE))
)

ggplot(tactics_summary, aes(x=tactic, y=success_rate)) +
  geom_bar(stat="identity", fill="steelblue", alpha=0.7) +
  geom_text(aes(label=paste0("n=", n)), vjust=-0.5) +
  scale_y_continuous(labels=scales::percent) +
  labs(x="Tactic", y="Success Rate",
       title="Success Rate by Secessionist Tactic (SRDP)") +
  theme_minimal()





