## ----setup, include=FALSE-----------------------------------------------------
knitr::knit_hooks$set(purl = knitr::hook_purl)
knitr::opts_chunk$set(echo = TRUE)


## -----------------------------------------------------------------------------
library(tidyverse)
library(effectsize)
library(scales)
library(ggpubr)
library(tidyr)

#setwd("/Users/aliciasmith/Library/CloudStorage/OneDrive-SharedLibraries-TheUniversityofMelbourne/Caitlin\ Hitchcock\ -\ Melbourne\ Mechanisms\ of\ Mental\ Health/Projects/Left\ Write\ Hook/Mens\ Pilot\ 2025/Data")

setwd('/Users/alicismith/Library/CloudStorage/OneDrive-SharedLibraries-TheUniversityofMelbourne/Caitlin Hitchcock - Melbourne Mechanisms of Mental Health/Projects/Left Write Hook/Mens Pilot 2025/Data')

dataset_pre <- read_csv("LWH_Mens_Pilot_T1_Data.csv", show_col_types = F)
dataset_post <- read_csv("LWH_Mens_Pilot_T2_Data.csv", show_col_types = F)


## ----Wrangle dataset----------------------------------------------------------

# Join datasets 
pre <- dataset_pre %>%
  mutate(time = "Pre")

post <- dataset_post %>%
  mutate(time = "Post")

combined <- bind_rows(pre, post)
print(combined)

# Convert NAs
combined <- combined %>%
  mutate(across(everything(), ~ replace(.x, .x %in% c(-888, -999), NA)))

# Mean age
mean_age <- mean(dataset_pre$age)
print(paste0("The mean age of all 10 participants was: ", mean_age))

sd_age <- sd(dataset_pre$age)
print(paste0("The standard deviation was: ", sd_age))

# Count responses at each time point
totalResponses <- combined |> count(time) 
print(paste0("The total number of survey responses at baseline: ", totalResponses[2,2]))
print(paste0("The total number of survey responses at follow-up: ", totalResponses[1,2]))

# Count number of participants that completed both time points
fullCompleters <- combined |> dplyr::filter(n() == 2, .by = ID) |>
                        dplyr::summarize(count = n_distinct(ID))
print(paste0("The number of participants who completed the survey at both time points: ", fullCompleters))



## ----Score questionnaires-----------------------------------------------------

# Reverse score q6 in TMQ
combined$TMQQ_6 = 5 - combined$TMQQ_6

# DASS & MHC: Should be scored from 0 not 1
rescore <- c("DASS_21_1", "DASS_21_2", "DASS_21_3", "DASS_21_4", "DASS_21_5", "DASS_21_6", "DASS_21_7", "DASS_21_8", "DASS_21_9", "DASS_21_10", 
             "DASS_21_11", "DASS_21_12", "DASS_21_13", "DASS_21_14", "DASS_21_15", "DASS_21_16", "DASS_21_17", "DASS_21_18", "DASS_21_19", "DASS_21_20", "DASS_21_21", 'MHC_SF_1', 'MHC_SF_2', 'MHC_SF_3', 'MHC_SF_4', 'MHC_SF_5', 'MHC_SF_6', 'MHC_SF_7', 'MHC_SF_8', 'MHC_SF_9','MHC_SF_10', 'MHC_SF_11', 'MHC_SF_12', 'MHC_SF_13', 'MHC_SF_14')
combined[rescore] <- combined[rescore] - 1

# Create total scores
combined <- combined |> mutate(DASS_total = rowSums(across('DASS_21_1': 'DASS_21_21')),
                              DASS_dep_total = rowSums(across(c('DASS_21_3', 'DASS_21_5', 'DASS_21_10', 'DASS_21_13', 'DASS_21_16', 'DASS_21_17', 'DASS_21_21'))),
                              DASS_anx_total = rowSums(across(c('DASS_21_2', 'DASS_21_4', 'DASS_21_7', 'DASS_21_9', 'DASS_21_15', 'DASS_21_19', 'DASS_21_20'))),
                              DASS_stress_total = rowSums(across(c('DASS_21_1', 'DASS_21_6', 'DASS_21_8', 'DASS_21_11', 'DASS_21_12', 'DASS_21_14', 'DASS_21_18'))),
                              ITQ_PTSD_total = rowSums(across('ITQ_1_1':'ITQ_1_6')),  
                              ITQ_PTSD_Re_total = rowSums(across('ITQ_1_1':'ITQ_1_2')),
                              ITQ_PTSD_Av_total = rowSums(across('ITQ_1_3':'ITQ_1_4')),
                              ITQ_PTSD_Th_total = rowSums(across('ITQ_1_5':'ITQ_1_6')),
                              ITQ_DSO_total = rowSums(across('ITQ_3_1':'ITQ_3_6')), 
                              ITQ_DSO_AD_total = rowSums(across('ITQ_3_1':'ITQ_3_2')),
                              ITQ_DSO_NSC_total = rowSums(across('ITQ_3_3':'ITQ_3_4')),
                              ITQ_DSO_DR_total = rowSums(across('ITQ_3_5':'ITQ_3_6')),
                              TMQQ_total = rowSums(across('TMQQ_1':'TMQQ_11')),
                              PTCI_total = rowSums(across('PTCI_1':'PTCI_33')),
                              PTCI_cogSelf_total = rowSums(across(c('PTCI_2','PTCI_3','PTCI_4','PTCI_5','PTCI_6','PTCI_9','PTCI_12','PTCI_13',
                                                          'PTCI_15','PTCI_16','PTCI_19','PTCI_20','PTCI_23','PTCI_24','PTCI_25','PTCI_27',
                                                          'PTCI_28','PTCI_29','PTCI_31','PTCI_32','PTCI_33')))/21,
                              PTCI_cogWorld_total = rowSums(across(c('PTCI_7','PTCI_8','PTCI_10','PTCI_11','PTCI_17','PTCI_22','PTCI_26')))/7,
                              PTCI_selfBlame_total = rowSums(across(c('PTCI_1','PTCI_14','PTCI_18','PTCI_21','PTCI_30')))/5,
                              MHC_SF_total = rowSums(across('MHC_SF_1':'MHC_SF_14'))) 


## ----Score ITQ - PTSD diagnosis-----------------------------------------------

combined <- combined |> mutate(Re_dx = if_else('ITQ_1_1' >= 2 | 'ITQ_1_2' >= 2, 1, 0)) |>
            mutate(Av_dx = if_else('ITQ_1_3' >= 2 | 'ITQ_1_4' >= 2, 1, 0)) |>
            mutate(Th_dx = if_else('ITQ_1_5' >= 2 | 'ITQ_1_6' >= 2, 1, 0)) |>
            mutate(PTSDFI = if_else('ITQ_2_1' >= 2 | 'ITQ_2_2' >= 2 | 'ITQ_2_3' >= 2, 1, 0)) |>
            mutate(PTSD = if_else(Re_dx == 1 & Av_dx == 1 & Th_dx == 1 & PTSDFI == 1, 1, 0))

combined <- combined |> mutate(AD_dx = if_else('ITQ_3_1' >= 2 | 'ITQ_3_2' >= 2, 1, 0)) |>
            mutate(NSC_dx = if_else('ITQ_3_3' >= 2 | 'ITQ_3_4' >= 2, 1, 0)) |>
            mutate(DR_dx = if_else('ITQ_3_5' >= 2 | 'ITQ_3_6' >= 2, 1, 0)) |>
            mutate(DSOFI = if_else('ITQ_4_1' >= 2 | 'ITQ_4_2' >= 2 | 'ITQ_4_3' >= 2, 1, 0)) |>
            mutate(DSO = if_else(AD_dx == 1 & NSC_dx == 1 & DR_dx == 1 & DSOFI == 1, 1, 0)) |>
            mutate(CPTSD_dx = if_else(PTSD == 1 & DSO == 1, 1, 0)) |>
            mutate(PTSD_dx = if_else(PTSD == 1 & DSO == 0, 1, 0))


## ----Questionnaire descriptive stats------------------------------------------

full_d <- combined |> dplyr::filter(n() == 2, .by = ID)

d_wide <- full_d |> pivot_wider(
            id_cols = ID,
            names_from = time,
            values_from = c(
              vig_activity, 
              mod_activity, 
              walk,
              DASS_total,
              DASS_dep_total,
              DASS_anx_total,
              DASS_stress_total,
              ITQ_PTSD_total, 
              ITQ_PTSD_Re_total, 
              ITQ_PTSD_Av_total, 
              ITQ_PTSD_Th_total, 
              ITQ_DSO_total, 
              ITQ_DSO_AD_total, 
              ITQ_DSO_NSC_total, 
              ITQ_DSO_DR_total, 
              TMQQ_total, 
              PTCI_total, 
              PTCI_cogSelf_total, 
              PTCI_cogWorld_total, 
              PTCI_selfBlame_total, 
              MHC_SF_total)
          )

# Get all Pre and Post variable names
Pre_Post_vars <- grep("_Pre$|_Post$", names(d_wide), value = TRUE)

d_long <- d_wide |>
  dplyr::select(ID, all_of(Pre_Post_vars)) |>
  tidyr::pivot_longer(
    cols = -ID,
    names_to = c("measure", "time"),
    names_pattern = "^(.*)_(Pre|Post)$",
    values_to = "value"
  )

desc_stats <- d_long |>
  group_by(measure, time) |>
  summarise(
    n = sum(!is.na(value)),
    mean = mean(value, na.rm = TRUE),
    sd = sd(value, na.rm = TRUE),
    median = median(value, na.rm = TRUE),
    min = min(value, na.rm = TRUE),
    max = max(value, na.rm = TRUE),
    .groups = "drop"
  )


print(desc_stats)
#write_csv(desc_stats, "desc_stats.csv")

# Number of participants whose symptoms improved from pre to post

total_scores1 <- d_long[d_long$measure %in% c(
              'DASS_total',
              'DASS_dep_total',
              'DASS_anx_total',
              'DASS_stress_total',
              'ITQ_PTSD_total', 
              'ITQ_PTSD_Re_total', 
              'ITQ_PTSD_Av_total', 
              'ITQ_PTSD_Th_total', 
              'ITQ_DSO_total', 
              'ITQ_DSO_AD_total', 
              'ITQ_DSO_NSC_total', 
              'ITQ_DSO_DR_total', 
              'TMQQ_total', 
              'PTCI_total', 
              'PTCI_cogSelf_total', 
              'PTCI_cogWorld_total', 
              'PTCI_selfBlame_total'),]

summary_table <- total_scores1 |>
  tidyr::pivot_wider(names_from = time, values_from = value) |>
  dplyr::mutate(
    has_both = !is.na(Pre) & !is.na(Post),
    improved = has_both & (Post < Pre)
  ) |>
  dplyr::group_by(measure) |>
  dplyr::summarise(
    n_total = dplyr::n(),                    
    n_with_both = sum(has_both),            
    n_improved = sum(improved),             
    percent_improved = dplyr::if_else(
      n_with_both > 0,
      round(100 * n_improved / n_with_both, 1),
      NA_real_
    ),
    .groups = "drop"
  )
write_csv(summary_table, "symptom_improve_1.csv")

total_scores2 <- d_long[d_long$measure %in% c('vig_activity', 
              'mod_activity', 
              'walk',
              'MHC_SF_total'),]

summary_table2 <- total_scores2 |>
  tidyr::pivot_wider(names_from = time, values_from = value) |>
  dplyr::mutate(
    has_both = !is.na(Pre) & !is.na(Post),
    improved = has_both & (Post > Pre)
  ) |>
  dplyr::group_by(measure) |>
  dplyr::summarise(
    n_total = dplyr::n(),                    
    n_with_both = sum(has_both),            
    n_improved = sum(improved),             
    percent_improved = dplyr::if_else(
      n_with_both > 0,
      round(100 * n_improved / n_with_both, 1),
      NA_real_
    ),
    .groups = "drop"
  )
write_csv(summary_table2, "symptom_improve_2.csv")


## ----Data analysis, message = FALSE-------------------------------------------


all_vars <- gsub("_Pre|_Post", "", grep("_Pre|_Post", names(d_wide), value = TRUE))
unique_vars <- unique(all_vars)

ttest_results <- lapply(unique_vars, function(var) {
  t.test(d_wide[[paste0(var, "_Post")]], d_wide[[paste0(var, "_Pre")]], paired = TRUE)
})

names(ttest_results) <- unique_vars
ttest_results

cohensd_results <- lapply(unique_vars, function(var) {
  effectsize::cohens_d(d_wide[[paste0(var, "_Post")]], d_wide[[paste0(var, "_Pre")]], pooled_sd = F, paired = TRUE)
})

names(cohensd_results) <- unique_vars
cohensd_results


## ----PTSD dx descriptive stats and analysis-----------------------------------

ptsd_wide <- full_d |> pivot_wider(
            id_cols = ID,
            names_from = time,
            values_from = c(
              PTSD_dx,
              CPTSD_dx))
write_csv(ptsd_wide, 'ptsd_dx.csv')              
              
# PTSD diagnosis descriptive statistics
ptsd_desc <- full_d %>%
  filter(!is.na(PTSD_dx)) %>%
  group_by(time) %>%
  summarise(
    n = n(),
    n_ptsd = sum(PTSD_dx),
    percent_ptsd = round(100 * n_ptsd / n, 1)
  )

print("PTSD diagnosis counts and percentages:")
print(ptsd_desc)

# CPTSD diagnosis descriptive statistics
cptsd_desc <- full_d %>%
  filter(!is.na(CPTSD_dx)) %>%
  group_by(time) %>%
  summarise(
    n = n(),
    n_cptsd = sum(CPTSD_dx),
    percent_cptsd = round(100 * n_cptsd / n, 1)
  )

print("CPTSD diagnosis counts and percentages:")
print(cptsd_desc)

full_d$time <- factor(full_d$time, levels = c("Pre", "Post"))


df_long <- full_d %>%
  dplyr::select(ID, time, PTSD_dx, CPTSD_dx) %>%
  mutate(
    diagnosis = case_when(
      CPTSD_dx == 1 ~ "CPTSD",
      PTSD_dx == 1 ~ "PTSD",
      TRUE ~ "No diagnosis"
    )
  ) %>%
  mutate(diagnosis = factor(diagnosis,
                            levels = c("No diagnosis", "PTSD", "CPTSD")))

ggplot(df_long, aes(x = time, fill = diagnosis)) +
  geom_bar(position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_manual(values = c("orange", "gold", "khaki1")) + 
  labs(x = "Time", y = "Percentage of participants", fill = "Diagnosis") +
  theme_minimal()



## ----Graphs-------------------------------------------------------------------


# Main plots

DASS_plot <- ggplot(data = full_d, aes(x= time, y= DASS_total, fill = time))+
  stat_summary(geom = "bar", fun = mean, position = "dodge", show.legend = F) + 
  stat_summary(geom = "errorbar", fun.data = mean_se, position = "dodge", width = 0.3)+
  scale_fill_manual(values = c("gold", "khaki1")) + 
  theme_classic() +
  theme(plot.title = element_text(size = 12)) +
  expand_limits(y=0) +
  ggtitle("Depression, Anxiety, Stress") +
  labs(x="Time Point", y="Total Score")


ITQ_PTSD_plot <- ggplot(data = full_d, aes(x= time, y= ITQ_PTSD_total, fill = time))+
  stat_summary(geom = "bar", fun = mean, position = "dodge", show.legend = F) + 
  stat_summary(geom = "errorbar", fun.data = mean_se, position = "dodge", width = 0.3)+
  scale_fill_manual(values = c("gold", "khaki1")) + 
  theme_classic() +
  theme(plot.title = element_text(size = 12)) +
  expand_limits(y=0) +
  ggtitle("PTSD symptoms") +
  labs(x="Time Point", y="Total Score")


ITQ_DSO_plot <- ggplot(data = full_d, aes(x= time, y= ITQ_DSO_total, fill = time))+
  stat_summary(geom = "bar", fun = mean, position = "dodge", show.legend = F) + 
  stat_summary(geom = "errorbar", fun.data = mean_se, position = "dodge", width = 0.3)+
  scale_fill_manual(values = c("gold", "khaki1")) + 
  theme_classic() +
  theme(plot.title = element_text(size = 12)) +
  expand_limits(y=0) +
  ggtitle("Disturbances in Self Organization") +
  labs(x="Time Point", y="Total Score")


TMQQ_plot <- ggplot(data = full_d, aes(x= time, y= TMQQ_total, fill = time))+
  stat_summary(geom = "bar", fun = mean, position = "dodge", show.legend = F) + 
  stat_summary(geom = "errorbar", fun.data = mean_se, position = "dodge", width = 0.3)+
  scale_fill_manual(values = c("gold", "khaki1")) + 
  theme_classic() +
  theme(plot.title = element_text(size = 12)) +
  expand_limits(y=0) +
  ggtitle("Trauma Memory Quality") +
  labs(x="Time Point", y="Total Score")


PTCI_plot <- ggplot(data = full_d, aes(x= time, y= PTCI_total, fill = time))+
  stat_summary(geom = "bar", fun = mean, position = "dodge", show.legend = F) + 
  stat_summary(geom = "errorbar", fun.data = mean_se, position = "dodge", width = 0.3)+
  scale_fill_manual(values = c("gold", "khaki1")) + 
  theme_classic() +
  theme(plot.title = element_text(size = 12)) +
  expand_limits(y=0) +
  ggtitle("Post Traumatic Cognitions") +
  labs(x="Time Point", y="Total Score")


sMHC_plot <- ggplot(data = full_d, aes(x= time, y= MHC_SF_total, fill = time))+
  stat_summary(geom = "bar", fun = mean, position = "dodge", show.legend = F) + 
  stat_summary(geom = "errorbar", fun.data = mean_se, position = "dodge", width = 0.3)+
  scale_fill_manual(values = c("gold", "khaki1")) + 
  theme_classic() +
  theme(plot.title = element_text(size = 12)) +
  expand_limits(y=0) +
  ggtitle("Wellbeing") +
  labs(x="Time Point", y="Total Score")


main_plot <-
  ggarrange(DASS_plot, ITQ_PTSD_plot, ITQ_DSO_plot, TMQQ_plot, PTCI_plot, sMHC_plot,
         labels = c("A", "B", "C", "D", "E", "F"),
         ncol = 3, nrow = 2)
main_plot

PTSD_plot <- 
  ggarrange(ITQ_PTSD_plot, ITQ_DSO_plot,
         labels = c("A", "B"),
         ncol = 2, nrow = 1)
PTSD_plot

mech_plot <-
    ggarrange(TMQQ_plot, PTCI_plot,
         labels = c("A", "B"),
         ncol = 2, nrow = 1)
mech_plot

otherSymp_plot <-
      ggarrange(DASS_plot, sMHC_plot,
         labels = c("A", "B"),
         ncol = 2, nrow = 1)
otherSymp_plot

# DASS Subscales

DASS_dep_plot <- ggplot(data = full_d, aes(x= time, y= DASS_dep_total, fill = time))+
  stat_summary(geom = "bar", fun = mean, position = "dodge", show.legend = F) + 
  stat_summary(geom = "errorbar", fun.data = mean_se, position = "dodge", width = 0.3)+
  scale_fill_manual(values = c("gold", "khaki1")) + 
  theme_classic() +
  theme(plot.title = element_text(size = 12)) +
  expand_limits(y=0) +
  ggtitle("Depression") +
  labs(x="Time Point", y="Total Score")

DASS_anx_plot <- ggplot(data = full_d, aes(x= time, y= DASS_anx_total, fill = time))+
  stat_summary(geom = "bar", fun = mean, position = "dodge", show.legend = F) + 
  stat_summary(geom = "errorbar", fun.data = mean_se, position = "dodge", width = 0.3)+
  scale_fill_manual(values = c("gold", "khaki1")) + 
  theme_classic() +
  theme(plot.title = element_text(size = 12)) +
  expand_limits(y=0) +
  ggtitle("Anxiety") +
  labs(x="Time Point", y="Total Score")

DASS_stress_plot <- ggplot(data = full_d, aes(x= time, y= DASS_stress_total, fill = time))+
  stat_summary(geom = "bar", fun = mean, position = "dodge", show.legend = F) + 
  stat_summary(geom = "errorbar", fun.data = mean_se, position = "dodge", width = 0.3)+
  scale_fill_manual(values = c("gold", "khaki1")) + 
  theme_classic() +
  theme(plot.title = element_text(size = 12)) +
  expand_limits(y=0) +
  ggtitle("Stress") +
  labs(x="Time Point", y="Total Score")

DASS_sub_plots <-
  ggarrange(DASS_dep_plot, DASS_anx_plot, DASS_stress_plot, 
         labels = c("A", "B", "C"),
         ncol = 3, nrow = 1)
DASS_sub_plots

# ITQ PTSD sub plots

ITQ_PTSD_Re_plot <- ggplot(data = full_d, aes(x= time, y= ITQ_PTSD_Re_total, fill = time))+
  stat_summary(geom = "bar", fun = mean, position = "dodge", show.legend = F) + 
  stat_summary(geom = "errorbar", fun.data = mean_se, position = "dodge", width = 0.3)+
  scale_fill_manual(values = c("gold", "khaki1")) + 
  theme_classic() +
  theme(plot.title = element_text(size = 12)) +
  expand_limits(y=0) +
  ggtitle("Re-experiencing") +
  labs(x="Time Point", y="Total Score")


ITQ_PTSD_Av_plot <- ggplot(data = full_d, aes(x= time, y= ITQ_PTSD_Av_total, fill = time))+
  stat_summary(geom = "bar", fun = mean, position = "dodge", show.legend = F) + 
  stat_summary(geom = "errorbar", fun.data = mean_se, position = "dodge", width = 0.3)+
  scale_fill_manual(values = c("gold", "khaki1")) + 
  theme_classic() +
  theme(plot.title = element_text(size = 12)) +
  expand_limits(y=0) +
  ggtitle("Avoidance") +
  labs(x="Time Point", y="Total Score")


ITQ_PTSD_Th_plot <- ggplot(data = full_d, aes(x= time, y= ITQ_PTSD_Th_total, fill = time))+
  stat_summary(geom = "bar", fun = mean, position = "dodge", show.legend = F) + 
  stat_summary(geom = "errorbar", fun.data = mean_se, position = "dodge", width = 0.3)+
  scale_fill_manual(values = c("gold", "khaki1")) + 
  theme_classic() +
  theme(plot.title = element_text(size = 12)) +
  expand_limits(y=0) +
  ggtitle("Sense of Current Threat") +
  labs(x="Time Point", y="Total Score")


ITQ_PTSD_sub_plots <-
  ggarrange(ITQ_PTSD_Re_plot, ITQ_PTSD_Av_plot, ITQ_PTSD_Th_plot, 
         labels = c("A", "B", "C"),
         ncol = 3, nrow = 1)
ITQ_PTSD_sub_plots

# ITQ DSO sub plots

ITQ_DSO_AD_plot <- ggplot(data = full_d, aes(x= time, y= ITQ_DSO_AD_total, fill = time))+
  stat_summary(geom = "bar", fun = mean, position = "dodge", show.legend = F) + 
  stat_summary(geom = "errorbar", fun.data = mean_se, position = "dodge", width = 0.3)+
  scale_fill_manual(values = c("gold", "khaki1")) + 
  theme_classic() +
  theme(plot.title = element_text(size = 10)) +
  expand_limits(y=0) +
  ggtitle("Affective Dysregulation") +
  labs(x="Time Point", y="Total Score")


ITQ_DSO_NSC_plot <- ggplot(data = full_d, aes(x= time, y= ITQ_DSO_NSC_total, fill = time))+
  stat_summary(geom = "bar", fun = mean, position = "dodge", show.legend = F) + 
  stat_summary(geom = "errorbar", fun.data = mean_se, position = "dodge", width = 0.3)+
  scale_fill_manual(values = c("gold", "khaki1")) + 
  theme_classic() +
  theme(plot.title = element_text(size = 10)) +
  expand_limits(y=0) +
  ggtitle("Negative self-concept") +
  labs(x="Time Point", y="Total Score")


ITQ_DSO_DR_plot <- ggplot(data = full_d, aes(x= time, y= ITQ_DSO_DR_total, fill = time))+
  stat_summary(geom = "bar", fun = mean, position = "dodge", show.legend = F) + 
  stat_summary(geom = "errorbar", fun.data = mean_se, position = "dodge", width = 0.3)+
  scale_fill_manual(values = c("gold", "khaki1")) + 
  theme_classic() +
  theme(plot.title = element_text(size = 10)) +
  expand_limits(y=0) +
  ggtitle("Disturbances in Relationships") +
  labs(x="Time Point", y="Total Score")


ITQ_DSO_sub_plots <-
  ggarrange(ITQ_DSO_AD_plot, ITQ_DSO_NSC_plot, ITQ_DSO_DR_plot, 
         labels = c("A", "B", "C"),
         ncol = 3, nrow = 1)
ITQ_DSO_sub_plots

# PTCI sub plots

PTCI_cogSelf_plot <- ggplot(data = full_d, aes(x= time, y= PTCI_cogSelf_total, fill = time))+
  stat_summary(geom = "bar", fun = mean, position = "dodge", show.legend = F) + 
  stat_summary(geom = "errorbar", fun.data = mean_se, position = "dodge", width = 0.3)+
  scale_fill_manual(values = c("gold", "khaki1")) + 
  theme_classic() +
  theme(plot.title = element_text(size = 9)) +
  expand_limits(y=0) +
  ggtitle("Negative Cognitions About Self") +
  labs(x="Time Point", y="Total Score")


PTCI_cogWorld_plot <- ggplot(data = full_d, aes(x= time, y= PTCI_cogWorld_total, fill = time))+
  stat_summary(geom = "bar", fun = mean, position = "dodge", show.legend = F) + 
  stat_summary(geom = "errorbar", fun.data = mean_se, position = "dodge", width = 0.3)+
  scale_fill_manual(values = c("gold", "khaki1")) + 
  theme_classic() +
  theme(plot.title = element_text(size = 9)) +
  expand_limits(y=0) +
  ggtitle("Negative Cognitions About World") +
  labs(x="Time Point", y="Total Score")


PTCI_selfBlame_plot <- ggplot(data = full_d, aes(x= time, y= PTCI_selfBlame_total, fill = time))+
  stat_summary(geom = "bar", fun = mean, position = "dodge", show.legend = F) + 
  stat_summary(geom = "errorbar", fun.data = mean_se, position = "dodge", width = 0.3)+
  scale_fill_manual(values = c("gold", "khaki1")) + 
  theme_classic() +
  theme(plot.title = element_text(size = 10)) +
  expand_limits(y=0) +
  ggtitle("Self-blame") +
  labs(x="Time Point", y="Total Score")


PTCI_sub_plots <-
  ggarrange(PTCI_cogSelf_plot, PTCI_cogWorld_plot, PTCI_selfBlame_plot, 
         labels = c("A", "B", "C"),
         ncol = 3, nrow = 1)
PTCI_sub_plots

# Exercise plots

vig_PE_plot <- ggplot(data = full_d, aes(x= time, y= vig_activity, fill = time))+
  stat_summary(geom = "bar", fun = mean, position = "dodge", show.legend = F) + 
  stat_summary(geom = "errorbar", fun.data = mean_se, position = "dodge", width = 0.3)+
  scale_fill_manual(values = c("gold", "khaki1")) + 
  theme_classic() +
  theme(plot.title = element_text(size = 9)) +
  expand_limits(y=0) +
  ggtitle("Vigorous Physical Exercise") +
  labs(x="Time Point", y="Total Score")


mod_PE_plot <- ggplot(data = full_d, aes(x= time, y= mod_activity, fill = time))+
  stat_summary(geom = "bar", fun = mean, position = "dodge", show.legend = F) + 
  stat_summary(geom = "errorbar", fun.data = mean_se, position = "dodge", width = 0.3)+
  scale_fill_manual(values = c("gold", "khaki1")) + 
  theme_classic() +
  theme(plot.title = element_text(size = 9)) +
  expand_limits(y=0) +
  ggtitle("Moderate Physical Exercise") +
  labs(x="Time Point", y="Total Score")


walk_plot <- ggplot(data = full_d, aes(x= time, y= walk, fill = time))+
  stat_summary(geom = "bar", fun = mean, position = "dodge", show.legend = F) + 
  stat_summary(geom = "errorbar", fun.data = mean_se, position = "dodge", width = 0.3)+
  scale_fill_manual(values = c("gold", "khaki1")) + 
  theme_classic() +
  theme(plot.title = element_text(size = 10)) +
  expand_limits(y=0) +
  ggtitle("Walking") +
  labs(x="Time Point", y="Total Score")


exercise_plots <-
  ggarrange(vig_PE_plot, mod_PE_plot, walk_plot, 
         labels = c("A", "B", "C"),
         ncol = 3, nrow = 1)
exercise_plots

# ggsave("PTSD_dx_plot.png", plot = PTSD_plot, device='png', dpi=700)



## ----Line plots---------------------------------------------------------------

ggplot(full_d, aes(x = time, y = DASS_total, group = ID)) +
  geom_line(alpha = 0.4) +
  geom_point(size = 2) +
  theme_classic() +
  theme(plot.title = element_text(size = 10)) +
  expand_limits(y=0) +
  ggtitle("Depression, Anxiety, Stress") +
  labs(x="Time Point", y="Total Score") +
  scale_y_continuous(
    breaks = seq(0, 50, by = 5)
  )

cutoffs_DASS <- c(9, 13, 20, 27)
severity_labels_DASS <- data.frame(
  y = c(4.5, 11.5, 17, 24, 30),
  label = c(
    "Minimal",
    "Mild",
    "Moderate",
    "Severe",
    "Very severe"
  )
)

ggplot(full_d, aes(x = time, y = DASS_dep_total, group = ID)) +
  geom_line(alpha = 0.4) +
  geom_point(size = 2) +
  theme_classic() +
  theme(plot.title = element_text(size = 10)) +
  expand_limits(y=0) +
  ggtitle("Depression") +
  labs(x="Time Point", y="Total Score")  +
  scale_y_continuous(
    breaks = seq(0, 30, by = 5)
  ) +
  geom_hline(
    yintercept = cutoffs_DASS,
    linetype = "dashed",
    colour = "grey40"
  ) +
  geom_text(
    data = severity_labels_DASS,
    aes(x = 2.3, y = y, label = label),
    inherit.aes = FALSE,
    hjust = 0,
    size = 3
  ) +
  coord_cartesian(xlim = c(1, 2.2)) 

cutoffs_DASS_anx <- c(7, 9, 14, 19)
severity_labels_DASS_anx <- data.frame(
  y = c(3.5, 8.5, 12, 17, 22),
  label = c(
    "Minimal",
    "Mild",
    "Moderate",
    "Severe",
    "Very severe"
  )
)

ggplot(full_d, aes(x = time, y = DASS_anx_total, group = ID)) +
  geom_line(alpha = 0.4) +
  geom_point(size = 2) +
  theme_classic() +
  theme(plot.title = element_text(size = 10)) +
  expand_limits(y=0) +
  ggtitle("Anxiety") +
  labs(x="Time Point", y="Total Score")  +
  scale_y_continuous(
    breaks = seq(0, 30, by = 5)
  ) +
  geom_hline(
    yintercept = cutoffs_DASS_anx,
    linetype = "dashed",
    colour = "grey40"
  ) +
  geom_text(
    data = severity_labels_DASS_anx,
    aes(x = 2.3, y = y, label = label),
    inherit.aes = FALSE,
    hjust = 0,
    size = 3
  ) +
  coord_cartesian(xlim = c(1, 2.2)) 


cutoffs_DASS_str <- c(14, 18, 25, 33)
severity_labels_DASS_str <- data.frame(
  y = c(7, 16.5, 22, 29.5, 36),
  label = c(
    "Minimal",
    "Mild",
    "Moderate",
    "Severe",
    "Very severe"
  )
)

ggplot(full_d, aes(x = time, y = DASS_stress_total, group = ID)) +
  geom_line(alpha = 0.4) +
  geom_point(size = 2) +
  theme_classic() +
  theme(plot.title = element_text(size = 10)) +
  expand_limits(y=0) +
  ggtitle("Stress") +
  labs(x="Time Point", y="Total Score")  +
  scale_y_continuous(
    breaks = seq(0, 30, by = 5)
  ) +
  geom_hline(
    yintercept = cutoffs_DASS_str,
    linetype = "dashed",
    colour = "grey40"
  ) +
  geom_text(
    data = severity_labels_DASS_str,
    aes(x = 2.3, y = y, label = label),
    inherit.aes = FALSE,
    hjust = 0,
    size = 3
  ) +
  coord_cartesian(xlim = c(1, 2.2)) 

cutoffs <- c(3, 6, 10, 16, 24)
severity_labels <- data.frame(
  y = c(1.5, 5, 8.5, 13.5, 20.5),
  label = c(
    "Minimal",
    "Mild",
    "Moderate",
    "Severe",
    "Very severe"
  )
)


ggplot(full_d, aes(x = time, y = ITQ_PTSD_total, group = ID)) +
  geom_line(alpha = 0.4) +
  geom_point(size = 2) +
  theme_classic() +
  theme(plot.title = element_text(size = 10)) +
  expand_limits(y=0) +
  ggtitle("PTSD symptoms") +
  labs(x="Time Point", y="Total Score") +
  geom_hline(
    yintercept = cutoffs,
    linetype = "dashed",
    colour = "grey40"
  ) +
  geom_text(
    data = severity_labels,
    aes(x = 2.3, y = y, label = label),
    inherit.aes = FALSE,
    hjust = 0,
    size = 3
  ) +
  coord_cartesian(xlim = c(1, 2.2)) 
  


ggplot(full_d, aes(x = time, y = ITQ_DSO_total, group = ID)) +
  geom_line(alpha = 0.4) +
  geom_point(size = 2) +
  theme_classic() +
  theme(plot.title = element_text(size = 10)) +
  expand_limits(y=0) +
  ggtitle("Disturbances in Self Organization") +
  labs(x="Time Point", y="Total Score") +
    geom_hline(
    yintercept = cutoffs,
    linetype = "dashed",
    colour = "grey40"
  ) +
  geom_text(
    data = severity_labels,
    aes(x = 2.3, y = y, label = label),
    inherit.aes = FALSE,
    hjust = 0,
    size = 3
  ) 



