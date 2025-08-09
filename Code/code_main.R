library(nflfastR)
library(tidyverse)

#Extraction of Temp and Humidity
library(stringr)

#Building ROC curve
#install.packages("pROC")
library(pROC)

#Spline regression of yardline 
#install.packages("splines")
library(splines)

#Confusion Matrix
#install.packages("caret")
library(caret)

library(ggrepel)  

dir_mother <- "C:\\Users\\Default.DESKTOP-VSG6L5Q\\OneDrive\\Documents\\nfl_punt_research"
#dir_mother <- "C:/Users/yamd/OneDrive - Baltimore Ravens/Important Ravens/Mentorship Materials/Gabriel McMahon/Models/"
setwd(dir_mother)



#Load in all play-by-play data and results from 2016 to 2023.
df_all <- tibble()
for(i in 2016:2023){
  print(i)
  df <- load_pbp(i)
  df_all <- df_all %>% 
    bind_rows(df)
}

df_punts <- df_all %>% 
  filter(play_type == 'punt') %>% 
  select(play_id, game_id, 
         home_team, away_team,
         posteam,
         punter_player_id,
         punter_player_name,
         week,
         season,
         season_type,
         game_date,
         qtr,
         time,
         game_seconds_remaining,
         half_seconds_remaining,
         down,
         ydstogo,
         yardline_100,
         wp,
         kick_distance,
         return_yards,
         touchback,
         penalty,
         penalty_type,
         penalty_yards,
         contains("punt"),
         home_score,
         away_score,
         ep,
         epa,
         roof,
         surface,
         weather,
         temp,
         wind,
         game_stadium,
         roof)
#Added weather and wp, wp will be incorporated soon


#Calculating catch yardline + Adjusting temperature, wind, and penalty yards
df_punts <- df_punts |> 
  mutate(catch_pos = yardline_100 - kick_distance) |> 
  mutate(
    temp = as.numeric(str_extract(weather, "\\d+(?=° F)")),
    humid = as.numeric(str_extract(weather, "\\d+(?=%, Wind)"))
  ) |> 
  mutate(temp = case_when(
    roof %in% c('closed', 'dome') ~ 70,  # Domed stadiums average about 70 degrees
    TRUE ~ temp         
  )) |> 
  mutate(humid = case_when(
    roof %in% c('closed', 'dome') ~ 45,  # Domed stadiums average about 45% humidity (Rough estimate)
    TRUE ~ humid         
  )) |> 
  #used to fix edge cases, should find better way to update missing values later ------------>
  mutate(humid = ifelse(is.na(humid), 45, humid)) |> 
  mutate(temp = ifelse(is.na(temp), 70, temp)) |> 
  mutate(penalty_yards = ifelse(is.na(penalty_yards), 0, penalty_yards)) |> 
  mutate(in_tb = if_else(catch_pos == 0 | touchback == 1 | catch_pos == 20, 1, 0))|> 
  mutate(in_10 = if_else(catch_pos <= 10 & touchback == 0, 1, 0))|> 
  mutate(in_20 = if_else(catch_pos <= 19 & touchback == 0, 1, 0))|> 
  mutate(in_30 = if_else(catch_pos <= 30, 1, 0))|> 
  mutate(in_40 = if_else(catch_pos <= 40, 1, 0))



df_punts <- df_punts |> 
  mutate(
    is_grass = if_else(surface == "grass", 1, 0),
    is_open = if_else(roof %in% c("open", "outdoors"), 1, 0),
    point_diff = if_else(posteam == home_team, home_score - away_score, away_score - home_score),
    total_points = home_score + away_score
  )



#Shows slight issue with opening and closing roofs, strangely does not always occur, could manually set it to 70 degrees
stadium <- df_punts |> 
  filter(is.na(temp) & roof == 'open') 

#No more unexpectedly missing temp values
missing_temp_values <- df_punts |> 
  filter(is.na(temp) & roof == "outdoors") 

#Need to spend more time seeing how these affect ball position
penalties <- df_punts |> 
  count(penalty_type)


#Tests if any occurence of missing returner when not downed, out of bounds, or penalized
df_punts |> 
  filter(is.na(punt_returner_player_name) & punt_out_of_bounds == 0 & punt_downed == 0 & is.na(penalty))



#Training and Testing Split (2016 - 2021, 2022 - 2023)
# 75% Training and 25% Testing
df_punts_train <- df_punts |> 
  filter(season >= 2016 & season < 2022)


df_punts_test <- df_punts |> 
  filter(season >= 2022)












setwd(paste0(dir_mother))
getwd()

# Define outcome variables
outcome_vars <- c("in_tb", "in_10", "in_20", "in_30", "in_40")

# Loop through outcome variables
all_preds <- tibble()
for (i in outcome_vars) {
  print(i)
  # Define predictors
  df_punts_train_predictors <- df_punts_train |> 
    select(yardline_100, week, season, season_type, qtr, game_seconds_remaining, ep, temp, humid, point_diff, total_points, wp, ydstogo)
  
  # Set outcome variable
  df_punts_train_predictors$outcome <- df_punts_train[[i]]
  
  # Fit logistic regression model with interaction term
  step_model <- glm(outcome ~ ns(temp, df = 1) + ns(temp, df = 1) *  ns(yardline_100, df = 2) + ns(yardline_100, df = 2), 
                    data = df_punts_train_predictors, 
                    family = binomial)
  
  
  # Save the final model
  save(step_model, file = paste0(i, "_final_model.RData"))

  
  
  # Variable effects plot
  df_hyp <- crossing(
    temp = c(10, 30, 45, 70),
    yardline_100 = min(df_punts_train_predictors$yardline_100):max(df_punts_train_predictors$yardline_100)
  )
  df_hyp$predicted <- predict(step_model, newdata = df_hyp, type = "response")
  
  var_effect_plot <- ggplot(df_hyp, aes(x = yardline_100, y = predicted, color = factor(temp), group = factor(temp))) +
    geom_line(size = 1) +
    labs(title = paste("Predicted Probability of", i),
         x = "Field Position (Yardline_100)",
         y = "Predicted Probability",
         color = "Temperature (°F)") +
    theme_minimal()
  
  ggsave(paste0(dir_mother, "/Figures/", i, "_variable_effects.png"), plot = var_effect_plot, width = 8, height = 6, dpi = 250)
  
  print(var_effect_plot)
  
  
  
  
  
  
  
  
  
  
  
  ## ---- Predictions ----
  df_punts_train[[paste0(i, "_pred_train")]] <- predict(step_model, newdata = df_punts_train, type = "response")
  df_punts_test[[paste0(i, "_pred_test")]] <- predict(step_model, newdata = df_punts_test, type = "response")
  
  # Save predictions
  saveRDS(df_punts_train, file = paste0(i, "_train_predictions.rds"))
  saveRDS(df_punts_test, file = paste0(i, "_test_predictions.rds"))
  
  ## ---- ROC Curve ----
  step_model_roc_curve <- roc(df_punts_test[[i]], df_punts_test[[paste0(i, "_pred_test")]])
  auc_value <- auc(step_model_roc_curve)
  
  roc_plot <- ggplot() +
    geom_line(aes(x = 1 - step_model_roc_curve$specificities, y = step_model_roc_curve$sensitivities), color = "blue") +
    geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "red") +
    labs(title = paste0("ROC Curve for ", i, " (AUC = ", round(auc_value, 3), ")"),
         x = "1 - Specificity", 
         y = "Sensitivity") +
    theme_minimal()
  
  ggsave(paste0(dir_mother, "/figures/", i, "_roc.png"), plot = roc_plot, width = 8, height = 6, units = "in", dpi = 250)
  
  ## ---- Calibration Curve ----
  df_punts_test$bin <- cut(df_punts_test[[paste0(i, "_pred_test")]], breaks = seq(0, 1, 0.05), include.lowest = TRUE)
  calib_curve <- df_punts_test %>%
    mutate(bin = cut(!!sym(paste0(i, "_pred_test")), 20)) %>% 
    group_by(bin) %>%
    summarize(mean_pred = mean(as.numeric(!!sym(paste0(i, "_pred_test")))), 
              actual = mean(as.numeric(as.character(!!sym(i)))),
              n =n()) 
  
  calib_plot <- ggplot(calib_curve, aes(x = mean_pred, y = actual)) +
    #geom_line(color = "blue") +
    geom_point(color = "blue", aes(size = n)) +
    geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "red") +
    labs(title = paste0("Calibration Curve for ", i),
         x = "Predicted Probability", 
         y = "Observed Frequency") +
    theme_minimal()
  #calib_plot
  
  ggsave(paste0(dir_mother, "/figures/", i, "_calibration.png"), plot = calib_plot, width = 8, height = 6, units = "in", dpi = 250)
  
  ## ---- Confusion Matrix ----
  df_punts_test$pred_class <- ifelse(df_punts_test[[paste0(i, "_pred_test")]] > 0.5, "1", "0")
  df_punts_test$pred_class <- factor(df_punts_test$pred_class, levels = c("0", "1"))
  
  df_punts_test$outcome <- factor(df_punts_test[[i]], levels = c(0, 1))
  
  conf_matrix <- confusionMatrix(df_punts_test$pred_class, df_punts_test$outcome)
  
  # Print model results
  print(conf_matrix)
  print(i)
  print(summary(step_model))
  
  ## Bind Results to data frame...
  all_preds <- all_preds %>% 
    bind_rows(df_punts_test %>% select(play_id, game_id, 
                                       predicted = !!sym(paste0(i, "_pred_test"))) %>% 
                bind_rows(df_punts_train %>% select(play_id, game_id, 
                                                    predicted = !!sym(paste0(i, "_pred_train")))) %>% 
                mutate(outcome = i))
}

## View sample outcomes...
all_preds %>% filter(play_id == 172, game_id == '2022_01_BAL_NYJ')

## Define the probability within each bucket...
## Define the minimum and maximum yard line in order to plot it...
all_preds_summarized <- all_preds %>% 
  mutate(outcome_sort = case_when(outcome == 'in_10' ~ 1,
                                  outcome == 'in_20' ~ 2,
                                  outcome == 'in_tb' ~ 3,
                                  outcome == 'in_30' ~ 4,
                                  outcome == 'in_40' ~5)) %>% 
  mutate(outcome_min = case_when(outcome == 'in_10' ~ 1,
                                 outcome == 'in_20' ~ 11,
                                 outcome == 'in_tb' ~ 20,
                                 outcome == 'in_30' ~ 21,
                                 outcome == 'in_40' ~31)) %>% 
  mutate(outcome_max = case_when(outcome == 'in_10' ~ 10,
                                 outcome == 'in_20' ~ 20,
                                 outcome == 'in_tb' ~ 21,
                                 outcome == 'in_30' ~ 30,
                                 outcome == 'in_40' ~ 40)) %>% 
  group_by(play_id, game_id) %>% 
  arrange(outcome_sort) %>% 
  mutate(predicted = ifelse(outcome == 'in_tb', predicted + lag(predicted), predicted)) %>% 
  mutate(adjusted_prediction = ifelse(row_number() == 1, predicted, predicted - lag(predicted)))


## Define the probability the ball doesn't even reach the 40
all_preds_none <- all_preds_summarized %>% 
  filter(outcome == 'in_40') %>% 
  mutate(outcome = '41+') %>% 
  mutate(adjusted_prediction = 1-predicted) %>% 
  mutate(predicted = 1,
         outcome_sort = 6,
         outcome_min = 41,
         outcome_max = 100)

all_preds_summarized <- all_preds_summarized %>% 
  bind_rows(all_preds_none)

## Check to make sure they all sum to 1
all_preds_summarized %>% 
  group_by(play_id, game_id) %>% 
  summarise(sum = sum(adjusted_prediction)) %>% 
  filter(round(sum, 2) != 1)

## View a sample of punts, to review our model...
df_sample <- all_preds_summarized %>% 
  inner_join(all_preds_summarized %>% ungroup() %>% sample_n(1) %>% select(play_id, game_id)) %>% 
  left_join(df_punts %>% 
              select(play_id, game_id, punter_player_name, season,
                     yardline_100, temp, catch_pos, qtr, time)) %>% 
  mutate(title = paste(game_id, punter_player_name, yardline_100, "Caught at ", catch_pos, sep = "-"))

title_ex <- df_sample$title[1]

## Cumulative Probabilities...  
ggplot(df_sample, aes(x = outcome_min, y = predicted, xend = outcome_max, yend = predicted)) + 
  geom_segment() + 
  geom_point() + 
  geom_vline(aes(xintercept = catch_pos)) + 
  labs(title = title_ex)

## Point Estimates
ggplot(df_sample, aes(xmin = outcome_min, ymin = 0, xmax = outcome_max, ymax = adjusted_prediction)) + 
  geom_rect(color = "red") + 
  geom_vline(aes(xintercept = catch_pos)) + 
  labs(title = title_ex)

## Calculate the average EPA to create a final metric...
df_punt_ep <- df %>% 
  filter(down == 1) %>% 
  filter(ydstogo == 10) %>% 
  filter(half_seconds_remaining >= 120) %>% 
  filter(!is.na(ep)) %>% 
  filter(yardline_100 == 80) %>% 
  summarize(avg_ep = mean(ep),
            n = n()) %>% 
  mutate(yd_cat = 'in_tb') %>% 
  bind_rows(df %>% 
              filter(down == 1) %>% 
              filter(ydstogo == 10) %>% 
              filter(half_seconds_remaining >= 120) %>% 
              filter(!is.na(ep)) %>%  
              mutate(yd_cat = case_when(yardline_100 >= 90 ~ "in_10",
                                        yardline_100 < 90 & yardline_100 >= 80 ~ "in_20",
                                        yardline_100 < 80 & yardline_100 >= 70 ~ "in_30",
                                        yardline_100 < 70 & yardline_100 >= 60 ~ "in_40",
                                        yardline_100 < 60 ~ "41+")) %>% 
              filter(!is.na(yd_cat)) %>% 
              group_by(yd_cat) %>% 
              summarize(avg_ep = mean(ep),
                        n = n()))

all_expected_values <- all_preds_summarized %>% 
  left_join(df_punt_ep %>% select(outcome = yd_cat, avg_ep)) %>% 
  group_by(play_id, game_id) %>% 
  summarize(punt_ev = sum(adjusted_prediction*avg_ep))

## Join to our data...
df_punts_final <- df_punts |> 
  mutate(outcome = case_when(catch_pos == 0 | touchback == 1 ~ "in_tb",
                             catch_pos <= 10 & touchback == 0 ~ "in_10",
                             catch_pos > 10 & catch_pos <= 20 & touchback == 0 ~ "in_20",
                             catch_pos > 20 & catch_pos <= 30 ~ "in_30",
                             catch_pos > 30 & catch_pos <= 40 ~ "in_40",
                             catch_pos > 40 ~ "41+")) %>% 
  left_join(all_expected_values) %>% 
  left_join(df_punt_ep %>% select(outcome = yd_cat, outcome_ep = avg_ep))

df_punter_rankings <- df_punts_final %>% 
  group_by(punter_player_name,
           punter_player_id,
           season) %>% 
  summarize(total_epa = mean(outcome_ep - punt_ev),
            sd = sd(outcome_ep - punt_ev),
            n = n())



#Graphs__________________________________________________________________________________

df_punter_rankings %>% 
  filter(season == 2023) %>% 
  filter(n >= 30) %>% 
  ggplot(aes(fct_reorder(punter_player_name, -total_epa), total_epa)) + 
  geom_point() + 
  geom_errorbar(aes(ymin = total_epa + sd, ymax =  total_epa - sd)) + 
  coord_flip()

ggsave(paste0(dir_mother, "/figures/", "2023_rankings.png"), plot = df_punter_rankings, width = 8, height = 6, units = "in", dpi = 250)

df_punter_rankings %>%
  filter(season == 2023, n >= 30) %>%  
  ggplot(aes(x = fct_reorder(punter_player_name, -total_epa), y = total_epa)) + 
  geom_point(color = "red", size = 3) +  
  geom_errorbar(aes(ymin = total_epa - sd, ymax = total_epa + sd), width = 0.3, color = "purple") +  
  labs(
    title = "Total EPA by Punter (Min. 30 Punts) - 2023",
    x = "Total EPA",
    y = "Punter",
    caption = "Error bars show ±1 standard deviation"
  ) + 
  coord_flip() +  
  theme_minimal() +  
  theme(
    axis.text.x = element_text(size = 10),
    axis.text.y = element_text(size = 12),
    axis.title = element_text(size = 12, face = "bold"),
    plot.title = element_text(size = 14, face = "bold", hjust = 0.5)
  )



df_punter_rankings %>%
  filter(season == 2023, n >= 30) %>%
  mutate(avg_epa_per_punt = total_epa / n) %>%  # Calculate EPA per punt
  ggplot(aes(x = avg_epa_per_punt, y = sd)) +  
  geom_point(aes(color = total_epa), size = 3, alpha = 0.8) +  # Color by total EPA
  geom_smooth(method = "lm", se = FALSE, color = "black", linetype = "dashed") +  # Trend line
  geom_text_repel(aes(label = punter_player_name), size = 4, max.overlaps = 15) +  # Add names
  labs(
    title = "Punting Consistency vs. Performance (2023, Min. 30 Punts)",
    x = "Average EPA per Punt",
    y = "Standard Deviation of EPA",
    color = "Total EPA",
    caption = "Higher SD = More Boom-or-Bust Punting"
  ) +  
  theme_minimal(base_size = 14) +  
  theme(
    plot.title = element_text(size = 16, face = "bold", hjust = 0.5),
    legend.position = "right"
  ) +
  scale_color_gradient(low = "red", high = "blue")  # Red = Low EPA, Blue = High EPA





top_punters <- df_punter_rankings %>%
  group_by(punter_player_name) %>%
  summarise(total_epa_sum = sum(total_epa, na.rm = TRUE)) %>%
  slice_max(total_epa_sum, n = 10) %>%
  pull(punter_player_name)







# Select top 10 punters by average EPA per punt 
top_punters_avg <- df_punter_rankings %>%
  filter(n >= 30) %>%
  group_by(punter_player_name) %>%
  summarise(
    total_epa_sum = sum(total_epa, na.rm = TRUE),
    total_punts = sum(n, na.rm = TRUE),
    avg_epa = total_epa_sum / total_punts
  ) %>%
  filter(total_punts >= 150) %>%  # Set a minimum for fairness
  slice_max(avg_epa, n = 10) %>%
  pull(punter_player_name)

# Plot for punting over time
df_punter_rankings %>%
  filter(punter_player_name %in% top_punters_avg, season >= 2016, season <= 2023, n >= 30) %>%
  mutate(avg_epa_per_punt = total_epa / n) %>%
  ggplot(aes(x = season, y = avg_epa_per_punt, group = punter_player_name, color = punter_player_name)) +
  geom_line(alpha = 0.8, size = 1.2) +
  geom_point(size = 2) +
  geom_text_repel(
    data = . %>% filter(season == 2023),
    aes(label = punter_player_name),
    size = 3.5,
    max.overlaps = 15,
    hjust = -0.1,
    segment.size = 0.3
  ) +
  labs(
    title = "EPA per Punt Over Time (2016–2023)",
    subtitle = "Top 10 Punters by Career Average EPA per Punt (Min. 150 Punts Total)",
    x = "Season",
    y = "Average EPA per Punt",
    color = "Punter",
    caption = "EPA = Expected Points Added"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(size = 16, face = "bold", hjust = 0.5),
    legend.position = "bottom"
  )
