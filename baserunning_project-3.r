library(tidyverse)
library(baseballr)
library(sabRmetrics)
library(janitor)
remotes::install_version("xgboost", version = "1.6.0.1", repos = "https://cran.rstudio.com")

# this line that is commented out scrapes all the data we need
# data$event is the event data, data$pitch contains the ball landing locations we need
data <- sabRmetrics::download_statsapi(start_date = "2025-03-26", end_date = "2025-09-29")

# write_csv(data$event, "event_data.csv")
# write_csv(data$pitch, "pitch_data.csv")
pitch <- data$pitch

pitch_info <- pitch |> 
  filter(!is.na(hit_coord_x)) |> 
  select(game_id, event_index, contains("hit_coord"), contains("launch"))

player <- read_csv("player.csv")

sprint_speed <- scrape_savant_leaderboards(leaderboard = "sprint_speed", year = 2025)
running_splits <- scrape_savant_leaderboards(leaderboard = "running_splits_90_ft", year = 2025)
arm_strength <- scrape_savant_leaderboards(leaderboard = "arm_strength", year = 2025)

player <- player |> 
  mutate(name_full = ifelse(name_full == "Max Muncy" & name_nickname == "Funky Muncy",
                            "Maxwell Muncy", name_full))
fielder_start_pos <- read_csv("MLB Fielder Average Starting Positions 2025.csv") |> clean_names()
fielder_start_pos <- fielder_start_pos |> 
  mutate(player = ifelse(player == "Muncy, Max" & pa == 3356, "Muncy, Maxwell", player)) |> 
  group_by(player, pos) |> 
  summarise(total_pa = sum(pa), depth_ft = sum(depth_ft * pa) / total_pa,
            angle = sum(angle * pa) / total_pa) |> 
  ungroup()
fielder_start_pos <- fielder_start_pos |> 
  mutate(name_full = paste(str_split_i(player, ", ", 2), str_split_i(player, ", ", 1))) |> 
  mutate(theta = angle * pi / 180, 
         start_x = depth_ft * sin(theta),
         start_y = depth_ft * cos(theta)) |> 
  select(pos, name_full, start_x, start_y) |> 
  inner_join(player |> filter(!is.na(mlb_debut_date)) |> select(player_id, name_full),
             by = join_by(name_full)) |> 
  mutate(pos_number = case_when(
    pos == "RF" ~ 9,
    pos == "CF" ~ 8,
    pos == "LF" ~ 7,
    pos == "SS" ~ 6,
    pos == "3B" ~ 5,
    pos == "2B" ~ 4,
    pos == "1B" ~ 3
  ))


event <- data$event |>
  mutate(first_fielder_id = case_when(
    first_fielder == 1 ~ pitcher_id,
    first_fielder == 2 ~ fielder_2_id,
    first_fielder == 3 ~ fielder_3_id,
    first_fielder == 4 ~ fielder_4_id,
    first_fielder == 5 ~ fielder_5_id,
    first_fielder == 6 ~ fielder_6_id,
    first_fielder == 7 ~ fielder_7_id,
    first_fielder == 8 ~ fielder_8_id,
    first_fielder == 9 ~ fielder_9_id
  ))

hits_with_baserunners <- event |> 
  filter((event == "Single" & (!is.na(pre_runner_1b_id) | !is.na(pre_runner_2b_id))) |
          (event == "Double" & !is.na(pre_runner_1b_id)))

base_states <- hits_with_baserunners |> 
  mutate(base_state = case_when(
    !is.na(pre_runner_1b_id) & !is.na(pre_runner_2b_id) & !is.na(pre_runner_3b_id) ~ "111",
    is.na(pre_runner_1b_id) & !is.na(pre_runner_2b_id) & !is.na(pre_runner_3b_id) ~ "011",
    !is.na(pre_runner_1b_id) & !is.na(pre_runner_2b_id) & is.na(pre_runner_3b_id) ~ "110",
    !is.na(pre_runner_1b_id) & is.na(pre_runner_2b_id) & !is.na(pre_runner_3b_id) ~ "101",
    !is.na(pre_runner_1b_id) & is.na(pre_runner_2b_id) & is.na(pre_runner_3b_id) ~ "100",
    is.na(pre_runner_1b_id) & !is.na(pre_runner_2b_id) & is.na(pre_runner_3b_id) ~ "010",
    is.na(pre_runner_1b_id) & is.na(pre_runner_2b_id) & !is.na(pre_runner_3b_id) ~ "001",
    is.na(pre_runner_1b_id) & is.na(pre_runner_2b_id) & is.na(pre_runner_3b_id) ~ "000"
  )) |> 
  select(game_id, event_index, base_state)

runner_df <- hits_with_baserunners |> 
  # Reshape so each pre_runner_* column becomes one row
  pivot_longer(
    cols = c(pre_runner_1b_id, pre_runner_2b_id, pre_runner_3b_id),
    names_to = "start_base",
    values_to = "runner_id"
  ) |> 
  # Keep only rows where there was actually a runner
  filter(!is.na(runner_id)) |> 
  # Map start_base name → actual base number
  mutate(
    start_base = case_when(
      start_base == "pre_runner_1b_id" ~ 1,
      start_base == "pre_runner_2b_id" ~ 2,
      start_base == "pre_runner_3b_id" ~ 3
    )
  ) |> 
  # Determine the runner’s ending base or if they’re out
  rowwise() |> 
  mutate(
    end_base = case_when(
      runner_id == post_runner_1b_id ~ 1,
      runner_id == post_runner_2b_id ~ 2,
      runner_id == post_runner_3b_id ~ 3,
      TRUE ~ NA_real_  # will replace NA later if they scored or were out
    )
  ) |> 
  mutate(
    end_base = ifelse(is.na(end_base) & runs_on_event > 0, 4, end_base),  # 4 = scored
    end_base = ifelse(is.na(end_base) & post_outs > pre_outs, 0, end_base)  # 0 = out
  ) |> 
  ungroup() |> 
  # Select relevant columns
  select(game_id, year, event_index, inning, pre_outs, runner_id, event, 
         start_base, end_base, first_fielder, first_fielder_id) |> 
  filter(!is.na(end_base) & start_base != 3)  |>
  inner_join(sprint_speed |> select(player_id, sprint_speed),
             by = join_by(runner_id == player_id)) |>
  inner_join(arm_strength |> select(player_id, arm_inf, arm_of), 
             by = join_by(first_fielder_id == player_id)) |> 
  mutate(arm_strength = ifelse(first_fielder >= 7, arm_of, arm_inf),
         inf_of = ifelse(first_fielder >= 7, "of", "inf")) |> 
  filter(!is.na(arm_strength)) |> 
  inner_join(pitch_info) |> 
  inner_join(base_states) |> 
  mutate(location_x = 2.5 * (hit_coord_x - 125.42),
         location_y = 2.5 * (198.27 - hit_coord_y)) |> 
  select(-hit_coord_x, -hit_coord_y) |> 
  mutate(ball_dist_3b = sqrt((location_x + (90/sqrt(2)))^2 + (location_y - (90/sqrt(2)))^2),
         ball_dist_2b = sqrt(location_x^2 + (location_y - (90*sqrt(2)))^2),
         ball_dist_1b = sqrt((location_x + (90/sqrt(2)))^2 + (location_y - (90/sqrt(2)))^2),
         ball_dist_home = sqrt(location_x^2 + location_y^2)) |> 
  select(-arm_inf, -arm_of) |>  #13344
  mutate(first_fielder = as.double(first_fielder)) |> 
  left_join(fielder_start_pos |> select(start_x:pos_number), 
            by = join_by(first_fielder_id == player_id, first_fielder == pos_number)) |> 
  mutate(ball_dist_fielder = sqrt((location_x - start_x)^2 + (location_y - start_y)^2)) |> 
  filter(!is.na(ball_dist_fielder))

# runner_df |> 
#   ggplot(aes(location_x, location_y)) +
#   geom_point()
# 
# singles_on_first <- runner_df |> 
#   filter(event == "Single" & start_base == 1) |> 
#   mutate(extra_base_attempt = ifelse(end_base == 0 | end_base >= 3, TRUE, FALSE)) |> 
#   filter(!is.na(arm_strength) & !is.na(inf_of) & !is.na(sprint_speed) & !is.na(location_x)
#          & !is.na(launch_speed))
# 
# singles_on_first |> 
#   group_by(inf_of) |> 
#   summarise(plays = n(),
#             out = sum(end_base == 0),
#             second = sum(end_base == 2),
#             third = sum(end_base == 3),
#             home = sum(end_base == 4),
#             out_pct = out / plays,
#             second_pct = second / plays,
#             third_pct = third / plays,
#             home_pct = home / plays,
#             attempt_pct = out_pct + third_pct + home_pct,
#             extra_base_pct = third_pct + home_pct,
#             success_rate = extra_base_pct / attempt_pct) |> View()
# 
# doubles_on_first <- runner_df |> 
#   filter(event == "Double" & start_base == 1) |> 
#   mutate(extra_base_attempt = ifelse(end_base == 0 | end_base == 4, TRUE, FALSE)) |> 
#   filter(!is.na(arm_strength) & !is.na(inf_of) & !is.na(sprint_speed) & !is.na(location_x)
#          & !is.na(launch_speed))
# 
# doubles_on_first |> 
#   group_by(inf_of) |> 
#   summarise(plays = n(),
#             out = sum(end_base == 0),
#             second = sum(end_base == 2),
#             third = sum(end_base == 3),
#             home = sum(end_base == 4),
#             out_pct = out / plays,
#             second_pct = second / plays,
#             third_pct = third / plays,
#             home_pct = home / plays,
#             attempt_pct = out_pct + home_pct,
#             extra_base_pct = home_pct,
#             success_rate = extra_base_pct / attempt_pct) |> View()
# 
# singles_on_second <- runner_df |> 
#   filter(event == "Single" & start_base == 2) |> 
#   mutate(extra_base_attempt = ifelse(end_base == 0 | end_base == 4, TRUE, FALSE)) |> 
#   filter(!is.na(arm_strength) & !is.na(inf_of) & !is.na(sprint_speed) & !is.na(location_x)
#          & !is.na(launch_speed))
# 
# singles_on_second |> 
#   group_by(inf_of) |> 
#   summarise(plays = n(),
#             out = sum(end_base == 0),
#             second = sum(end_base == 2),
#             third = sum(end_base == 3),
#             home = sum(end_base == 4),
#             out_pct = out / plays,
#             second_pct = second / plays,
#             third_pct = third / plays,
#             home_pct = home / plays,
#             attempt_pct = out_pct + home_pct,
#             extra_base_pct = home_pct,
#             success_rate = extra_base_pct / attempt_pct) |> View()

## TO DO: 1) build out model for estimating P(attempt extra base)
## TO DO: 2) build out model for estimating P(safe | attempt extra base)
## TO DO: 3) Once 1) and 2) done, have P(extra base) for each play

runner_df <- runner_df |> 
  filter(!(start_base == 2 & event == "Double")) |> 
  mutate(extra_base_attempt = case_when(
    start_base == 1 & event == "Single" & (end_base == 0 | end_base == 3 | end_base == 4) ~ TRUE,
    start_base == 1 & event == "Double" & (end_base == 0 | end_base == 4) ~ TRUE,
    start_base == 2 & (end_base == 0 | end_base == 4) ~ TRUE,
    TRUE ~ FALSE
    ),
    extra_base_taken = case_when(
      extra_base_attempt == TRUE & end_base == 4 ~ TRUE, 
      event == "Single" & end_base == 3 ~ TRUE, 
      TRUE ~ FALSE)) |> 
  filter(!is.na(launch_speed))

train <- runner_df |> slice_sample(prop = 0.8)
test <- runner_df |> anti_join(train)

library(xgboost)
library(caret)
train_mat_attempt_speed <- model.matrix(extra_base_attempt ~ sprint_speed + start_base
                          + inf_of + base_state + event
                          + arm_strength + launch_speed + launch_angle
                          + location_x + location_y
                          + pre_outs + inning + ball_dist_home
                          + ball_dist_1b + ball_dist_2b + ball_dist_3b
                          + ball_dist_fielder,
                          data = train)
test_mat_attempt_speed <- model.matrix(extra_base_attempt ~ sprint_speed + start_base
                          + inf_of + base_state + event
                          + arm_strength + launch_speed + launch_angle
                          + location_x + location_y
                          + pre_outs + inning + ball_dist_home
                          + ball_dist_1b + ball_dist_2b + ball_dist_3b
                          + ball_dist_fielder,
                          data = test)
xg_grid <- crossing(nrounds = seq(50, 150, 10),
                    eta = c(0.05, 0.1, 0.2), gamma = 0,
                    max_depth = c(3, 4, 5), colsample_bytree = 1,
                    min_child_weight = 1, subsample = 1)

# tuning
set.seed(123)
xg_tune_attempt_speed <- train(x = train_mat_attempt_speed,
                 y = train |> pull(extra_base_attempt) |> as.factor(),
                 tuneGrid = xg_grid,
                 trControl = trainControl(method = "cv", number = 5),
                 method = "xgbTree",
                 verbosity = 0)

# use tuned parameters to build xgboost model
xg_model_attempt_speed <- xgboost(data = train_mat_attempt_speed,
                                  label = train |> pull(extra_base_attempt) |> as.numeric(),
                                  nrounds = xg_tune_attempt_speed$bestTune$nrounds,
                                  params = as.list(select(xg_tune_attempt_speed$bestTune, -nrounds)),
                                  objective = "binary:logistic",
                                  verbosity = 0)

test_preds_attempt_speed <- predict(xg_model_attempt_speed, test_mat_attempt_speed,
                                    type = "response")
test <- test |>
  mutate(attempt_preds_speed = test_preds_attempt_speed)

mean((test$extra_base_attempt - test$attempt_preds_speed)^2) #0.1708018

library(vip)
# vip(xg_model_attempt_speed, num_features = 20)
# 
# test |>
#   ggplot(aes(attempt_preds_speed)) +
#   geom_histogram() +
#   facet_wrap(~ extra_base_attempt)

extra_base_attempts <- runner_df |> 
  filter(extra_base_attempt)

train_taken <- extra_base_attempts |> 
  slice_sample(prop = 0.8)
test_taken <- extra_base_attempts |> 
  anti_join(train_taken)

train_mat_taken_speed <- model.matrix(extra_base_taken ~ sprint_speed + start_base
                                  + inf_of + base_state + event
                                  + arm_strength + launch_speed + launch_angle
                                  + location_x + location_y
                                  + pre_outs + inning + ball_dist_home
                                  + ball_dist_1b + ball_dist_2b + ball_dist_3b
                                  + ball_dist_fielder,
                                  data = train_taken)
test_mat_taken_speed <- model.matrix(extra_base_taken ~ sprint_speed + start_base
                                 + inf_of + base_state + event
                                 + arm_strength + launch_speed + launch_angle
                                 + location_x + location_y
                                 + pre_outs + inning + ball_dist_home
                                 + ball_dist_1b + ball_dist_2b + ball_dist_3b
                                 + ball_dist_fielder,
                                 data = test_taken)

# tuning
set.seed(123)
xg_tune_taken_speed <- train(x = train_mat_taken_speed,
                         y = train_taken |> pull(extra_base_taken) |> as.factor(),
                         tuneGrid = xg_grid,
                         trControl = trainControl(method = "cv", number = 5),
                         method = "xgbTree",
                         verbosity = 0)

# use tuned parameters to build xgboost model
xg_model_taken_speed <- xgboost(data = train_mat_taken_speed,
                            label = train_taken |> pull(extra_base_taken) |> as.numeric(),
                            nrounds = xg_tune_taken_speed$bestTune$nrounds,
                            params = as.list(select(xg_tune_taken_speed$bestTune, -nrounds)),
                            objective = "binary:logistic",
                            verbose = 0)

test_preds_taken_speed <- predict(xg_model_taken_speed, test_mat_taken_speed,
                                  type = "response")
test_taken <- test_taken |>
  mutate(success_preds_speed = test_preds_taken_speed)

mean((test_taken$extra_base_taken - test_taken$success_preds_speed)^2) #0.02858804

library(vip)
var_names <- c(
  launch_speed = "Exit Velocity",
  launch_angle = "Launch Angle",
  sprint_speed = "Sprint Speed",
  ball_dist_1b = "Dist to 1B",
  ball_dist_2b = "Dist to 2B",
  pre_outs = "Outs",
  location_y = "Ball Landing Y-Coordinate",
  location_x = "Ball Landing X-Coordinate",
  inning = "Inning",
  base_state111 = "Bases Loaded",
  base_state110 = "Runners 1st and 2nd",
  base_state101 = "Runners 1st and 3rd",
  base_state100 = "Runner on 1st only",
  base_state011 = "Runners 2nd and 3rd",
  ball_dist_home = "Ball Distance from Home",
  ball_dist_fielder = "Ball Distance from Fielder",
  ball_dist_2b = "Ball Distance from 2nd Base",
  ball_dist_1b = "Ball Distance from 1st Base",
  arm_strength = "Arm Strength"
)

importance_success_speed <- vi(xg_model_taken_speed) |> 
  mutate(Variable = fct_reorder(Variable, Importance, .desc = FALSE)) |>
  ggplot(aes(Variable, Importance)) +
  geom_col(fill = "dodgerblue2") +
  coord_flip() +
  scale_x_discrete(labels = var_names) +
  ggthemes::theme_clean() +
  labs(title = "Variable Importance - P(Sucess) Model",
      subtitle = "with Sprint Speed included")

test_taken |>
  ggplot(aes(success_preds_speed)) +
  geom_density() +
  facet_wrap(~ extra_base_taken)

# apply models to all data for player evaluation
full_attempt_mat_speed <- model.matrix(extra_base_attempt ~ start_base 
                                 + sprint_speed + event
                                 + inf_of + base_state
                                 + arm_strength + launch_speed + launch_angle
                                 + location_x + location_y
                                 + pre_outs + inning + ball_dist_home
                                 + ball_dist_1b + ball_dist_2b + ball_dist_3b
                                 + ball_dist_fielder,
                                 data = runner_df)
full_xg_model_attempt_speed <- xgboost(data = full_attempt_mat_speed,
                                 label = runner_df |> pull(extra_base_attempt) |> as.numeric(),
                                 nrounds = xg_tune_attempt_speed$bestTune$nrounds,
                                 params = as.list(select(xg_tune_attempt_speed$bestTune, -nrounds)),
                                 objective = "binary:logistic",
                                 verbose = 0)
full_preds_attempt_speed <- predict(full_xg_model_attempt_speed, full_attempt_mat_speed,
                              type = "response")
runner_df <- runner_df |> 
  mutate(attempt_prob_speed = full_preds_attempt_speed)
mean((runner_df$extra_base_attempt - runner_df$attempt_prob_speed)^2) #0.1311511

var_names <- c(
  launch_speed = "Exit Velocity",
  launch_angle = "Launch Angle",
  sprint_speed = "Sprint Speed",
  ball_dist_1b = "Dist to 1B",
  ball_dist_2b = "Dist to 2B",
  pre_outs = "Outs",
  location_y = "Ball Landing Y-Coordinate",
  location_x = "Ball Landing X-Coordinate",
  inning = "Inning",
  base_state111 = "Bases Loaded",
  base_state110 = "Runners 1st and 2nd",
  base_state101 = "Runners 1st and 3rd",
  base_state100 = "Runner on 1st only",
  base_state011 = "Runners 2nd and 3rd",
  ball_dist_home = "Ball Distance from Home",
  ball_dist_fielder = "Ball Distance from Fielder",
  ball_dist_2b = "Ball Distance from 2nd Base",
  ball_dist_1b = "Ball Distance from 1st Base",
  arm_strength = "Arm Strength"
)

importance_attempt_speed <- vi(full_xg_model_attempt_speed) |> 
  mutate(Variable = fct_reorder(Variable, Importance, .desc = FALSE)) |>
  ggplot(aes(Variable, Importance)) +
  geom_col(fill = "dodgerblue2") +
  coord_flip() +
  scale_x_discrete(labels = var_names) +
  ggthemes::theme_clean() +
  labs(title = "Variable Importance - P(Attempt) Model",
       subtitle = "with Sprint Speed included")

all_plays_success_mat_speed <- model.matrix(extra_base_taken ~ start_base 
                                      + sprint_speed + event
                                      + inf_of + base_state
                                      + arm_strength + launch_speed + launch_angle
                                      + location_x + location_y
                                      + pre_outs + inning + ball_dist_home
                                      + ball_dist_1b + ball_dist_2b + ball_dist_3b
                                      + ball_dist_fielder,
                                      data = runner_df)
full_success_mat_speed <- model.matrix(extra_base_taken ~ start_base 
                                 + sprint_speed + event
                                 + inf_of + base_state
                                 + arm_strength + launch_speed + launch_angle
                                 + location_x + location_y
                                 + pre_outs + inning + ball_dist_home
                                 + ball_dist_1b + ball_dist_2b + ball_dist_3b
                                 + ball_dist_fielder,
                                 data = extra_base_attempts)
full_xg_model_success_speed <- xgboost(data = full_success_mat_speed,
                                 label = extra_base_attempts |> pull(extra_base_taken) |> as.numeric(),
                                 nrounds = xg_tune_taken_speed$bestTune$nrounds,
                                 params = as.list(select(xg_tune_taken_speed$bestTune, -nrounds)),
                                 objective = "binary:logistic",
                                 verbose = 0)
full_preds_success_speed <- predict(full_xg_model_success_speed, all_plays_success_mat_speed,
                                    type = "response")
runner_df <- runner_df |> 
  mutate(success_prob_speed = full_preds_success_speed,
         successful_attempt_prob_speed = attempt_prob_speed * success_prob_speed)
mean((runner_df$extra_base_taken - runner_df$successful_attempt_prob_speed)^2) #0.1700163

importance_success_speed <- vi(full_xg_model_success_speed) |> 
  mutate(Variable = fct_reorder(Variable, Importance, .desc = FALSE)) |>
  ggplot(aes(Variable, Importance)) +
  geom_col(fill = "red3") +
  coord_flip() +
  scale_x_discrete(labels = var_names) +
  ggthemes::theme_clean() +
  labs(title = "Variable Importance - P(Success) Model",
       subtitle = "with Sprint Speed included")

library(gridExtra)
grid.arrange(importance_attempt_speed, importance_success_speed, ncol = 2)

train_mat_attempt_no_speed <- model.matrix(extra_base_attempt ~ start_base
                                        + inf_of + base_state + event
                                        + arm_strength + launch_speed + launch_angle
                                        + location_x + location_y
                                        + pre_outs + inning + ball_dist_home
                                        + ball_dist_1b + ball_dist_2b + ball_dist_3b
                                        + ball_dist_fielder,
                                        data = train)
test_mat_attempt_no_speed <- model.matrix(extra_base_attempt ~  start_base
                                       + inf_of + base_state + event
                                       + arm_strength + launch_speed + launch_angle
                                       + location_x + location_y
                                       + pre_outs + inning + ball_dist_home
                                       + ball_dist_1b + ball_dist_2b + ball_dist_3b
                                       + ball_dist_fielder,
                                       data = test)
xg_grid <- crossing(nrounds = seq(50, 150, 10),
                    eta = c(0.05, 0.1, 0.2), gamma = 0,
                    max_depth = c(3, 4, 5), colsample_bytree = 1,
                    min_child_weight = 1, subsample = 1)

# tuning
set.seed(123)
xg_tune_attempt_no_speed <- train(x = train_mat_attempt_no_speed,
                               y = train |> pull(extra_base_attempt) |> as.factor(),
                               tuneGrid = xg_grid,
                               trControl = trainControl(method = "cv", number = 5),
                               method = "xgbTree",
                               verbosity = 0)

# use tuned parameters to build xgboost model
xg_model_attempt_no_speed <- xgboost(data = train_mat_attempt_no_speed,
                                  label = train |> pull(extra_base_attempt) |> as.numeric(),
                                  nrounds = xg_tune_attempt_no_speed$bestTune$nrounds,
                                  params = as.list(select(xg_tune_attempt_no_speed$bestTune, -nrounds)),
                                  objective = "binary:logistic",
                                  verbose = 0)

test_preds_attempt_no_speed <- predict(xg_model_attempt_no_speed, test_mat_attempt_no_speed,
                                    type = "response")
test <- test |>
  mutate(attempt_preds_no_speed = test_preds_attempt_no_speed)

mean((test$extra_base_attempt - test$attempt_preds_no_speed)^2) #0.1771887

library(vip)
vip(xg_model_attempt_no_speed, num_features = 20)

test |>
  ggplot(aes(attempt_preds_no_speed)) +
  geom_histogram() +
  facet_wrap(~ extra_base_attempt)

train_mat_taken_no_speed <- model.matrix(extra_base_taken ~  start_base
                                      + inf_of + base_state + event
                                      + arm_strength + launch_speed + launch_angle
                                      + location_x + location_y
                                      + pre_outs + inning + ball_dist_home
                                      + ball_dist_1b + ball_dist_2b + ball_dist_3b
                                      + ball_dist_fielder,
                                      data = train_taken)
test_mat_taken_no_speed <- model.matrix(extra_base_taken ~ start_base
                                     + inf_of + base_state + event
                                     + arm_strength + launch_speed + launch_angle
                                     + location_x + location_y
                                     + pre_outs + inning + ball_dist_home
                                     + ball_dist_1b + ball_dist_2b + ball_dist_3b
                                     + ball_dist_fielder,
                                     data = test_taken)

# tuning
set.seed(123)
xg_tune_taken_no_speed <- train(x = train_mat_taken_no_speed,
                             y = train_taken |> pull(extra_base_taken) |> as.factor(),
                             tuneGrid = xg_grid,
                             trControl = trainControl(method = "cv", number = 5),
                             method = "xgbTree",
                             verbosity = 0)

# use tuned parameters to build xgboost model
xg_model_taken_no_speed <- xgboost(data = train_mat_taken_no_speed,
                                label = train_taken |> pull(extra_base_taken) |> as.numeric(),
                                nrounds = xg_tune_taken_no_speed$bestTune$nrounds,
                                params = as.list(select(xg_tune_taken_no_speed$bestTune, -nrounds)),
                                objective = "binary:logistic",
                                verbose = 0)

test_preds_taken_no_speed <- predict(xg_model_taken_no_speed, test_mat_taken_no_speed,
                                  type = "response")
test_taken <- test_taken |>
  mutate(success_preds_no_speed = test_preds_taken_no_speed)

mean((test_taken$extra_base_taken - test_taken$success_preds_no_speed)^2) #0.0250608

library(vip)
vip(xg_model_taken_no_speed, num_features = 20)

test_taken |>
  ggplot(aes(success_preds_no_speed)) +
  geom_density() +
  facet_wrap(~ extra_base_taken)

# apply models to all data for player evaluation
full_attempt_mat_no_speed <- model.matrix(extra_base_attempt ~ start_base 
                                       + inf_of + base_state + event
                                       + arm_strength + launch_speed + launch_angle
                                       + location_x + location_y
                                       + pre_outs + inning + ball_dist_home
                                       + ball_dist_1b + ball_dist_2b + ball_dist_3b
                                       + ball_dist_fielder,
                                       data = runner_df)
full_xg_model_attempt_no_speed <- xgboost(data = full_attempt_mat_no_speed,
                                       label = runner_df |> pull(extra_base_attempt) |> as.numeric(),
                                       nrounds = xg_tune_attempt_no_speed$bestTune$nrounds,
                                       params = as.list(select(xg_tune_attempt_no_speed$bestTune, -nrounds)),
                                       objective = "binary:logistic",
                                       verbose = 0)
full_preds_attempt_no_speed <- predict(full_xg_model_attempt_no_speed, full_attempt_mat_no_speed,
                                    type = "response")
runner_df <- runner_df |> 
  mutate(attempt_prob_no_speed = full_preds_attempt_no_speed)
mean((runner_df$extra_base_attempt - runner_df$attempt_prob_no_speed)^2) #0.1311511

importance_attempt_no_speed <- vi(full_xg_model_attempt_no_speed) |> 
  mutate(Variable = fct_reorder(Variable, Importance, .desc = FALSE)) |>
  ggplot(aes(Variable, Importance)) +
  geom_col(fill = "dodgerblue2") +
  coord_flip() +
  scale_x_discrete(labels = var_names) +
  ggthemes::theme_clean() +
  labs(title = "Variable Importance - P(Attempt) Model",
       subtitle = "without Sprint Speed included")

all_plays_success_mat_no_speed <- model.matrix(extra_base_taken ~ start_base 
                                            + inf_of + base_state + event
                                            + arm_strength + launch_speed + launch_angle
                                            + location_x + location_y
                                            + pre_outs + inning + ball_dist_home
                                            + ball_dist_1b + ball_dist_2b + ball_dist_3b
                                            + ball_dist_fielder,
                                            data = runner_df)
full_success_mat_no_speed <- model.matrix(extra_base_taken ~ start_base 
                                       + inf_of + base_state + event
                                       + arm_strength + launch_speed + launch_angle
                                       + location_x + location_y
                                       + pre_outs + inning + ball_dist_home
                                       + ball_dist_1b + ball_dist_2b + ball_dist_3b
                                       + ball_dist_fielder,
                                       data = extra_base_attempts)
full_xg_model_success_no_speed <- xgboost(data = full_success_mat_no_speed,
                                       label = extra_base_attempts |> pull(extra_base_taken) |> as.numeric(),
                                       nrounds = xg_tune_taken_no_speed$bestTune$nrounds,
                                       params = as.list(select(xg_tune_taken_no_speed$bestTune, -nrounds)),
                                       objective = "binary:logistic",
                                       verbose = 0)
full_preds_success_no_speed <- predict(full_xg_model_success_no_speed, all_plays_success_mat_no_speed,
                                    type = "response")
runner_df <- runner_df |> 
  mutate(success_prob_no_speed = full_preds_success_no_speed,
         successful_attempt_prob_no_speed = attempt_prob_no_speed * success_prob_no_speed)
mean((runner_df$extra_base_taken - runner_df$successful_attempt_prob_no_speed)^2) #0.1798689

importance_success_no_speed <- vi(full_xg_model_success_no_speed) |> 
  mutate(Variable = fct_reorder(Variable, Importance, .desc = FALSE)) |>
  ggplot(aes(Variable, Importance)) +
  geom_col(fill = "red3") +
  coord_flip() +
  scale_x_discrete(labels = var_names) +
  ggthemes::theme_clean() +
  labs(title = "Variable Importance - P(Success) Model",
       subtitle = "without Sprint Speed included")

grid.arrange(importance_attempt_no_speed, importance_success_no_speed, ncol = 2)

runner_df |> 
  filter(location_x > -300 & location_x < 300) |> 
  ggplot(aes(location_x, location_y, z = successful_attempt_prob_no_speed)) +
  stat_summary_hex() +
  ggthemes::theme_clean() +
  scale_fill_viridis_c(option = "C", name = "Successful Extra Base\nAttempt Probability\n(Without Speed)") +
  labs(x = "Ball Landing X-Location", y = "Ball Landing Y-Location", 
     title = "Successful Extra Base Attempt Probability by Landing Location",
     subtitle = "Without including runner speed in model")

runner_df |> 
  ggplot(aes(sprint_speed, arm_strength, z = successful_attempt_prob_speed)) +
  stat_summary_hex() +
  ggthemes::theme_clean() +
  scale_fill_viridis_c(option = "C", name = "Successful Extra Base\nAttempt Probability\n(With Speed)") +
  labs(x = "Runner Sprint Speed", y = "Fielder Arm Strength", 
       title = "Successful Extra Base Attempt Probability",
       subtitle = "By Runner Speed and Fielder Arm Strength (including speed in model)")

#devtools::install_github("mayer79/shapviz")
library(shapviz)
attempt_no_speed <- shapviz(full_xg_model_attempt_no_speed, full_attempt_mat_no_speed, X = full_attempt_mat_no_speed)
sv_waterfall(attempt_no_speed, row_id = 16)

base_out_run_exp <- estimate_base_out_run_exp(event)

# if no extra base attempt, added value is 0
# if extra base attempt successful, added value is run expectancy post - run expectancy if no extra base
# if extra base attempt unsuccessful, added value is run expectancy post - run expectancy if no extra base

# NEW IDEA: Expected baserunner run value on the play is
# P(successful extra base attempt) * run expectancy if extra base +
# [1 - P(extra base attempt)] * run expectancy if hold +
# P(extra base attempt) * [1 - P(success probability if go)] * run expectancy if out

# once we have expected baserunner run value, can take 
# run value post - expected run value = individual player credit

run_values <- runner_df |> 
  inner_join(hits_with_baserunners |> mutate(first_fielder = as.double(first_fielder))) |> 
  filter(!(start_base == 1 & event == "Single" & !is.na(pre_runner_2b_id) &
             post_runner_3b_id == pre_runner_2b_id)) |>
  mutate(post_runner_1b = !is.na(post_runner_1b_id),
         post_runner_2b = !is.na(post_runner_2b_id),
         post_runner_3b = !is.na(post_runner_3b_id)) |> 
  mutate(hold_runner_1b = ifelse(event == "Single", TRUE, FALSE),
         hold_runner_2b = ifelse(event == "Single", !is.na(pre_runner_1b_id), TRUE),
         hold_runner_3b = case_when(
           event == "Double" ~ !is.na(pre_runner_1b_id),
           event == "Single" ~ !is.na(pre_runner_2b_id),
           TRUE ~ FALSE),
         hold_runs_on_event = case_when(
           event == "Double" ~ as.numeric(!is.na(pre_runner_2b_id)) + as.numeric(!is.na(pre_runner_3b_id)),
           event == "Single" ~ as.numeric(!is.na(pre_runner_3b_id)))) |> 
  mutate(success_runner_1b = ifelse(event == "Single", TRUE, FALSE),
         success_runner_2b = ifelse(event == "Double" | (start_base == 2 & !is.na(pre_runner_1b_id)),
                                    TRUE, FALSE),
         success_runner_3b = case_when(
           event == "Single" & start_base == 1 ~ TRUE,
           TRUE ~ FALSE),
         success_runs_on_event = as.numeric(!is.na(pre_runner_3b_id)) +
           case_when(
             event == "Single" & start_base == 2 ~ 1,
             event == "Double" & start_base == 1 ~ 1 + as.numeric(!is.na(pre_runner_2b_id)),
             TRUE ~ 0
           )) |> 
  mutate(out_runner_1b = ifelse(event == "Single" & pre_outs != 2, TRUE, FALSE),
         out_runner_2b = ifelse((event == "Double" & pre_outs != 2) | 
                                  (event == "Single" & start_base == 2 & pre_outs != 2
                                   & !is.na(pre_runner_1b_id)), TRUE, FALSE),
         out_runner_3b = FALSE,
         out_runs_on_event = case_when(
           event == "Single" ~ as.numeric(!is.na(pre_runner_3b_id)),
           event == "Double" ~ as.numeric(!is.na(pre_runner_2b_id)) + 
             as.numeric(!is.na(pre_runner_3b_id)),
           TRUE ~ 0
         )) |> 
  inner_join(base_out_run_exp |> rename(post_exp_runs = exp_runs), 
             by = join_by(post_runner_1b == runner_1b, post_runner_2b == runner_2b,
                          post_runner_3b == runner_3b, post_outs == outs)) |> 
  inner_join(base_out_run_exp |> rename(hold_exp_runs = exp_runs), 
             by = join_by(hold_runner_1b == runner_1b, hold_runner_2b == runner_2b,
                          hold_runner_3b == runner_3b, pre_outs == outs)) |> 
  inner_join(base_out_run_exp |> rename(success_exp_runs = exp_runs), 
             by = join_by(success_runner_1b == runner_1b, success_runner_2b == runner_2b,
                          success_runner_3b == runner_3b, pre_outs == outs)) |>
  mutate(outs_if_out = pre_outs + 1,
         run_value_after = runs_on_event + post_exp_runs) |> 
  inner_join(base_out_run_exp |> rename(out_exp_runs = exp_runs), 
             by = join_by(out_runner_1b == runner_1b, out_runner_2b == runner_2b,
                          out_runner_3b == runner_3b, outs_if_out == outs)) |> 
  mutate(
    exp_run_value_speed = successful_attempt_prob_speed * (success_exp_runs + success_runs_on_event) + 
      (1 - attempt_prob_speed) * (hold_exp_runs + hold_runs_on_event) + 
      attempt_prob_speed * (1 - success_prob_speed) * (out_exp_runs + out_runs_on_event),
    exp_run_value_no_speed = successful_attempt_prob_no_speed * (success_exp_runs + success_runs_on_event) + 
      (1 - attempt_prob_no_speed) * (hold_exp_runs + hold_runs_on_event) + 
      attempt_prob_no_speed * (1 - success_prob_no_speed) * (out_exp_runs + out_runs_on_event)
  ) |> 
  select(game_id, event_index, runner_id, contains("prob"), 
         contains("runs_on_event"), contains("exp_run")) |> 
  mutate(added_run_value_speed = (post_exp_runs + runs_on_event) - exp_run_value_speed,
         added_run_value_no_speed = (post_exp_runs + runs_on_event) - exp_run_value_no_speed)

player_run_values <- run_values |> 
  group_by(runner_id) |> 
  summarise(plays = n(),
            added_run_value_speed = sum(added_run_value_speed),
            added_run_value_no_speed = sum(added_run_value_no_speed)) |> 
  ungroup() |> 
  inner_join(player |> select(player_id, name_full), by = join_by(runner_id == player_id))

mean(run_values$added_run_value_speed)
mean(run_values$added_run_value_no_speed)

run_values |> 
  ggplot(aes(added_run_value_speed)) +
  geom_histogram()

# run_value_added <- hits_with_baserunners |>
#   mutate(post_runner_1b = !is.na(post_runner_1b_id),
#          post_runner_2b = !is.na(post_runner_2b_id),
#          post_runner_3b = !is.na(post_runner_3b_id)) |>
#   mutate(avg_runner_1b = ifelse(event == "Single", TRUE, FALSE),
#          avg_runner_2b = ifelse(event == "Single", !is.na(pre_runner_1b_id), TRUE),
#          avg_runner_3b = case_when(
#            event == "Double" ~ !is.na(pre_runner_1b_id),
#            event == "Single" ~ !is.na(pre_runner_2b_id),
#            TRUE ~ FALSE),
#          avg_runs_on_event = case_when(
#            event == "Double" ~ as.numeric(!is.na(pre_runner_2b_id)) + as.numeric(!is.na(pre_runner_3b_id)),
#            event == "Single" ~ as.numeric(!is.na(pre_runner_3b_id)))) |>
#   inner_join(base_out_run_exp |> rename(post_exp_runs = exp_runs),
#              by = join_by(post_runner_1b == runner_1b, post_runner_2b == runner_2b,
#                           post_runner_3b == runner_3b, post_outs == outs)) |>
#   inner_join(base_out_run_exp |> rename(avg_exp_runs = exp_runs),
#              by = join_by(avg_runner_1b == runner_1b, avg_runner_2b == runner_2b,
#                           avg_runner_3b == runner_3b, pre_outs == outs)) |>
#   mutate(post_run_value = post_exp_runs + runs_on_event,
#          avg_run_value = avg_exp_runs + avg_runs_on_event,
#          run_value_diff = post_run_value - avg_run_value) |>
#   select(game_id, event_index, run_value_diff)
# 
# 
# runner_df <- runner_df |>
#   inner_join(run_value_added)

# runner_df |>
#   ggplot(aes(sprint_speed, attempt_prob)) +
#   #geom_point() +
#   geom_smooth(method = "lm")
#
# runner_df |>
#   ggplot(aes(sprint_speed, success_prob)) +
#   geom_smooth(method = "lm")
#
# runner_df |>
#   ggplot(aes(arm_strength, success_prob)) +
#   geom_smooth(method = "lm")

# player_results <- runner_df |>
#   mutate(player_credit = (1 - successful_attempt_prob) * run_value_diff) |>
#   group_by(runner_id) |>
#   summarise(plays = n(),
#             total_credit = sum(player_credit),
#             added_run_value = sum(run_value_diff)) |>
#   ungroup() |>
#   inner_join(player |> select(player_id, name_full), by = join_by(runner_id == player_id))

library(mlbplotR)
library(gt)
library(gtExtras)
top_run_values_speed <- player_run_values |> 
  arrange(desc(added_run_value_speed)) |> 
  slice_head(n = 5) |> 
  select(-added_run_value_no_speed) |> 
  gt() |> 
  tab_header(title = md("**Highest Run Values From Extra Base Attempts**"),
             subtitle = "Including Sprint Speed, MLB, 2025") |> 
  gt_theme_538() |> 
  gt_fmt_mlb_headshot(runner_id) |> 
  data_color(columns = added_run_value_speed, palette = "RdYlGn", domain = c(-2.4, 10.2)) |> 
  fmt_number(added_run_value_speed, decimals = 1) |> 
  cols_move_to_start(name_full) |> 
  cols_label(name_full = "Name", runner_id = "", added_run_value_speed = "Total Value Added")

gtsave(top_run_values_speed, "top_run_values_speed.png")

bottom_run_values_speed <- player_run_values |> 
  arrange(added_run_value_speed) |> 
  slice_head(n = 5) |> 
  select(-added_run_value_no_speed) |> 
  gt() |> 
  tab_header(title = md("**Lowest Run Values From Extra Base Attempts**"),
             subtitle = "Including Sprint Speed, MLB, 2025") |> 
  gt_theme_538() |> 
  gt_fmt_mlb_headshot(runner_id) |> 
  data_color(columns = added_run_value_speed, palette = "RdYlGn", domain = c(-2.4, 10.2)) |> 
  fmt_number(added_run_value_speed, decimals = 1) |> 
  cols_move_to_start(name_full) |> 
  cols_label(name_full = "Name", runner_id = "", added_run_value_speed = "Total Value Added")

gtsave(bottom_run_values_speed, "bottom_run_values_speed.png")

top_run_values_no_speed <- player_run_values |> 
  arrange(desc(added_run_value_no_speed)) |> 
  slice_head(n = 5) |> 
  select(-added_run_value_speed) |> 
  gt() |> 
  tab_header(title = md("**Highest Run Values From Extra Base Attempts**"),
             subtitle = "Ignoring Sprint Speed, MLB, 2025") |> 
  gt_theme_538() |> 
  gt_fmt_mlb_headshot(runner_id) |> 
  data_color(columns = added_run_value_no_speed, palette = "RdYlGn", domain = c(-2.4, 10.6)) |> 
  fmt_number(added_run_value_no_speed, decimals = 1) |> 
  cols_move_to_start(name_full) |> 
  cols_label(name_full = "Name", runner_id = "", added_run_value_no_speed = "Total Value Added")

gtsave(top_run_values_no_speed, "top_run_values_no_speed.png")

bottom_run_values_no_speed <- player_run_values |> 
  arrange(added_run_value_no_speed) |> 
  slice_head(n = 5) |> 
  select(-added_run_value_speed) |> 
  gt() |> 
  tab_header(title = md("**Lowest Run Values From Extra Base Attempts**"),
             subtitle = "Ignoring Sprint Speed, MLB, 2025") |> 
  gt_theme_538() |> 
  gt_fmt_mlb_headshot(runner_id) |> 
  data_color(columns = added_run_value_no_speed, palette = "RdYlGn", domain = c(-5.3, 10.2)) |> 
  fmt_number(added_run_value_no_speed, decimals = 1) |> 
  cols_move_to_start(name_full) |> 
  cols_label(name_full = "Name", runner_id = "", added_run_value_no_speed = "Total Value Added")

gtsave(bottom_run_values_no_speed, "bottom_run_values_no_speed.png")

     