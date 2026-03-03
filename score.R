library(tidyverse)
library(arrow)
library(readxl)
library(purrr)
library(gt)
library(writexl)

# read data quiz ---------------------------------------------------------------

path_quiz <- list.files("data_raw/score","\\.xlsx", full.names = TRUE)

df_quiz <- imap(path_quiz, ~ read_xlsx(.x, skip = 8) |> 
                  mutate(
                    filename = basename(.x)
                  ))

df_filename <- map_dfr(path_quiz, ~ read_xlsx(.x, skip = 1) |> 
                         mutate(
                           filename = basename(.x)
                         )) |> 
  select(session = `情報資源組織演習ＩＩ【図】`, filename) |> 
  filter(str_detect(session, "^第\\d")) |> 
  mutate(
    session = str_replace_all(session, pattern = " ", replacement = "")
  ) |> 
  # mutate(
  #   session = factor(session, 
  #                    levels = c("第1回確認テスト1/2", "第1回確認テスト2/2",
  #                               "第2回確認テスト1/2", "第2回確認テスト2/2",
  #                               "第3回確認テスト1/2", "第3回確認テスト2/2",
  #                               "第4回確認テスト1/2", "第4回確認テスト2/2",
  #                               "第5回確認テスト1/2", "第5回確認テスト2/2",
  #                               "第6回確認テスト1/2", "第6回確認テスト2/2",
  #                               "第7回確認テスト1/2", "第7回確認テスト2/2",
  #                               "第8回確認テスト1/2", "第8回確認テスト2/2",
  #                               "第9回確認テスト1/2", "第9回確認テスト2/2",
  #                               "第10回確認テスト1/2", "第10回確認テスト2/2",
  #                               "第11回確認テスト1/2", "第11回確認テスト2/2",
  #                               "第12回確認テスト1/2", "第12回確認テスト2/2",
  #                               "第13回確認テスト1/2", "第13回確認テスト2/2"
  #                               
  #                               )
  #                    )
  # ) |> 
  arrange(session) |> 
  mutate(
    session_id = parse_number(session)
  )
  


# read data video view ----------------------------------------------------

path_vied_view <- list.files("data_raw/video_view","\\.xlsx", full.names = TRUE)

df_video_view <- imap(path_vied_view, ~ read_xlsx(.x, skip = 6) |> 
                  mutate(
                    filename = basename(.x)
                  ))

df_view_filename <- map_dfr(path_vied_view, ~ read_xlsx(.x, skip = 1) |> 
                         mutate(
                           filename = basename(.x)
                         )) |> 
  select(session = `情報資源組織演習Ｉ【図】（オンデマンド）`, sub_session = `...4`, filename) |> 
  mutate(
    session = paste(session, sub_session)
  ) |> 
  filter(str_detect(session, "オンデマンド動画")) |> 
  mutate(
    session = factor(session, 
                     levels = c("オンデマンド動画 第1回",
                                "オンデマンド動画 第2回",
                                "オンデマンド動画 第3回",
                                "オンデマンド動画 第4回",
                                "オンデマンド動画 第5回",
                                "オンデマンド動画 第6回"
                     )
    )
    
  ) |> arrange(session) |> 
  mutate(
    session_id = row_number()
  )


# clean data --------------------------------------------------------------

df_score <- df_quiz |> bind_rows() |> 
  filter(`# 内部コースID`== 1658665) |> 
  rename(course = `# コース名`, 
         student_id = `# 学籍番号`,
         student_name = `# 氏名`,
         submited = `# 提出`,
         submission_date = `# 提出日時`
  ) |> 
  select(filename, course, student_id, student_name,
         submited, submission_date, starts_with("# 得点")) |> 
  left_join(df_filename, join_by(filename)) |> 
  pivot_longer(cols = starts_with("# 得点"), names_to = "q_id") |> 
  mutate(
    q_id = str_remove(q_id, "# 得点1.")
  ) |> 
  rename(score = value) |>
  mutate(
    .by = c(session, student_id, student_name),
    total_score = sum(score, na.rm = TRUE)
  ) |> 
  arrange(session)

# df_score |>
#   distinct(student_id, session) |> count(student_id) |> view()

# score by student --------------------------------------------------------

df_by_student <- df_score |> 
  distinct(session, student_id, student_name, total_score) |> 
  mutate(
    .by = c(student_id, student_name),
    session_total = sum(total_score)
  ) |> 
  filter(!student_id == "20250015") |> 
  filter(str_detect(student_id, "X|[0-9]{7}")) |> 
  filter(!student_id == "20250015")

df_score <- df_by_student |> 
  distinct(student_id, student_name, session_total)

write_xlsx(df_score, "data/df_score.xlsx")

# write data --------------------------------------------------------------

write_parquet(df_by_student, "data/df_by_student.parquet")


df2 <- df_video_view |> bind_rows() |> 
  filter(`# 内部コースID`== 1658662) |> 
  rename(course = `# コース名`, 
         student_id = `# 学籍番号`,
         student_name = `# 氏名`,
         status = `# 状態`,
         view_time = `# 閲覧日時`,
         check = `# 確認`,
         check_time = `# 確認日時`
  ) |> 
  select(filename, course, student_id, student_name, status, 
         view_time, check, check_time) |> 
  left_join(df_view_filename, join_by(filename)) |> 
  # pivot_longer(cols = starts_with("# 得点"), names_to = "q_id") |> 
  # mutate(
  #   q_id = str_remove(q_id, "# 得点1.")
  # ) |> 
  arrange(session)


# longer ------------------------------------------------------------------

# 
# hms_to_seconds <- function(time_str) {
#   time <- lubridate::hms(time_str)
#   as.numeric(time)
# }
# 
# hms_to_minutes <- function(time_str) {
#   time <- lubridate::hms(time_str)
#   as.numeric(time) / 60
# }


total_score <- df1 |> summarise(
  .by = c(student_id, student_name, duration, submited, session, session_id),
  score = sum(value, na.rm = TRUE)
) |> 
  mutate(
    duration_sec = hms_to_seconds(duration) |> as.numeric(),
    duration_mint = hms_to_minutes(duration) |> as.numeric()
  ) |> 
  filter(submited == "提出済")

submission_rate <-
  df1 |> 
  # mutate(session = str_replace_all(session, pattern = " ", replacement = "")) |> 
  distinct(session, student_id, submited) |> 
  filter(!student_id %in% c("30695", "30857", "36772", "36777", "20250015")) |> 
  summarise(
    .by = c(session, submited),
    n = n()
  ) |> 
  pivot_wider(names_from = submited, values_from = n) |> 
  mutate(
    rate = 提出済 / (提出済 + 未提出)
  )
  

# plot --------------------------------------------------------------------

gt_submission <-
  submission_rate |> 
  gt() |> 
  fmt_percent(columns = rate, decimals = 0) |> 
  tab_header(title = "情報資源組織演習1の確認テスト",
             subtitle = "rateは提出率")

gt_score <-
total_score |>
  summarise(
    .by = session,
    # duration_median_sec = median(duration_sec, na.rm = TRUE),
    # duration_median_min = median(duration_mint, na.rm = TRUE),
    n = n(),
    min = min(score),
    median = median(score),
    max = max(score)
  ) |> 
  gt() |> 
  tab_header(title = "情報資源組織演習1の確認テストの得点",
             subtitle = "各数値は提出された得点のみで算出")

full_score <-
  total_score |> 
  filter(score == 10) |> 
  count(session, name = "n_full_score")
 
gt_full_score <- 
  total_score |> 
  summarise(
    .by = session,
    n = n()
  ) |> 
  left_join(full_score, join_by(session)) |> 
  summarise(
    .by = c(session, n, n_full_score),
    rate = n_full_score / n
  ) |> 
  gt() |> 
  tab_header(title = "情報資源組織演習1の確認テストの満点得点者数") |> 
  fmt_percent(columns = rate, decimals = 0)

plot_score_boxplot <-
  total_score |> 
  mutate(
    session = str_remove(session, "確認テスト")
  ) |> 
  distinct(student_id, session, score, session_id) |> 
  mutate(
    session = factor(session, 
                     levels = c("第1回1/2", "第1回2/2",
                                "第2回1/2", "第2回2/2",
                                "第3回1/2", "第3回2/2",
                                "第4回1/2", "第4回2/2",
                                "第5回1/2", "第5回2/2",
                                "第6回1/2", "第6回2/2",
                                "第7回1/2", "第7回2/2",
                                "第8回1/2", "第8回2/2",
                                "第9回1/2", "第9回2/2",
                                "第10回1/2", "第10回2/2"
                                
                     )
    )
  ) |> arrange(session) |> 
  ggplot(aes(x = session, y = score)) +
  geom_boxplot() +
  geom_point(aes(alpha = 0.2), 
             position = position_jitter(width = 0.3), 
             show.legend = FALSE) +
  labs(title = "情報資源組織演習1の確認テストの得点分布（箱ひげ図）",
       subtitle = "点は学生1名ずつの得点の目安を示す",
       caption = "点は見やすくするためややずらして表示",
       x = "Session",
       y = "Score") +
  theme_bw() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

plot_score_bar <-
  total_score |> 
  mutate(
    session = str_remove(session, "確認テスト")
  ) |> 
  distinct(student_id, session, score) |> 
  mutate(
    session = factor(session, 
                     levels = c("第1回1/2", "第1回2/2",
                                "第2回1/2", "第2回2/2",
                                "第3回1/2", "第3回2/2",
                                "第4回1/2", "第4回2/2",
                                "第5回1/2", "第5回2/2",
                                "第6回1/2", "第6回2/2",
                                "第7回1/2", "第7回2/2",
                                "第8回1/2", "第8回2/2",
                                "第9回1/2", "第9回2/2",
                                "第10回1/2", "第10回2/2"
                                
                     )
    )
  ) |> arrange(session) |> 
  ggplot(aes(x = score)) +
  geom_bar() +
  facet_wrap(~session) +
  scale_x_continuous(breaks = 0:10, limits = c(0, 11)) +
  labs(title = "情報資源組織演習1の確認テストの得点分布（棒グラフ）",
       x = "Score",
       y = "Count") +
  theme_bw()
  
  
  
showing_data <- list(
  gt_submission = gt_submission,
  gt_score = gt_score,
  gt_full_score = gt_full_score,
  plot_score_boxplot = plot_score_boxplot,
  plot_score_bar = plot_score_bar
)

write_rds(showing_data, "data/showing_data.rds")

