library(tidyverse)
library(arrow)
library(readxl)
library(purrr)
library(gt)

# read data exam ---------------------------------------------------------------

path_exam <- list.files("data_raw/exam","\\.xlsx", full.names = TRUE)

df_exam_file <- imap(path_exam, ~ read_xlsx(.x, skip = 8) |> 
                  mutate(
                    filename = basename(.x)
                  ))

df_filename <- map_dfr(path_exam, ~ read_xlsx(.x, skip = 1) |> 
                         mutate(
                           filename = basename(.x)
                         )) |> 
  select(session = `情報資源組織演習ＩＩ【図】`, filename) |> 
  filter(str_detect(session, "確認テスト"))

df_exam <- df_exam_file |> bind_rows() |> 
  filter(`# 内部コースID`== 1658665) |> 
  rename(course = `# コース名`, 
         student_id = `# 学籍番号`,
         student_name = `# 氏名`,
         submited = `# 提出`) |>
  
  select(filename, course, student_id, student_name,
         submited, score) |> 
  left_join(df_filename, join_by(filename)) |> 
  filter(!session == "確認テスト") |> 
  filter(str_detect(student_id, "X|[0-9]{7}")) |> 
  filter(!student_id == "20250015")

# clean data --------------------------------------------------------------

df_pre_exam_n <- df_exam |> 
  select(filename, course, student_id, student_name,
         submited)



df_exam_score <- df_exam |> bind_rows() |> 
  filter(`# 内部コースID`== 1658665) |> 
  rename(course = `# コース名`, 
         student_id = `# 学籍番号`,
         student_name = `# 氏名`,
         submited = `# 提出`,
         # n_submission = `# 回数`,
         score = `# 合計点`
  ) |> 
  select(filename, course, student_id, student_name,
         submited, score) |> 
  left_join(df_filename, join_by(filename)) |> 
  filter(session == "確認テスト") |> 
  rename(exam_score = score)

# write data --------------------------------------------------------------

write_parquet(df_exam_score, "data/df_total_exam.parquet")

write_parquet(df_pre_exam_n, "data/df_pre_exam_n.parquet")
