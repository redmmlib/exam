library(tidyverse)
library(readxl)
library(purrr)

files <- list.files("data_raw", "\\.xlsx", full.names = TRUE)

df_files <- 
  map(
  files,
  ~ read_xlsx(.x, skip = 10) |>
    mutate(
      file_name = basename(.x)
    ) |>
    mutate(across(everything(), as.character))
  )


df_attendance <- bind_rows(df_files)

df_filename <- map_dfr(files, ~ read_xlsx(.x, skip = 1) |> 
                         mutate(
                           filename = basename(.x)
                         )) |> 
  select(session = `情報資源組織演習ＩＩ【図】`, filename) |> 
  filter(str_detect(session, "授業内"))


# check data

df_pre_exam_n <- df_attendance |> 
  rename(course = `# コース名`, 
         student_id = `# 番号`,
         student_name = `# 氏名`,
         submited = `# 提出日時`,
         n_submission = `# 回数`
  ) |> 
  select(filename, course, student_id, student_name) |> 
  left_join(df_filename, join_by(filename)) |> 
  filter(!session == "授業内試験")


df_exam_score <- df_exam |> bind_rows() |> 
  filter(`# 内部コースID`== 1658662) |> 
  rename(course = `# コース名`, 
         student_id = `# 学籍番号`,
         student_name = `# 氏名`,
         submited = `# 提出日時`,
         n_submission = `# 回数`,
         score = `# 最高点`
  ) |> 
  select(filename, course, student_id, student_name,
         submited, n_submission, score) |> 
  left_join(df_filename, join_by(filename)) |> 
  filter(session == "授業内試験") |> 
  rename(exam_score = score)
