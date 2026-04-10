library(tidyverse)

# Read data ONCE with consistent naming
students <- read_csv("data/student_info.csv", show_col_types = FALSE) |>
  rename(
    name               = Name,
    year_of_study      = `year of study`,
    major              = major,
    experience_level   = `level of programming experience (e.g. beginner, intermediate, advanced)`,
    prog_languages     = `programming languages (R, Python, Julia, etc.)`,
    research_interests = `research / academic interests`,
    group              = `Group number / name`,
    attended_jan30     = `attendance jan 30th`
  )

valid_levels <- c("beginner", "intermediate", "advanced")

##############################
# Distribution of research interests
##############################
students_interests <- students |>
  select(name, research_interests) |>
  separate_longer_delim(research_interests, delim = regex("[;/]")) |>
  mutate(research_interests = str_trim(str_to_lower(research_interests)))

students_interests |> 
  ggplot(aes(x = research_interests)) +
  geom_bar() +
  coord_flip() +
  labs(x = "Research Interests", y = "Count") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

##############################
# Average programming experience by group
##############################
students |>
  mutate(
    experience_level = str_trim(str_to_lower(experience_level)),
    experience_level = case_when(
      grepl("beginner|mid-beginner", experience_level, ignore.case = TRUE) ~ "beginner",
      grepl("intermediate", experience_level, ignore.case = TRUE) ~ "intermediate", 
      grepl("advanced", experience_level, ignore.case = TRUE) ~ "advanced",
      TRUE ~ NA_character_
    ),
    experience_level = factor(experience_level, levels = valid_levels, ordered = TRUE)
  ) |>
  group_by(group) |>
  ggplot(aes(x = group, y = as.numeric(experience_level))) + 
  geom_boxplot() +
  labs(x = "Group", y = "Experience Level", title = "Programming Experience by Group")

##############################
# Programming languages by group
##############################
students_languages <- students |>
  mutate(prog_languages = str_trim(str_to_lower(prog_languages))) |>
  filter(!is.na(prog_languages) & prog_languages != "") |>
  separate_longer_delim(prog_languages, delim = ",") |>
  mutate(language = str_trim(str_to_lower(prog_languages))) |>
  count(group, language, sort = TRUE)

students_languages |>
  ggplot(aes(x = reorder(language, n), y = n, fill = group)) +
  geom_col() +
  coord_flip() +
  labs(title = "Programming Languages by Group", x = "Language", y = "Count")

##############################
# Undergraduate vs Graduate programming experience
##############################
students_enhanced <- students |>
  mutate(
    # Fix student level - use correct column name
    student_level = case_when(
      grepl("freshman|sophomore|junior|senior|undergrad", year_of_study, ignore.case = TRUE) ~ "undergraduate",
      grepl("ms|master|phd|graduate|doctor", year_of_study, ignore.case = TRUE) ~ "graduate",
      TRUE ~ NA_character_
    ),
    # Fix experience level numeric conversion - use correct column name
    exp_num = case_when(
      grepl("beginner|mid-beginner", str_to_lower(str_trim(experience_level)), ignore.case = TRUE) ~ 1,
      grepl("intermediate", str_to_lower(str_trim(experience_level)), ignore.case = TRUE) ~ 2,
      grepl("advanced", str_to_lower(str_trim(experience_level)), ignore.case = TRUE) ~ 3,
      TRUE ~ NA_real_
    )
  )

students_enhanced |>
  filter(!is.na(student_level) & !is.na(exp_num)) |>
  group_by(student_level) |>
  summarise(
    avg_exp = mean(exp_num, na.rm = TRUE),
    count = n(),
    .groups = "drop"
  ) |>
  ggplot(aes(x = student_level, y = avg_exp, fill = student_level)) +
  geom_col() +
  geom_text(aes(label = paste0("n=", count)), vjust = -0.5) +
  labs(title = "Average Programming Experience: Undergrad vs Graduate")