
schedule <- tibble::tibble(googlesheets4::read_sheet("https://docs.google.com/spreadsheets/d/1cnh-oipPjHPc6p5Hfq2941beWGHGe9roLdeJELerDCI/edit?gid=202501535#gid=202501535",
                          sheet = "Schedule for optimizing"))

students <- tibble::tibble(googlesheets4::read_sheet("https://docs.google.com/spreadsheets/d/1cnh-oipPjHPc6p5Hfq2941beWGHGe9roLdeJELerDCI/edit?gid=202501535#gid=202501535",
                          sheet = "Students")
)

preferences <- tibble::tibble(googlesheets4::read_sheet("https://docs.google.com/spreadsheets/d/1cnh-oipPjHPc6p5Hfq2941beWGHGe9roLdeJELerDCI/edit?gid=202501535#gid=202501535",
                          sheet = "Student Preferences")
)
############################################################
## Linear Timetabling with 0/2/3 Students per Chapter
############################################################

library(dplyr)
library(tidyr)
library(ompr)
library(ompr.roi)
library(ROI)
library(ROI.plugin.glpk)

############################################################
## INPUT DATA
############################################################

# schedule: day_id | date | type ("chapter"/"topic") | book | unit
# students: student_id | student_name | pair_id
# preferences: student_id | unit | weight (0,1,2,100)

schedule <- schedule %>% mutate(date = as.Date(date))
students <- students %>% group_by(pair_id) %>% mutate(pair_size = n()) %>% ungroup()

chapter_days <- schedule %>% filter(type == "chapter")
topic_days <- schedule %>% filter(type == "topic")
books <- unique(chapter_days$book)

full_pairs <- students %>%
  filter(pair_size == 2) %>%
  group_by(pair_id) %>%
  summarise(members = list(student_id), .groups = "drop")

singleton_ids <- students %>% filter(pair_size == 1) %>% pull(student_id)

############################################################
## Preference lookup
############################################################

pref_lookup <- preferences %>%
  inner_join(chapter_days, by = c("unit" = "unit")) %>%
  select(student_id, day_id, unit, weight)

zero_pref <- pref_lookup %>% filter(weight == 0)

############################################################
## BUILD MODEL
############################################################

model <- MIPModel() %>%
  
  # decision variables: x = student assigned to day
  add_variable(x[s,d], s = students$student_id, d = schedule$day_id, type = "binary") %>%
  
  # new: y = chapter day is “active” (1) or empty (0)
  add_variable(y[d], d = chapter_days$day_id, type = "binary") %>%
  
  # 0/2/3 students per chapter day
  add_constraint(sum_expr(x[s,d], s = students$student_id) >= 2 * y[d], d = chapter_days$day_id) %>%
  add_constraint(sum_expr(x[s,d], s = students$student_id) <= 3 * y[d], d = chapter_days$day_id) %>%
  
  # topic day size 1–2
  add_constraint(sum_expr(x[s,d], s = students$student_id) >= 1, d = topic_days$day_id) %>%
  add_constraint(sum_expr(x[s,d], s = students$student_id) <= 2, d = topic_days$day_id) %>%
  
  # exactly 2 chapters per student
  add_constraint(sum_expr(x[s,d], d = chapter_days$day_id) == 2, s = students$student_id) %>%
  
  # exactly 1 topic per student
  add_constraint(sum_expr(x[s,d], d = topic_days$day_id) == 1, s = students$student_id) %>%
  
  # chapters from different books
  add_constraint(sum_expr(x[s,d], d = chapter_days$day_id[chapter_days$book==b]) <= 1,
                 s = students$student_id, b = books) %>%
  
  # pair integrity for full pairs on topic days
  add_constraint(
    x[full_pairs$members[[p]][1], d] == x[full_pairs$members[[p]][2], d],
    p = seq_len(nrow(full_pairs)), d = topic_days$day_id
  ) %>%
  
  # at most one singleton per topic day
  add_constraint(sum_expr(x[s,d], s = singleton_ids) <= 1, d = topic_days$day_id) %>%
  
  # relaxed 0-preference: at most 1 zero-preference chapter per student
  add_constraint(
    sum_expr(x[s,d], d = zero_pref$day_id[zero_pref$student_id==s]) <= 1,
    s = students$student_id
  ) %>%
  
  # maximize preferences
  set_objective(
    sum_expr(pref_lookup$weight[p] * x[pref_lookup$student_id[p], pref_lookup$day_id[p]],
             p = seq_len(nrow(pref_lookup))),
    "max"
  )

############################################################
## SOLVE
############################################################

result <- solve_model(model, with_ROI(solver = "glpk"))
cat("Solver status:", result$status, "\n")
if (result$status != "optimal") warning("Solution may not be optimal!")

############################################################
## EXTRACT ASSIGNMENTS
############################################################

solution <- get_solution(result, x[s,d])

assignments <- solution %>%
  filter(value == 1) %>%
  select(student_id = s, day_id = d) %>%
  left_join(students, by = "student_id") %>%
  left_join(schedule, by = "day_id") %>%
  left_join(pref_lookup %>% select(student_id, day_id, preference_weight = weight),
            by = c("student_id","day_id")) %>%
  arrange(student_id, date) %>%
  group_by(student_id) %>%
  mutate(days_until_next = as.integer(lead(date) - date)) %>%
  ungroup() %>%
  arrange(date, student_name)

assignments
