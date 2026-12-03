# Makes the fictional practice datasets in inst/app/practice/data/, one per
# test the app offers (the order of the Check Paper menu).
# The data are invented: simulated with a fixed seed, then rounded to the
# precision a questionnaire or task would give. Re-run from the package root:
#   Rscript data-raw/make-practice-data.R
# This script lives outside inst/app/ on purpose: it computes things, and the
# app itself contains no statistics. Keep the order of the random draws, or the
# files (and the practice answers) change.
# Every dataset is large enough to pass reprokit's disclosure check with room
# to spare: at least 20 per group or cell (non-empty chi-squared cells too) and
# at least 40 rows, so it also passes when the smallest safe group size is
# raised to 10. The checks at the end of this script stop it if one does not.

out <- file.path("inst", "app", "practice", "data")
dir.create(out, recursive = TRUE, showWarnings = FALSE)
set.seed(20261124)

clamp <- function(x, lower, upper) pmin(pmax(x, lower), upper)
ids <- function(prefix, n, width = 2L) {
  sprintf(paste0(prefix, "%0", width, "d"), seq_len(n))
}

write_data <- function(data, name) {
  utils::write.csv(data, file.path(out, name), row.names = FALSE)
}

# 1. Reading on paper or on screen: 60 students, 30 per condition
#    (independent-samples t-test).
medium <- rep(c("Paper", "Screen"), each = 30)
reading <- data.frame(
  student = ids("S", 60),
  medium = medium,
  age = sample(18:26, 60, replace = TRUE),
  comprehension = round(clamp(rnorm(60, ifelse(medium == "Paper", 13.5, 11.8), 3), 0, 20))
)
write_data(reading, "reading-medium.csv")

# 2. Face-memory training in developmental prosopagnosia: 40 adults, tested
#    before and after (paired-samples t-test).
before <- round(clamp(rnorm(40, 38, 6), 0, 72))
faces <- data.frame(
  participant = ids("DP", 40),
  age = sample(20:60, 40, replace = TRUE),
  face_memory_before = before,
  face_memory_after = round(clamp(before + rnorm(40, 4, 5), 0, 72))
)
write_data(faces, "face-memory-training.csv")

# 3. Loneliness among first-year students: 48 students, scale 1 to 7 whose
#    midpoint is 4 (one-sample t-test).
lonely <- data.frame(
  student = ids("L", 48),
  age = sample(18:22, 48, replace = TRUE),
  loneliness = round(clamp(rnorm(48, 4.5, 1.1), 1, 7), 1)
)
write_data(lonely, "first-year-loneliness.csv")

# 4. Anxiety programmes for young adolescents: 3 groups of 25 (one-way ANOVA).
programmes <- rep(c("CBT group", "Mindfulness", "Waiting list"), each = 25)
anxiety <- data.frame(
  pupil = ids("P", 75),
  programme = programmes,
  age = sample(12:15, length(programmes), replace = TRUE),
  anxiety_before = round(clamp(rnorm(75, 34, 7), 0, 60)),
  anxiety_after = round(
    clamp(rnorm(75, rep(c(24, 27, 32), each = 25), 7), 0, 60)
  )
)
write_data(anxiety, "school-anxiety-programmes.csv")

# 5. Night shifts and attention lapses: 2 x 2 design, 24 nurses per cell
#    (two-way ANOVA).
shift <- rep(c("Day shift", "Night shift"), each = 48)
coffee <- rep(rep(c("No coffee", "Coffee"), each = 24), times = 2)
mu <- 4 + 4 * (shift == "Night shift") - 1 * (coffee == "Coffee") -
  2.5 * (shift == "Night shift") * (coffee == "Coffee")
nurses <- data.frame(
  nurse = ids("N", 96),
  years_on_ward = sample(1:20, 96, replace = TRUE),
  shift = shift,
  caffeine = coffee,
  lapses = round(clamp(rnorm(96, mu, 2.5), 0, Inf))
)
write_data(nurses, "night-shift-attention.csv")

# 6. Sleep and perceived stress: 80 adults (Pearson correlation).
sleep <- round(clamp(rnorm(80, 7, 1), 4, 10), 1)
sleep_stress <- data.frame(
  adult = ids("A", 80),
  age = sample(20:65, 80, replace = TRUE),
  sleep_hours = sleep,
  stress = round(clamp(rnorm(80, 24 - 2.2 * (sleep - 7), 5), 0, 40))
)
write_data(sleep_stress, "sleep-stress.csv")

# 7. Practice hours and sight-reading: 80 music students (simple regression).
hours <- round(clamp(rnorm(80, 9, 3.5), 0.5, 25), 1)
music <- data.frame(
  student = ids("M", 80),
  years_of_lessons = sample(2:12, 80, replace = TRUE),
  practice_hours = hours,
  sight_reading = round(clamp(rnorm(80, 40 + 2.4 * hours, 9), 0, 100))
)
write_data(music, "practice-sight-reading.csv")

# 8. Job demands and burnout: 100 employees, three predictors (multiple
#    regression).
workload <- round(clamp(rnorm(100, 3.4, 0.8), 1, 5), 1)
autonomy <- round(clamp(rnorm(100, 3.2, 0.9), 1, 5), 1)
support <- round(clamp(rnorm(100, 3.5, 0.8), 1, 5), 1)
burnout_mean <- 2.6 + 0.55 * (workload - 3.4) - 0.3 * (autonomy - 3.2) -
  0.05 * (support - 3.5)
burnout <- data.frame(
  employee = ids("E", 100, 3L),
  workload = workload,
  autonomy = autonomy,
  support = support,
  burnout = round(clamp(rnorm(100, burnout_mean, 0.8), 1, 7), 1)
)
write_data(burnout, "job-demands-burnout.csv")

# 9. Stress, social support and wellbeing: 120 adults (moderation).
stress <- round(clamp(rnorm(120, 20, 6), 0, 40))
backing <- round(clamp(rnorm(120, 4.5, 1.1), 1, 7), 1)
wellbeing_mean <- 60 - 0.9 * (stress - 20) + 0.6 * (stress - 20) * (backing - 4.5)
wellbeing <- data.frame(
  participant = ids("W", 120, 3L),
  stress = stress,
  social_support = backing,
  wellbeing = round(clamp(rnorm(120, wellbeing_mean, 8), 0, 100))
)
write_data(wellbeing, "stress-support-wellbeing.csv")

# 10. Mindfulness, rumination and anxiety: 100 adults (simple mediation).
mindful <- round(clamp(rnorm(100, 3.8, 0.8), 1, 6), 1)
rumination <- round(clamp(rnorm(100, 3.6 - 0.5 * (mindful - 3.8), 0.7), 1, 5), 1)
anxiety_mean <- 12 + 4 * (rumination - 3.6) - 0.4 * (mindful - 3.8)
mediation <- data.frame(
  participant = ids("R", 100, 3L),
  mindfulness = mindful,
  rumination = rumination,
  anxiety = round(clamp(rnorm(100, anxiety_mean, 4), 0, 40))
)
write_data(mediation, "mindfulness-rumination-anxiety.csv")

# 11. Reminder texts and attendance: 160 students, 80 per reminder condition
#     (chi-squared test of independence, 2 x 2).
reminder <- rep(c("No reminder", "Reminder text"), each = 80)
attended <- c(rep(c("Attended", "Missed"), times = c(46, 34)),
              rep(c("Attended", "Missed"), times = c(60, 20)))
attendance <- data.frame(
  student = ids("T", 160, 3L),
  reminder = reminder,
  # the planned counts within each condition, in random order
  attendance = c(sample(attended[1:80]), sample(attended[81:160]))
)
write_data(attendance, "reminder-attendance.csv")

# 12. Choosing a study room: 120 students, three rooms (goodness of fit
#     against equal use).
rooms <- data.frame(
  student = ids("Q", 120, 3L),
  room = sample(rep(c("Library", "Atrium", "Basement"), times = c(52, 40, 28)))
)
write_data(rooms, "study-rooms.csv")

# Size checks: stop if a dataset is too small for the disclosure check at a
# threshold of 10 (twice the threshold in total, and every group or cell).
stopifnot(
  nrow(reading) >= 60, all(table(reading$medium) >= 20),
  nrow(faces) >= 40,
  nrow(lonely) >= 40,
  all(table(anxiety$programme) >= 20),
  all(table(nurses$shift, nurses$caffeine) >= 20),
  nrow(sleep_stress) >= 60, nrow(music) >= 60, nrow(burnout) >= 60,
  nrow(wellbeing) >= 60, nrow(mediation) >= 60,
  all(table(attendance$reminder, attendance$attendance) >= 20),
  all(table(rooms$room) >= 25)
)

files <- list.files(out, pattern = "\\.csv$")
cat("Wrote", length(files), "files to", out, "\n")
