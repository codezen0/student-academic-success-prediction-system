library(RWeka)
library(readr)

# Load dataset
df <- read_csv("training_dataset_gwa.csv")

df$academic_success <- as.factor(df$academic_success)

model2 <- J48(academic_success ~ . - student_id - admission_test_result - family_income - shs_grade, data = df)

saveRDS(model2, "model2_with_gwa.rds")
