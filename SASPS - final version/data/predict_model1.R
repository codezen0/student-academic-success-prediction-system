library(RWeka)
library(readr)

# Load dataset
df <- read_csv("training_dataset_no_gwa.csv")

# Convert to factor
df$academic_success <- as.factor(df$academic_success)

# Train C4.5
model1 <- J48(academic_success ~ . - student_id - gwa, data = df)

# Save model
saveRDS(model1, "model1_no_gwa.rds")
