# Load libraries
library(dplyr)
library(tidyr)

# Load data
features <- read.table("UCI HAR Dataset/features.txt", stringsAsFactors = FALSE)
activity_labels <- read.table("UCI HAR Dataset/activity_labels.txt", stringsAsFactors = FALSE)

X_train <- read.table("UCI HAR Dataset/train/X_train.txt")
y_train <- read.table("UCI HAR Dataset/train/y_train.txt")
subject_train <- read.table("UCI HAR Dataset/train/subject_train.txt")

X_test <- read.table("UCI HAR Dataset/test/X_test.txt")
y_test <- read.table("UCI HAR Dataset/test/y_test.txt")
subject_test <- read.table("UCI HAR Dataset/test/subject_test.txt")

# Merge data
X <- rbind(X_train, X_test)
y <- rbind(y_train, y_test)
subject <- rbind(subject_train, subject_test)

data <- cbind(subject, y, X)

# Add column names
colnames(X) <- features[,2]
colnames(y) <- "Activity"
colnames(subject) <- "Subject"

colnames(data) <- c("Subject", "Activity", features[,2])

# Extract mean and std
data <- data %>%
  select(Subject, Activity, contains("mean"), contains("std")) %>%
  select(-contains("meanFreq"))

# Label activities
data$Activity <- factor(data$Activity,
                        levels = activity_labels[,1],
                        labels = activity_labels[,2])

# Clean variable names
names(data) <- names(data) %>%
  gsub("\\(\\)", "", .) %>%
  gsub("-", "", .) %>%
  gsub("^t", "Time", .) %>%
  gsub("^f", "Frequency", .) %>%
  gsub("Acc", "Accelerometer", .) %>%
  gsub("Gyro", "Gyroscope", .) %>%
  gsub("Mag", "Magnitude", .) %>%
  gsub("BodyBody", "Body", .) %>%
  gsub("mean", "Mean", .) %>%
  gsub("std", "Std", .) %>%
  gsub("gravity", "Gravity", .) %>%     #  fix lowercase gravity
  gsub("angle", "Angle", .) %>%
  gsub("tBody", "TimeBody", .) %>%      #  fix AngletBody issue
  gsub("\\(", "", .) %>%
  gsub("\\)", "", .) %>%
  gsub(",", "", .)

# Create tidy dataset
tidy_data <- data %>%
  group_by(Subject, Activity) %>%
  summarise_all(mean)

# Export file
write.table(tidy_data, "tidy_dataset.txt", row.names = FALSE)