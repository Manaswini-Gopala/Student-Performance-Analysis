# Step one
# Load necessary libraries
library(tidyverse)
library(ggplot2)

# Load the data
data <- read.csv("Student_performance_data_.csv")

# View the structure of the dataset
str(data)

# Step two: Histograms
# Histogram for Age
ggplot(data, aes(x = Age)) +
  geom_histogram(bins = 20, fill = "skyblue", color = "black") +
  labs(title = "Distribution of Age", x = "Age", y = "Count") +
  theme_minimal()

# Histogram for StudyTimeWeekly
ggplot(data, aes(x = StudyTimeWeekly)) +
  geom_histogram(bins = 20, fill = "lightgreen", color = "black") +
  labs(title = "Distribution of Study Time per Week", x = "Hours per Week", y = "Count") +
  theme_minimal()

# Histogram for Absences
ggplot(data, aes(x = Absences)) +
  geom_histogram(bins = 20, fill = "lightcoral", color = "black") +
  labs(title = "Distribution of Absences", x = "Number of Absences", y = "Count") +
  theme_minimal()

# Histogram for GPA
ggplot(data, aes(x = GPA)) +
  geom_histogram(bins = 20, fill = "plum", color = "black") +
  labs(title = "Distribution of GPA", x = "GPA", y = "Count") +
  theme_minimal()

# (Optional) Histogram for GradeClass
ggplot(data, aes(x = GradeClass)) +
  geom_histogram(binwidth = 1, fill = "orange", color = "black", center = 0.5) +
  scale_x_continuous(breaks = 0:4) +
  labs(title = "Distribution of Grade Class", x = "Grade Class", y = "Count") +
  theme_minimal()

# Step three: Qualitative Variables
# Basic Pie Chart Function
plot_pie <- function(var, var_name) {
  tbl <- table(var)
  pie(tbl, main = paste("Pie Chart of", var_name), col = rainbow(length(tbl)))
}

# Pie Chart for Gender
plot_pie(data$Gender, "Gender")

# Pie Chart for Ethnicity
plot_pie(data$Ethnicity, "Ethnicity")

# Pie Chart for Parental Education
plot_pie(data$ParentalEducation, "Parental Education")

# Pie Chart for Tutoring
plot_pie(data$Tutoring, "Tutoring Support")

# Pie Chart for Parental Support
plot_pie(data$ParentalSupport, "Parental Support")

# Pie Chart for Extracurricular
plot_pie(data$Extracurricular, "Extracurricular Activities")

# Pie Chart for Sports
plot_pie(data$Sports, "Sports Participation")

# Pie Chart for Music
plot_pie(data$Music, "Music Participation")

# Pie Chart for Volunteering
plot_pie(data$Volunteering, "Volunteering")

# Step 4: Response Variable is Quantitative, so correlation matrix and scatter plots 
# Correlation matrix
# Load necessary library
install.packages("corrplot")
library(corrplot)

# Select quantitative variables
quantitative_vars <- data %>%
  select(Age, StudyTimeWeekly, Absences, GPA)

# Create correlation matrix
cor_matrix <- cor(quantitative_vars, use = "complete.obs")

# Visualize correlation matrix
corrplot(cor_matrix, method = "color", type = "upper", tl.cex = 0.8, addCoef.col = "black")

# Scatter Plots
# Scatter Plot: GPA vs Age
ggplot(data, aes(x = Age, y = GPA)) +
  geom_point(color = "blue") +
  geom_smooth(method = "lm", se = FALSE, color = "black") +
  labs(title = "GPA vs Age", x = "Age", y = "GPA") +
  theme_minimal()

# Scatter Plot: GPA vs StudyTimeWeekly
ggplot(data, aes(x = StudyTimeWeekly, y = GPA)) +
  geom_point(color = "green") +
  geom_smooth(method = "lm", se = FALSE, color = "black") +
  labs(title = "GPA vs Study Time Weekly", x = "Study Time per Week (hrs)", y = "GPA") +
  theme_minimal()

# Scatter Plot: GPA vs Absences
ggplot(data, aes(x = Absences, y = GPA)) +
  geom_point(color = "red") +
  geom_smooth(method = "lm", se = FALSE, color = "black") +
  labs(title = "GPA vs Absences", x = "Number of Absences", y = "GPA") +
  theme_minimal()

# Boxplots 
# Helper function for boxplots
plot_box <- function(var, var_name) {
  ggplot(data, aes(x = as.factor(var), y = GPA)) +
    geom_boxplot(fill = "lightblue") +
    labs(title = paste("GPA across", var_name), x = var_name, y = "GPA") +
    theme_minimal()
}

# Boxplot: GPA vs Gender
plot_box(data$Gender, "Gender")

# Boxplot: GPA vs Ethnicity
plot_box(data$Ethnicity, "Ethnicity")

# Boxplot: GPA vs ParentalEducation
plot_box(data$ParentalEducation, "Parental Education")

# Boxplot: GPA vs Tutoring
plot_box(data$Tutoring, "Tutoring")

# Boxplot: GPA vs ParentalSupport
plot_box(data$ParentalSupport, "Parental Support")

# Boxplot: GPA vs Extracurricular
plot_box(data$Extracurricular, "Extracurricular Activities")

# Boxplot: GPA vs Sports
plot_box(data$Sports, "Sports Participation")

# Boxplot: GPA vs Music
plot_box(data$Music, "Music Participation")

# Boxplot: GPA vs Volunteering
plot_box(data$Volunteering, "Volunteering")

# Linear regression:
# Load necessary library
library(tidyverse)

# First, make sure categorical variables are factors
data <- data %>%
  mutate(
    Gender = as.factor(Gender),
    Ethnicity = as.factor(Ethnicity),
    ParentalEducation = as.factor(ParentalEducation),
    Tutoring = as.factor(Tutoring),
    ParentalSupport = as.factor(ParentalSupport),
    Extracurricular = as.factor(Extracurricular),
    Sports = as.factor(Sports),
    Music = as.factor(Music),
    Volunteering = as.factor(Volunteering)
  )

# Fit the Linear Regression Model
model <- lm(GPA ~ Age + StudyTimeWeekly + Absences +
              Gender + Ethnicity + ParentalEducation +
              Tutoring + ParentalSupport + Extracurricular +
              Sports + Music + Volunteering, data = data)

# View the summary of the model
summary(model)
#The model explains about 95% of the variation in student GPA, suggesting a very strong fit.
