# Q3 Stat tests

library(ggplot2)

setwd("/Users/christian/Desktop/DSC CourseP")
df <- read.csv("star_classification.csv")

# Clean data (remove crazy outliers)
df_clean <- df[
  df$u > 10 & df$u < 30 &
    df$g > 10 & df$g < 30 &
    df$redshift >= 0 & df$redshift < 5,
]

df_clean <- na.omit(df_clean)

# Boxplots
ggplot(df_clean, aes(x = class, y = u)) +
  geom_boxplot() +
  ggtitle("u Brightness by Class (cleaned)")

ggplot(df_clean, aes(x = class, y = g)) +
  geom_boxplot() +
  ggtitle("g Brightness by Class (cleaned)")

# KS test
galaxy <- df_clean$redshift[df_clean$class == "GALAXY"]
star <- df_clean$redshift[df_clean$class == "STAR"]

ks.test(galaxy, star)

# The KS test compares two distributions by measuring the maximum difference
# between them
# Source: SciPy Documentation
#(https://docs.scipy.org/doc/scipy/reference/generated/scipy.stats.kstest.html)

# Chi-square test

# Create categories
df_clean$u_group <- cut(df_clean$u, breaks = 4)

# Table
table_data <- table(df_clean$u_group, df_clean$class)

print(table_data)

# Remove empty rows
table_data <- table_data[rowSums(table_data) > 0, ]

# Run test
chisq.test(table_data)

# The chi-square test determines whether there is a significant relationship
# between two categorical variables
# Source: Penn State STAT 200
# (https://online.stat.psu.edu/stat200/lesson/8/8.1)