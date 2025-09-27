# THIS IS AN R-script FOR CLUSTER ANALYSIS OF BINARY DATA
# Module 'Biogeography' (MOD002862)
# Philip.Pugh@aru.ac.uk (July 2023)
# Max Carter-Brown (September 2025)
# Test Script - "Cluster Analysis of Binary Data" (v.4)

# R will ignore all lines preceded by a hash-character - "#"
# This script is based on'ecol-dist' which reads matrices vertically
# It will cluster objects in Column 1 (not Row 1) of your Excel-CSV data
# As-is, it will load your data as a Excel-CSV file and create four 'objects' from your data:
# (1) "input_data"; (2) "aligned_data"; (3) "distance_matrix"; (4) "cluster_plot"

# 1: Optional, reset [clear the 'R' memory of any errors and chaff]
# careful doing this if you have other data in 'R' you want to keep!
# uncomment the next line to clear the 'R' memory
# rm(list=ls())

# 2: Load Packages
library(fossil) # for ecol.dist function

# 2.1 set your working directory (where your data file is)
# I'm on a Mac so I use the following command
setwd("~/Documents/ARU/ARU-life-sciences/biogeography/week2")
# If you are on a Windows PC you will need to change the "/" to "\"
# For some reason, windows separates file paths with backslashes
# 
# Change the working directory to the folder where your data file is located

# 3: Load File (e.g. "bunny_species" or "bunny_areas" as "input_data")
input_data <- read.csv("bunny_species.csv", header = TRUE, sep = ",")

# 4: Check data have loaded
# head shows the first six lines of your data file
head(input_data)

# 5: Check file (data frame) structure
# we have a 'data.frame' with 57 observations (rows) of 9 variables (columns)
str(input_data)

# 6: Remove column 1 for analysis
# using the syntax for data frames
# data frame name [rows, columns]
# here we want all rows (blank before the comma)
# and all columns except column 1 (-1 after the comma)
aligned_data <- input_data[, -1]
aligned_data

# Check row and column names
rownames(aligned_data)
colnames(aligned_data)

# 7: Create Distance Matrix
distance_matrix <- ecol.dist(aligned_data, method = sorenson, type = "dis")
distance_matrix

# 8: Construct Dendrogram with labels from (ignored) column 1
cluster_plot <- hclust(distance_matrix, method = "average")
plot(cluster_plot, labels = NULL)

# 9: Align Headings
plot(cluster_plot, hang = -1, cex = 1.0)

# to save images, either click export and save as image or
# use the following commands to save as a .png file
# the png() command opens the file
png("dendrogram.png", # file name
    width = 800, 
    height = 600)
plot(cluster_plot, hang = -1, cex = 1.0)
# the dev.off() command closes the file
dev.off()

# 10: Rotate Dendrogram
plot(as.dendrogram(cluster_plot), horiz = TRUE)


# Once you have run through the above, these are some things to try:
# 1. save the last plot as a .png file
# 2. run the script using "bunny_areas.csv", what's the difference?
# 3. can we transpose the data in R? (hint: ?t function)
# 4. does transposing work for both "bunny_species.csv" and "bunny_areas.csv"?
# 5. arrange both species & area clusters side by side (hint: ?par function)

# Over to you:
# - decide on your target taxon *this week*
# - begin collecting data
# - and...
# 6. run your own data through this script!

# END OF SCRIPT "Cluster Analysis of Binary Data"
