# Exam 01: Part 2
# Name: Maria Eraj Stephan E. Tongco
# Date: 2025-09-19

# load function 
source("https://raw.githubusercontent.com/brisneve/generate_abudance_data/main/generate_abundance_data_05.R") 
# Insert your SAIS ID No. to generate simulated data
generate_abundance_data('10113439')

# Define 20 distinct species
species <- paste("Species", 1:20)
# Generate abundance counts across 10 transects (random values 0–50 individuals)
set.seed(123) # reproducibility
abundance_matrix <- matrix(
  sample(0:50, 20 * 10, replace = TRUE),  # 20 species × 10 transects
  nrow = 20,
  ncol = 10
)

# Convert to data frame
abundance_data <- data.frame(Species = species, abundance_matrix)
# Rename transect columns
colnames(abundance_data)[-1] <- paste("Transect", 1:10)
# Preview the dataset
print("Head of abundance dataset:")
print(head(abundance_data))
# Rename transect columns
colnames(abudance_data)[-1] <- paste("Transect", 1:10)
# Preview the first few rows of the dataset
print("Head of abundance dataset:")
print(head(abudance_data)) 

# Check number of rows (species)
nrow(abundance_data)
# Check number of columns (1 species column + 10 transect columns)
ncol(abundance_data)
# View all 20 rows
print(abundance_data)

# --- Question 1: Which transect had the highest total abundance of fish species? ---
# Calculate total abundance per transect
total_abundance <- colSums(abundance_data[ , -1])
# Print total abundance of all transects
print("Total abundance per transect:")
print(total_abundance)
# Identify the transect with highest total abundance
highest_transect <- names(total_abundance)[which.max(total_abundance)]
highest_value <- max(total_abundance)
cat("Transect with the highest total abundance is", highest_transect,
    "with", highest_value, "individuals.\n")

# --- Question 2: Which transect had the lowest species richness? (number of distinct species) ---
# Calculate species richness per transect (count species > 0)
species_richness <- colSums(abundance_data[ , -1] > 0)
# Print richness of all transects
print("Species richness per transect (number of species present):")
print(species_richness)
# Identify the transect with lowest richness
lowest_transect <- names(species_richness)[which.min(species_richness)]
lowest_value <- min(species_richness)
cat("Transect with the lowest species richness is", lowest_transect,
    "with", lowest_value, "species present.\n")

# --- Question 3: Which transect had species diversity closest to the average across all transects? ---
# Load vegan for Shannon diversity
if(!require(vegan)) install.packages("vegan", dependencies = TRUE)
library(vegan)
# Compute Shannon diversity index for each transect
diversity_values <- apply(abundance_data[ , -1], 2, function(x) diversity(x, index = "shannon"))
# Print diversity of all transects
print("Shannon diversity per transect:")
print(diversity_values)
# Calculate average diversity across transects
avg_diversity <- mean(diversity_values)
cat("Average Shannon diversity across transects:", avg_diversity, "\n")
# Find transect closest to the average
closest_transect <- names(diversity_values)[which.min(abs(diversity_values - avg_diversity))]
closest_value <- diversity_values[closest_transect]
cat("Transect with diversity closest to the average is", closest_transect,
    "with diversity", closest_value, "\n")
cat("Transect with diversity closest to the average is", closest_transect,
    "with Shannon index =", round(closest_value, 3),
    " (average =", round(avg_div, 3), ").\n")

# --- Question 4: Which transects had total abundance above the average value? ---
# Calculate total abundance per transect (sum across species)
total_abundance <- colSums(abundance_data[ , -1])
# Print total abundance of each transect
print("Total abundance per transect:")
print(total_abundance)
# Calculate the average total abundance
avg_abundance <- mean(total_abundance)
cat("Average total abundance across transects:", avg_abundance, "\n")
# Identify transects with total abundance above the average
above_avg_transects <- names(total_abundance[total_abundance > avg_abundance])
cat("Transects with total abundance above the average:", paste(above_avg_transects, collapse = ", "), "\n")

# --- Question 5: What is the average species diversity for transects with total abundance below the average? ---
# Total abundance per transect
total_abundance <- colSums(abundance_data[, -1])
# Average total abundance
avg_abundance <- mean(total_abundance)
# Identify transects with total abundance below average
below_avg_transects <- names(total_abundance[total_abundance < avg_abundance])
cat("Transects with below-average abundance:", paste(below_avg_transects, collapse = ", "), "\n")
# Calculate Shannon diversity for each transect
shannon_diversity <- apply(
  abundance_data[, -1],
  2,
  function(x) {
    p <- x / sum(x)
    -sum(p[p > 0] * log(p[p > 0]))
  }
)
# Average species diversity for below-average transects
avg_diversity_below_avg <- mean(shannon_diversity[below_avg_transects])
cat("Average species diversity for transects with below-average abundance:", avg_diversity_below_avg, "\n")

# --- Question 6: Which fish species had an abundance > 10 in both Transect 1 and Transect 2? --- 
# Subset data for Transect 1 and Transect 2 using correct column names
transect1 <- abundance_data[["Transect 1"]]
transect2 <- abundance_data[["Transect 2"]]
# Logical condition (greater than 10 in both transects)
species_condition <- (transect1 > 10) & (transect2 > 10)
# Extract species names that satisfy the condition
species_gt10_both <- abundance_data$Species[species_condition]
# Print results
cat("Species with abundance > 10 individuals/m^2 in both Transect 1 and Transect 2:\n")
print(species_gt10_both)

# --- Question 7: Which fish species were present in Transect 3 but absent in transect 4? --- 
# Subset data for Transect 3 and Transect 4
transect3 <- abundance_data[["Transect 3"]]
transect4 <- abundance_data[["Transect 4"]]
# Logical condition (present in 3 but absent in 4)
species_condition <- (transect3 > 0) & (transect4 == 0)
# Extract species names
species_present3_absent4 <- abundance_data$Species[species_condition]
# Print results
cat("Species present in Transect 3 but absent in Transect 4:\n")
print(species_present3_absent4) 

# --- Question 8: Which fish species had the highest abundance across all transects? ---
# Sum abundance across all transects for each species
species_total_abundance <- rowSums(abundance_data[, -1])
# Combine with species names for clarity
species_abundance_summary <- data.frame(
  Species = abundance_data$Species,
  TotalAbundance = species_total_abundance
)
# Print full table of species abundances
print(species_abundance_summary)
# Identify species with the highest abundance
max_species <- species_abundance_summary$Species[which.max(species_total_abundance)]
max_value <- max(species_total_abundance)
# Print result
cat("Fish species with the highest abundance across all transects:", max_species, 
    "with a total abundance of", max_value, "\n")

# --- Question 9: Which fish species were found least frequently in Transect 10? ---
# Extract Transect 10 abundances
transect10_values <- abundance_data[["Transect 10"]]
# Create a data frame for clarity
transect10_summary <- data.frame(
  Species = abundance_data$Species,
  Abundance_Transect10 = transect10_values
)
# Print full table
cat("All species abundances in Transect 10:\n")
print(transect10_summary)
# Find minimum abundance
min_value <- min(transect10_summary$Abundance_Transect10)
# Identify species with the minimum abundance
least_frequent_species <- transect10_summary$Species[transect10_summary$Abundance_Transect10 == min_value]
# Print results
cat("\nFish species found least frequently in Transect 10 (abundance =", min_value, "):\n")
print(least_frequent_species) 

# --- Question 10: How many species in Transect 5 had an abundance higher than the mean abundance across all transects? ---
# Calculate mean abundance across all transects
mean_abundance_all <- mean(as.matrix(abundance_data[, -1]))
# Extract Transect 5 abundances
transect5_values <- abundance_data[["Transect 5"]]
# Identify species with abundance greater than overall mean
species_above_mean <- abundance_data$Species[transect5_values > mean_abundance_all]
# Count number of species
num_species_above_mean <- length(species_above_mean)
# Print results
cat("Number of species in Transect 5 with abundance higher than the mean across all transects:", num_species_above_mean, "\n")
cat("Species names:\n")
print(species_above_mean)


