rm(list=ls())

# Load the first .rda file
load("Data/1_experts/betadiv/pairwise_TD.rda")
pairwise_TD_KI <- pairwise_TD

# Load the second .rda file
load("E:/Manuscripts/1_3D_ecuador/taxonomic_diversity/pairwise_TD91.rda")
pairwise_TD_3D <- pairwise_TD91

# Assuming the variables stored in both files are the same, you can compare them
if (identical(pairwise_TD_KI, pairwise_TD_3D)) {
  print("The files are identical")
} else {
  print("The files are not identical")
}

# Compare the data frames with all.equal
comparison_result <- all.equal(pairwise_TD_KI, pairwise_TD_3D)

# Check the result
if (isTRUE(comparison_result)) {
  print("The files are equal")
} else {
  print(paste("The files are not equal. Differences:", comparison_result))
}

# If you want to inspect the comparison result for differences:
print(comparison_result)
