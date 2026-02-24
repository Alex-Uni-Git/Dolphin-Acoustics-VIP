### code to match the input contours from run1 to the category they end up in after run 2
#### Rosie Day



#setwd("C:/Users/chris/OneDrive - University of St Andrews/PhD/Chapter2-delphis repertoire/October-redo/matching-input-cont-test")
setwd("C:/Users/Kirsty/Documents/ARTwarp/artwarp-stable-1/artwarp-stable-1/Attempt1_pelagic")

# Read CSV files
df_map <- read.csv("PC-VP95-DTW3-pelagic-matched-categories-run1-run2.csv")#list of categories  contains coloumns named category1 (categories from run 1), category (matching categories from run2)
df_data <- read.csv("PC-VP95-DTW3-pelagic-run1-ARTwarp-inputcontours.csv")     # input contours of 1st runcolumns named by category1


df_map <- unique(df_map)## remove the duplicated categories from df_map
df_map$category1 <- as.character(df_map$category1) ## change category1 to a character 

orig_names <- names(df_data)## make a list of the names from df_data
clean_names <- sub("^X", "", orig_names)       # remove leading X
clean_names <- sub("\\..*$", "", clean_names) # remove .anything suffix

lookup <- setNames(df_map$category, df_map$category1) # match the categorie3s between the two runs
new_names <- lookup[clean_names]

names(df_data) <- new_names

# Diagnostics
unmatched <- clean_names[is.na(new_names)]
if(length(unmatched) > 0){
  cat("\n⚠️ WARNING: Some column names did not match any category1 value:\n")
  print(unique(unmatched))
} else {
  cat("\n✅ All columns successfully matched!\n")
}

# Save renamed file
write.csv(df_data, "csv2_renamed.csv", row.names = FALSE)
cat("\n✅ Output saved: csv2_renamed.csv\n")



