###Code to check tempres and move csv to relevant folders
##Rosie Day-Reader


# Define the folder path and file extension
folder_path <- "C:/Users/Kirsty/Documents/ARTwarp/artwarp-stable-1/artwarp-stable-1/Pelagic_ARTwarp_run"
file_extension <- ".csv"  # Change this to your desired file extension

# Get a list of files with the specified file extension in the folder
file_list <- list.files(path = folder_path, pattern = paste0(".*", file_extension), full.names = TRUE)

# Function to calculate the most common time difference for a given CSV file
calculate_most_common_time_diff <- function(file) {
  df <- read.csv(file)  # Read the CSV file
  time_diff <- diff(df$Time..ms.)  # Calculate the time differences
  most_common_time_diff <- names(sort(table(time_diff), decreasing = TRUE)[1])  # Find the most common difference
  return(most_common_time_diff)
}


# Loop through the list of CSV files
for (file in file_list) {
  most_common_diff <- calculate_most_common_time_diff(file)
  
  # Create a folder based on the most common difference
  output_folder <- file.path(folder_path, "output", most_common_diff)
  dir.create(output_folder, recursive = TRUE, showWarnings = FALSE)
  
  # Copy the CSV file to the corresponding folder
  file.copy(file, file.path(output_folder, basename(file)))
  
  cat("File", file, "has been copied to", output_folder, "\n")
}

