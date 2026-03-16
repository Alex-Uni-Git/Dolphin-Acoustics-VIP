############################
##### Discovery Curves #####
############################
# Script by Tom Jenks 28/1/2026
# This script is designed to be run as part of the ARTwarp workflow process and
# would replace Step 4 and 5 in the "Processing ARTwarp results handbook" PDF.

# But it can run with any type of discovery curve data really

# It assumes you have completed step 3 and have a data structure that has the following
# columns:
# name | category | match | ref_run_cat

# name = file name
# category = the category the whistle was placed in after the first ARTwarp run
# match = the % match that was used to place the whistle in that category
# ref_run_cat = the category the whistle was placed in in the second ARTwarp run

# You may have some variation of this file structure, perhaps just the reference
# category and filename - as long as you have a column that lists the category
# results from the run you want to graph - then that's okay

# I have gone through and put a generic term for the dataframe that will hold
# this data. Wherever you see the following, you should change the name to your
# dataframe:
# DATAFRAME

setwd("~/Documents/uni/VIP/ARTwarp/artwarp-stable-1/northwestern-run1/other-northwestern-run-things")
DATAFRAME <- read.csv("PC-VP96-DTW3-northwestern-matched-categories-run1-run2.csv")

# This script will assume we are wanting to see the discovery curve of ref_run_cat

# Install required packages
#install.packages("ggplot2")
#install.packages("tidyverse")
#install.packages("viridis")
#install.packages("dplyr")

# Load them if you already have them
library("ggplot2")
library("tidyverse")
library("viridis")
library("dplyr")


##################################################################################
# I will first run through a singular discovery curve and then I will scale this #
# up to 100 discovery curves that we will plot simulatenously                    #
##################################################################################

# We want to evaluate if we have captured the entire whistle repertoire.
# To do this, we make discovery curves that is number of whistles evaluated on 
# the x axis against number of unique categories observed on the y axis
# We hope it levels out.

# So, we will take the data that shows us what categories whistles ended up in
# after the second run in a RANDOM ORDER:
Discovery_Curve_Data <- as.data.frame(sample(DATAFRAME$category))
colnames(Discovery_Curve_Data) <- "ref_run_cat"

# How many whistles do you have?
Num_Whistles <- nrow(Discovery_Curve_Data)
# It's good to have a mental note of this:
Num_Whistles

# Now, we essentially, row-by-row cumulatively evaluate whether the category
# name we are seeing is a category we have seen before or not

# For this we need a new column to store that information
Discovery_Curve_Data$Num_Cats <- NA
# We need an object to store that data
Category_Names <- NA
# We need a cumulative category counter
Cumulative_Counter <- 0

# Then we can loop through each row, checking whether the category name we see
# is in the Category_Names object
# If NO:
    # Then we add 1 to our cumulative counter and put that number in the Num_Cats column
    # We add the category name to our vector
    # Move to next row
# If YES
    # Then we add 0 to our cumulative counter
    # Move to next row

# Alright, below is a loop which will run that
for(i in 1:Num_Whistles){
  # Get the category name
  x <- Discovery_Curve_Data$ref_run_cat[i]
  
  # Evaluate if that name has already been seen
  if(x %in% Category_Names){ # YES
    
    # Add our current cumulative counter number into the row
    Discovery_Curve_Data$Num_Cats[i] <- Cumulative_Counter
    
  } else { # NO:
    
    # Add the category name to the vector
    Category_Names <- c(Category_Names, x)
    # Increase the cumulative counter by 1
    Cumulative_Counter <- Cumulative_Counter + 1
    # Store this updated count into the row
    Discovery_Curve_Data$Num_Cats[i] <- Cumulative_Counter
  }
}
Discovery_Curve_Data

# Great, now we can plot this
ggplot(Discovery_Curve_Data, aes(x = 1:Num_Whistles, y = Num_Cats)) +
  geom_line(na.rm = TRUE, linewidth = 1) +
  # scale_x_continuous(limits = c(0, 700)) + # adusting these was helpful for me, but perhaps not for you
  # scale_y_continuous(limits = c(0, 90)) +  # adusting these was helpful for me, but perhaps not for you
  theme_minimal() +
  theme(
    legend.position = "none",
    title = element_text(size = 11)
  ) +
  labs(
    title = "Insular Pseudorca crassidens Discovery Curve",
    x = "Number of Whistles",
    y = "Number of Unique Categories"
  )

## Now we see how that works - we can embed this within a loop that runs 100 times ##
# To do this I'll create a "master table" that can store the Num_Cats data output
# for each of the 100 runs - then at the end just plot once
Discovery_Curve_Data_MASTER <- data.frame(matrix(NA, nrow = Num_Whistles, ncol = 100))
colnames(Discovery_Curve_Data_MASTER) <- paste0("Run_", 1:100)

# Run the data 100 times, storing the output of the Num_Cats results into our
# master table
for(Run_Num in 1:100){
  # Randomly sample the ref_run result data
  Discovery_Curve_Data <- as.data.frame(sample(DATAFRAME$category))
  colnames(Discovery_Curve_Data) <- "ref_run_cat"
  Discovery_Curve_Data <- Discovery_Curve_Data %>% 
    filter(!ref_run_cat == "Other")
  Discovery_Curve_Data$Num_Cats <- NA
  
  # Reset loop vectors
  Category_Names <- NA
  Cumulative_Counter <- 0
  
  # Run the loop
  for(i in 1:nrow(Discovery_Curve_Data)){
    x <- Discovery_Curve_Data$ref_run_cat[i]
    
    # Evaluate if that name has already been seen
    if(x %in% Category_Names){ # YES
      
      # Add our current cumulative counter number into the row
      Discovery_Curve_Data$Num_Cats[i] <- Cumulative_Counter
      
    } else { # NO:
      
      # Add the category name to the vector
      Category_Names <- c(Category_Names, x)
      # Increase the cumulative counter by 1
      Cumulative_Counter <- Cumulative_Counter + 1
      # Store this updated count into the row
      Discovery_Curve_Data$Num_Cats[i] <- Cumulative_Counter
    }
  }
  
  # Extract the Num_cats column into the master dataframe:
  Discovery_Curve_Data_MASTER[, Run_Num] <- Discovery_Curve_Data$Num_Cats
  
}
Discovery_Curve_Data_MASTER

# I want to take the mean number of unique categories found at each row so I can
# plot all 100 lines onto the same plot with some reduced alpha and then plot
# the "mean line" on top of that:
Discovery_Curve_Data_MASTER$Num_Cat_Mean <- NA
for(i in 1:nrow(Discovery_Curve_Data_MASTER)){
  Discovery_Curve_Data_MASTER$Num_Cat_Mean[i] <- mean(as.numeric(Discovery_Curve_Data_MASTER[i, 1:100]))
}
Discovery_Curve_Data_MASTER

# To plot this all on one graph we need to convert this to the long format
# First add in a Step column to use as a base x value for plotting:
Discovery_Curve_Data_MASTER$Step <- 1:nrow(Discovery_Curve_Data_MASTER)

# Then convert this to the long format:
Discovery_Master_Long <- Discovery_Curve_Data_MASTER %>%
  select(-Num_Cat_Mean) %>%  # drop the mean value as we don't need this to be transformed into long format data
  pivot_longer(
    cols = starts_with("Run_"),
    names_to = "Run",
    values_to = "Num_Cats"
  )
Discovery_Master_Long

# Set the plot
ggplot() +
  # Plot all of the separate run data
  geom_line(
    data = Discovery_Master_Long,
    aes(x = Step, y = Num_Cats, group = Run),
    alpha = 0.3,       # controls the opacity
    colour = "purple", # pick whatever colour you want
    linewidth = 0.5
  ) +
  # Add on the mean data separately
  geom_line(
    data = Discovery_Curve_Data_MASTER,
    aes(x = Step, y = Num_Cat_Mean),
    colour = "black",
    linewidth = 2
  ) +
  # Scales
  scale_x_continuous(expand = c(0.01,0)) +
  scale_y_continuous(limits = c(0,35), expand = c(0.01,0)) +
  # Figure titles
  labs(
    title = "Stenella Discovery Curve",
    x = "Number of Whistles",
    y = "Number of Unique Categories"
  ) +
  theme(
    plot.background = element_rect(fill = 'white'),
    panel.background = element_rect(fill = "white", colour = NA),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    
    # No legend
    legend.position = "none",
    
    # Remove axes lines
    axis.line = element_line(color = "black", size = 1),
    axis.ticks = element_line(color = "black", size = 0.6),
    axis.text = element_text(color = "black", size = 25),
    axis.title = element_text(color = "black", size = 35, face = "bold"),
    plot.title = element_blank(),
    
    # Edit axes text    
    axis.text.y = element_text(size = 10, colour = "black"),
    axis.title.y = element_text(size = 15),
    axis.text.x = element_text(size = 10, colour = "black"),
    axis.title.x = element_text(size = 15)
  )

# Click on the "Zoom" button above the plot to see this not exceed the plotting
# boundaries. 

