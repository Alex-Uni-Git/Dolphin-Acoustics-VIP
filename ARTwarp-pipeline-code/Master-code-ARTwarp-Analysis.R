############### ARTwarp Master code script
####### Rosie Day-Reader, Emily McCloskey and Tom Jenks
### Compiled by Rosie Day-Reader 
###########################################################################

#Set working directory
#PC users
#setwd("C:/Users/Kirsty/Documents/ARTwarp/artwarp-stable-1/artwarp-stable-1")
setwd("C:/Users/chris/OneDrive - University of St Andrews/PhD/Chapter-1-ARTwarp manuscript/ANALYSIS-PIPELINE-TESTING")

#install.packages("R.matlab")
#install.packages("tidyverse")
#install.packages("writexl")
library(R.matlab)
library(tidyverse)
library(writexl) # :) cora woz ere
library(writecsv)

#################################################################################
################################################################################
############# save the DATA results from run 1
#Read table
MATLABoutput <- readMat("ARTwarp95FINAL-DTW3-1800-contours.mat")
str(MATLABoutput)

#Extract DATA
DATA <- MATLABoutput$DATA

#Convert into an R data frame
DATA <- as.data.frame(MATLABoutput$DATA)

#Transpose table
DATA_transposed <- as.data.frame(t(DATA))

### convert list columns to chatacters
DATA_transposed[] <- lapply(DATA_transposed, function(x) {
  if (is.list(x)) sapply(x, toString) else x
})

### save as a csv
write.csv(DATA_transposed, "Run1-ARTwarp95FINAL-DTW3-1800-contours-RESULTS.csv")

################################################################################
################################################################################
########## extract reference contours of first run 


#Extract weight from NET
str(MATLABoutput$NET)

#Extract NET
NET <- MATLABoutput$NET
str(NET)

#Convert into an R data frame
NET <- as.data.frame(MATLABoutput$NET)

#Extract weight matrix
NET.weight <- NET[[1]]$weight
colnames(NET.weight) <- as.character(seq_len(ncol(NET.weight)))

view(colnames)

NET.weight<-as.data.frame(NET.weight)

write_csv(NET.weight, "ARTwarp95FINAL-DTW3-1800-contours-REFERENCE-CONTOURS.csv")

################################################################################
################################################################################
#### split this into single csv for each reference contour

df<-read.csv("ARTwarp95FINAL-DTW3-1800-contours-REFERENCE-CONTOURS.csv", header=TRUE) # load csv from previous step

#lapply to make each coloumn into a vector

vector_list <- lapply(df, as.vector)

# Loop through each column, remove NA values, and save it as a separate CSV file
for (col_name in names(df)) {
  # Extract the column as a vector
  column_vector <- df[[col_name]]
  
  # Remove NA values from the vector
  column_vector <- column_vector[!is.na(column_vector)]
  
  # Convert the vector to a data frame and keep the original column name
  column_df <- data.frame(column_vector)
  names(column_df) <- col_name
  
  # Define the file name
  file_name <- paste0(col_name, ".csv")
  
  # Save the data frame as a CSV file
  write.csv(column_df, file = file_name, row.names = FALSE)
}


################################################################################
################################################################################
############## GO BACK TO MATLAB#############

##### at this point go back to MATLAB and navigate to code_to_extract_loaded_contours
#### and open it 
#In line 3 within data=load(…) write the file you are processing results for   
#save and then press run

#open the files 'contourMatrix' and 'categoryLabels' and save them to artwarp-stable-1 as .mat files

#Load files and convert to R data frame
contourMatrix <- readMat("contourMatrix.mat")
contourMatrix <- as.data.frame(contourMatrix$contourMatrix, check.names = FALSE)

categoryLabels <- readMat("categoryLabels.mat")
categoryLabels <- as.data.frame(categoryLabels$categoryLabels)
categoryLabels_transposed <- as.data.frame(t(categoryLabels))
str(categoryLabels_transposed)

#Make the category labels the column headings
colnames(contourMatrix) <- categoryLabels_transposed
library(tibble)
contourMatrix <- as_tibble(contourMatrix, .name_repair = "minimal")

###Save the data used to plot reference contours
write_csv(contourMatrix, "ARTwarp95FINAL-DTW3-1800-contours-REFERENCE-CONTOURS-INPUT-CONTOURS.csv")

################################################################################
################################################################################

## RUN THE REFERENCE CONTOURS IN ARTWARP AND DO THE NEXT PART WITH THOSE RESULTS

################################################################################
################################################################################
############# save the DATA results from run 2
#Read table
MATLABoutput2 <- readMat("1800-Sarasota-VP95-DTW3-ref-contours-all-ARTwarp95-DTW2-FINAL.mat")
str(MATLABoutput2)

#Extract DATA
DATA <- MATLABoutput2$DATA

#Convert into an R data frame
DATA <- as.data.frame(MATLABoutput2$DATA)

#Transpose table
DATA_transposed <- as.data.frame(t(DATA))

### convert list columns to chatacters
DATA_transposed[] <- lapply(DATA_transposed, function(x) {
  if (is.list(x)) sapply(x, toString) else x
})

## remove the X and .ctr from the name column
DATA_transposed$name <- gsub("^X|\\.ctr$", "", DATA_transposed$name)

### save as a csv
write.csv(DATA_transposed, "Run2-1800-Sarasota-VP95-DTW3-ref-contours-all-ARTwarp95-DTW2-FINAL-RESULTS.csv")

#################################################################################
################################################################################
###### Code to match the second run to the 1st run 

#Next, all files necessary for the analysis are loaded into R.
df1 <- read.table("Run1-ARTwarp95FINAL-DTW3-1800-contours-RESULTS.csv", header=T, sep="," ) # add the results from run1
df2<-read.table("Run2-1800-Sarasota-VP95-DTW3-ref-contours-all-ARTwarp95-DTW2-FINAL-RESULTS.csv", header=T, sep=",")# add the results from run2 (ref run) -the previous step

#### make variables into factors
df1$category<-as.factor(df1$category)
df2$name<-as.factor(df2$name)

# Make sure dplyr is loaded
library(dplyr)

# Join based on df1$category and df2$name--> get the referecne contour run category to match the input category from the first run
df1_updated <- df1 %>%
  left_join(df2 %>% select(name, category), by = c("category" = "name")) %>%
  rename(`ref.run.cat` = category.y) #%>%


# make a map
df1_map <- df1 %>%
  left_join(df2 %>% select(name, category), by = c("category" = "name")) %>%
  rename(`ref.run.cat` = category.y) %>%
select(category = category, match, `ref.run.cat`)

### save as a csv
write.csv(df1_updated,"Sarasota-VP5-DTW3-VP95-DTW2-1800-contours-joined-RESULTS.csv")
write.csv(df1_map, "Sarasota-VP5-DTW3-VP95-DTW2-1800-contours-matched-categories.csv")

###############################################################################
###############################################################################
##### Match the input contours from run 1 to the categories they are in run 2
df_map <- read.csv("Sarasota-VP5-DTW3-VP95-DTW2-1800-contours-matched-categories.csv")#list of categories  contains coloumns named category (categories from run 1), ref-run-cats (matching categories from run2)"
df_data <- read.csv("ARTwarp95FINAL-DTW3-1800-contours-REFERENCE-CONTOURS-INPUT-CONTOURS.csv")     # input contours of 1st runcolumns named by category1


df_map <- unique(df_map)## remove the duplicated categories from df_map
df_map$category1 <- as.character(df_map$category) ## change category1 to a character 



orig_names <- names(df_data)## make a list of the names from df_data
clean_names <- sub("^X", "", orig_names)       # remove leading X
clean_names <- sub("\\..*$", "", clean_names) # remove .anything suffix

lookup <- setNames(df_map$ref.run.cat, df_map$category1) # match the categorie3s between the two runs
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
write.csv(df_data, "VP95-DTW3VP95-DTW2-1800-contours-matched-Run2-cat-INPUT-CONTOURS.csv", row.names = FALSE)
cat("\n✅ Output saved: csv2_renamed.csv\n")

################################################################################
################################################################################
#Remove single whistle categories
DATA <- read.csv("Sarasota-VP5-DTW3-VP95-DTW2-1800-contours-joined-RESULTS.csv") # run 1 categories is title and run 2 categories is ref.run.cat


DATA_filtered <- DATA %>% 
  group_by(ref.run.cat) %>%
  filter(n() > 1) %>%
  ungroup()

# Categories that were deleted (had only one observation)
deleted_categories <- DATA %>%
  group_by(ref.run.cat) %>%
  filter(n() == 1) %>%
  pull(ref.run.cat) %>%
  unique()
deleted_categories

write.csv("sarasora-VP95-DTW3-VP95-DTW2-ARTwarp-run-single-removed.csv")
###############################################################################
###############################################################################
## get reference contours from run 2

#Extract weight from NET
str(MATLABoutput2$NET)

#Extract NET
NET <- MATLABoutput2$NET
str(NET)

#Convert into an R data frame
NET <- as.data.frame(MATLABoutput2$NET)

#Extract weight matrix
NET.weight <- NET[[1]]$weight
colnames(NET.weight) <- as.character(seq_len(ncol(NET.weight)))

view(colnames)

NET.weight<-as.data.frame(NET.weight)

write_csv(NET.weight, "Sarasota-vp95-DTW3-vp95-dtw2-1800-contours-REFERENCE-CONTOURS.csv")


###############################################################################
###############################################################################
###############################################################################
#Make dataframe for discovery curve to make discovery curve in matlab

DATA_DC <- tibble(
  species = "Tursiops", #write the species name
  category = DATA_filtered$ref.run.cat, 
  random_value = runif(nrow(DATA_filtered))
)

#Order data by the random value
DATA_DC <- DATA_DC %>% 
  arrange(random_value)

#Make category a numeric value 
DATA_DC <- DATA_DC %>% 
  mutate(category = as.numeric(as.character(category)))

#Save this dataframe as an excel workbook
###Use the format ‘species-vigilance#-timewarping#-location/extrainfo-ARTwarp-DC’
###E.g. 'pc-VP96-DTW3-VIP-TRAINING-DC.xlsx'
write_xlsx(DATA_DC, "sarasora-VP95-DTW3-VP95-DTW2-ARTwarp-run-DC.xlsx")

###############################################################################
###############################################################################
###############################################################################
# make discovery curve in R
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

#But this can be run with the DATA_filtered dataframe produced above 

# You may have some variation of this file structure, perhaps just the reference
# category and filename - as long as you have a column that lists the category
# results from the run you want to graph - then that's okay

# I have gone through and put a generic term for the dataframe that will hold
# this data. Wherever you see the following, you should change the name to your
# dataframe:e
DATAFRAME<-(read.table("sarasora-VP95-DTW3-VP95-DTW2-ARTwarp-run-single-removed.csv", header=T, sep=",")) #if you use your own csv
  DATAFRAME<-DATA_filtered
# This script will assume we are wanting to see the discovery curve of ref_run_cat

# Install required packages
install.packages("ggplot2")
install.packages("tidyverse")
install.packages("viridis")
install.packages("dplyr")

# Load them if you already have them
library("ggplot2")
library("tidyverse")
library("viridis")
library("dplyr")
library("ggpubr")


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
Discovery_Curve_Data <- as.data.frame(sample(DATAFRAME$ref.run.cat)) #to randomly shuffle
#Discovery_Curve_Data <- as.data.frame(DATAFRAME$ref_run_cat) #this is to use the order in the file itself
colnames(Discovery_Curve_Data) <- "ref.run.cat"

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
##### run until here and move onto the loop that will do it 100 times 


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
  x <- Discovery_Curve_Data$ref.run.cat[i]
  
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

#### save if you want too
write.csv(Discovery_Curve_Data, "sarasora-VP95-DTW3-VP95-DTW2-ARTwarp-run-single-removed-DC-count.csv")


###############################################################################
###############################################################################
#### ONLY USE THIS SMALL SECTION IF YOU WANT TO ADD EXTRA INFORMATION ON YOUR CURVE#
#### numbers where encounters or years start in the input whisltes
###  x_positions <- c(35, 37, 96, 336, 342,
###  567, 628, 647, 665, 709, 782, 792,
###  855, 971, 1006, 1009, 1218, 1236, 1232, 1240,3,74,111,314,349,662,687,932)
###
###
### make rectanlges behind the DC for each year/enounter - need to give the co-oridinates for each rectangle
### shade = data.frame(x1=c(1,3,74,111,314,349,662,687,932), x2=c(3,74,111,314,349,662,687,932,1235), y1=c(0,0,0,0,0,0,0,0,0), y2=c(80,80,80,80,80,80,80,80,80))
### load colour palette
### install.packages("MetBrewer")
###
### devtools::install_github("BlakeRMills/MetBrewer")
### library("MetBrewer")
###
### met.brewer(name="Isfahan2", n=9, type="continuous")
### adda group column 
### shade$group <- factor(seq_len(nrow(shade)))
###
###############################################################################
################################################################################

# Great, now we can plot this
ggplot(Discovery_Curve_Data, aes(x = 1:Num_Whistles, y = Num_Cats)) +
  geom_line(na.rm = TRUE, linewidth = 1) +
  # scale_x_continuous(limits = c(0, 700)) + # adusting these was helpful for me, but perhaps not for you
  # scale_y_continuous(limits = c(0, 90)) +  # adusting these was helpful for me, but perhaps not for you
  theme_bw() +
  theme(
    legend.position = "none",
    title = element_text(size = 30),
    axis.text=element_text(size=20)
  ) +
  #code to add veritical lines at start of encounters/years
  geom_vline(xintercept = x_positions,
             color = "blue",
             linetype = "dashed")+
  labs(
    title = "D.delphis Discovery Curve",
    x = "Number of Whistles",
    y = "Number of Unique Categories"
  )+
  #if you want to add rectangles behind the DC to indicate encounters or years
  geom_rect(data=shade, 
              mapping=aes(xmin=x1, xmax=x2, ymin=y1, ymax=y2, fill=group),inherit.aes = FALSE,alpha=0.5)+
  scale_fill_manual(values = MetBrewer::met.brewer("Cross", 9))+
  geom_line(na.rm = TRUE, linewidth = 1) 

####### code to save figure 
ggsave( width=18,
       height=12,
       device='png', #type of file
       dpi=300, 
       filename="sarasora-VP95-DTW3-VP95-DTW2-ARTwarp-run-single-removed-DC.png" # name of file
)

###################################################################
## Now we see how that works - we can embed this within a loop that runs a number of tiumes times ##
### code to make all the plots be on one window 
#par(mfrow=c(3,3))

# To do this I'll create a "master table" that can store the Num_Cats data output
# for each of the 100 runs - then at the end just plot once
Discovery_Curve_Data_MASTER <- data.frame(matrix(NA, nrow = Num_Whistles, ncol = 30))
colnames(Discovery_Curve_Data_MASTER) <- paste0("Run_", 1:30)# here you can change how many lines it makes 

# Run the data 100 times, storing the output of the Num_Cats results into our
# master table
for(Run_Num in 1:30){#you can change here how many DCs are made
  # Randomly sample the ref_run result data
  Discovery_Curve_Data <- as.data.frame(sample(DATAFRAME$ref.run.cat))
  colnames(Discovery_Curve_Data) <- "ref.run.cat"
  Discovery_Curve_Data <- Discovery_Curve_Data %>% 
    filter(!ref.run.cat == "Other")
  Discovery_Curve_Data$Num_Cats <- NA
  
  # Reset loop vectors
  Category_Names <- NA
  Cumulative_Counter <- 0
  
  # Run the loop
  for(i in 1:nrow(Discovery_Curve_Data)){
    x <- Discovery_Curve_Data$ref.run.cat[i]
    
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
  Discovery_Curve_Data_MASTER$Num_Cat_Mean[i] <- mean(as.numeric(Discovery_Curve_Data_MASTER[i, 1:30]))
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
    linewidth = 1
  ) +
  
  # Scales
  scale_x_continuous(limits=c(0,1500),expand = c(0.01,0)) +
  scale_y_continuous(limits = c(0,120), expand = c(0.01,0)) +
  # Figure titles
  labs(
    #title = "Stenella Discovery Curve",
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
    axis.title = element_text(color = "black", size = 16),
    plot.title = element_blank(),
    
    # Edit axes text    
    axis.text.y = element_text(size = 14, colour = "black"),
    axis.title.y = element_text(size = 16),
    axis.text.x = element_text(size = 14, colour = "black"),
    axis.title.x = element_text(size = 16)
  )

# Click on the "Zoom" button above the plot to see this not exceed the plotting
# boundaries. 

####### code to save figure 
ggsave(dc1000, width=18,
       height=12,
       device='png', 
       dpi=300, 
       filename="Sarasora-VP95-DTW3-VP95-DTW2-ARTwarp-run-single-removed-DC-Mean.png" # name of file
)


### if you make multiple DC you can name each by placing a name befire the plot code 
#e.g.DCfulldataset<-ggplot()+ ....

#########
# code to plot all dc on one
ggarrange(dc50, dc100, dc300, dc500, dc1000,
          labels = c("50","100","300","500","1000"),
          font.label=list(size=22,face="bold"),hjust = -3,
          ncol = 3, nrow = 2)

### save the image
ggsave(width=22,
       height=14,
       device='png', 
       dpi=300, 
       filename="ALL-subsample-VP95-DTW3-VP95-DTW2_100_DC.png" # name of file
)



################################################################################
################################################################################
################################################################################
###### CODE TO PLOT REFERENCE CONTOURS FIGURES AND ALL CONTOUR FIGURES 
#### BY Rosie Day (crdd), Emily McCloskey (egm25) and Amelia Goetz(ag410) 

#First, the working directory is set.
setwd("C:/Users/chris/Documents/R/ARTWARP-sarasota-ref-contours-run/OCT-25-REDO")



#Next, all files necessary for the analysis are loaded into R.

ref <- read.table(" Sarasota-vp95-DTW3-vp95-dtw2-1800-contours-REFERENCE-CONTOURS.csv", header=T, sep="," ) #the reference contours from run 2 
allcont<-read.table("VP95-DTW3VP95-DTW2-1800-contours-matched-Run2-cat-INPUT-CONTOURS.csv", header=T, sep=",")

###Add a time variable:
# number of rows-1*0.01  ( the number of rows minus 1)
ref$time <- c(seq(from = 0, to = 2.45,by = 0.01))
allcont$time<- c(seq(from = 0, to = 2.47, by = 0.01))

##### isntall needed packages
install.packages("ggpubr")
install.packages("readr")
install.packages("ggplot2")
install.packages("tidyverse")
library(readr)
library(ggplot2)
library(tidyverse)
library("ggpubr")


###'Tidying' refB df to create a new df with columns 'time', 'category' and 'frequency' 
### refB currently has code where each column = frequency outputs from one reference category
### By altering df allows easier manipulation to produce figure


tidyref <- ref %>%
  pivot_longer(!time, names_to = "category", values_to = "frequency") %>%
  filter(is.nan(frequency) == FALSE) %>%  # Filter out NaN values
  mutate(category = factor(category, levels = unique(category))) %>%  # Convert category to factor
  arrange(category)

tidyrefall <- allcont %>%
  pivot_longer(!time, names_to = "category", values_to = "frequency") %>%
  filter(is.nan(frequency) == FALSE) %>%  # Filter out NaN values
  mutate(category = factor(category, levels = unique(category))) %>%  # Convert category to factor
  arrange(category)

############ Code to make figure where all contours in a category are plotted together
##'Tidying' refB df to create a new df with columns 'time', 'category' and 'frequency' 

#### make a list of the columns you want to plot (the names of the refernce contours) 
column_list <- c("x1","x2","x3","x4","x5","x6","x7","x8","x9","x10",
                 "x11","x12","x13","x14","x15","x16","x17","x18","x19","x20",
                 "x21","x22","x23","x24","x25","x26","x27","x28","x29","x30",
                 "x31","x32","x33","x34","x35","x36","x37","x38","x39","x40",
                 "x41","x42","x43","x44","x45","x46","x47","x48","x49","x50",
                 "x51","x52","x53","x54","x55","x56","x57","x58","x59","x60",
                 "x61","x62","x63","x64","x65","x66","x67")


# Create an empty list to store results
result_list <- list()

# Loop through the prefixes for the individual contours
for(prefix in column_list) {
  contour_DF <- allcont %>% 
    select(time, matches(paste0("^", prefix, "(\\.\\d+)?$")))
  # Assign the dataframe to a variable in the global environment
  assign(paste0(prefix, "_df"), contour_DF, envir = .GlobalEnv)
}

#loop through the reference contours
for(prefix in column_list) {
  ref_DF <- ref %>% 
    select(time, matches(paste0("^", prefix, "(\\.\\d+)?$")))
  # Assign the dataframe to a variable in the global environment
  assign(paste0(prefix, "_ref"), ref_DF, envir = .GlobalEnv)
}
################################################################
plot_list <- list()  # To store the plots
####### r a loop of code to plot ONLY reference contours
for (prefix in column_list) {
  
  # Step 2: Dynamically select and tidy the reference dataframe
  ref <- get(paste0(prefix, "_ref")) %>%
    pivot_longer(!time, names_to = "category", values_to = "frequency") %>%
    filter(!is.nan(frequency)) %>%  # Filter out NaN values
    mutate(category = factor(category, levels = unique(category))) %>%
    arrange(category)
  
  # Step 3: Generate the plot
  plot <- ggplot(ref) +
    geom_line(aes(x = time, y = frequency, group = category),size=1) +
    xlim(0, 2.5) +
    scale_y_continuous(
      limits = c(3500, 25000),  # Custom y-axis limits in Hz (look at the length of the longest whistle/the range of frequencies and ensure limits are large enough)
      labels = function(x) x / 1000  # Convert Hz to kHz
    ) +
    theme(legend.position = "none") +  # Remove the legend
    ggtitle(prefix) +# Add title with the prefix
    theme(axis.title.x = element_blank(), axis.title.y = element_blank(),
          plot.title = element_text(size = 8))
  
  
  
  # Step 4: Save the plot to the list
  plot_list[[prefix]] <- plot
}

####################################################################
# Loop through the prefixes to process data and generate plots of all contours and the reference contour
plot_list2 <- list()  # To store the plots

for (prefix in column_list) {
  #Step 1: Dynamically select and tidy the dataframe for the category
  df <- get(paste0(prefix, "_df")) %>%
    pivot_longer(!time, names_to = "category", values_to = "frequency") %>%
    filter(!is.nan(frequency)) %>%  # Filter out NaN values
    mutate(category = factor(category, levels = unique(category))) %>%
    arrange(category)
  
  # Step 2: Dynamically select and tidy the reference dataframe
  ref <- get(paste0(prefix, "_ref")) %>%
    pivot_longer(!time, names_to = "category", values_to = "frequency") %>%
    filter(!is.nan(frequency)) %>%  # Filter out NaN values
    mutate(category = factor(category, levels = unique(category))) %>%
    arrange(category)
  
  # Step 3: Generate the plot
  plot <- ggplot(df) +
    geom_line(aes(x = time, y = frequency, group = category)) +
    geom_line(data = ref, aes(x = time, y = frequency), color = "blue", size = 1) + 
    labs(x = "Time (s)", y = "Frequency (kHz)") + 
    xlim(0, 1.7) +
    scale_y_continuous(
      limits = c(3500, 25000),  # Custom y-axis limits in Hz
      labels = function(x) x / 1000  # Convert Hz to kHz
    ) +
    theme(legend.position = "none") +  # Remove the legend
    ggtitle(prefix)  # Add title with the prefix
  
  # Step 4: Save the plot to the list
  plot_list2[[prefix]] <- plot
}

# Optional: Print all the plots
print(plot_list2)

##########################################################################
#### code to plot the reference contours and input contours
#install.packages("patchwork")
library(patchwork)
# Combine the plots into a single panel
panel_plot2 <- wrap_plots(plot_list, ncol = 5)  # Adjust ncol as needed

# Display the panel
print(panel_plot2)
#blue = reference contour, each black line is an individual input contour  

ggsave(width=18,
       height=12,
       device='png', 
       dpi=300, 
       filename="Sarasota-STW-5-indiv-Subsamples-OG-ARTwarp-95-DTw3-ref-cont.png") # name of file_

################################################################################
################################################################################
# Code to plot all reference contours including single whistle categories from run 2
ref2<-read.table("Sarasota-vp95-DTW3-vp95-dtw2-1800-contours-REFERENCE-CONTOURS.csv")

###Add a time variable:
# number of rows-1*0.01  ( the number of rows minus 1)
ref$time <- c(seq(from = 0, to = 2.45,by = 0.01))

###'Tidying' refB df to create a new df with columns 'time', 'category' and 'frequency' 
### refB currently has code where each column = frequency outputs from one reference category
### By altering df allows easier manipulation to produce figure
tidyref2 <- ref2 %>%
  pivot_longer(!time, names_to = "category", values_to = "frequency") %>%
  filter(is.nan(frequency) == FALSE) %>%  # Filter out NaN values
  mutate(category = factor(category, levels = unique(category))) %>%  # Convert category to factor
  arrange(category)

### Code to just plot refernce contours
### Figure facet-wrapped by category so each box of figure represents one reference category 

ggplot(tidyref2) +
  geom_line(aes(x=time, y=frequency)) +
  labs( x = "Time (s)", y = "Frequency (kHz)") + 
  xlim(0, 1.3)+
  scale_y_continuous(
    limits = c(3500, 25000),  # Custom y-axis limits in Hz
    labels = function(x) x / 1000) + # Convert Hz to kHz
  theme(legend.position="none")+ #remove the legend
  facet_wrap(~category,ncol=10 ) # this makes the figure have multiple columns and you can alter 

#code to save the image
ggsave(
  width=22,
  height = 16, 
  device='png', #type of image
  dpi=300, "PC-VP96-DTW3-VIP-TRAINING-ARTwarp-RC-PLOT.png" # name of file
)


###########################################################
##code to save all graphs individually 
for (prefix in column_list) { 
  ggsave(filename = paste0(prefix, "_sa-sl-VP95DTW3-VP95DTW2-ref-run-plot.png"), plot = plot_list[[prefix]])
}


view(tidyref)


### plotting just reference contours

library(ggplot2)
library(dplyr)
library(purrr)

# Get unique categories
categories <- unique(tidyref$category)

# Loop over each category and save a plot
for(cat in categories){
  
  p <- ggplot(filter(tidyref, category == cat)) +
    geom_line(aes(x = time, y = frequency), color = "red", size = 0.65) +
    labs(x = "Time (s)", y = "Frequency (kHz)") +
    xlim(0, 2.8) +
    scale_y_continuous(
      limits = c(0, 48000),
      labels = function(x) x / 1000
    ) +
    theme(legend.position = "none")
  
  ggsave(
    filename = paste0("sa-sl-VP95DTW3-VP95DTW2-ref-run-ref_", cat, ".png"),
    plot = p,
    width = 6,
    height = 4,
    dpi = 300
  )
}


######

