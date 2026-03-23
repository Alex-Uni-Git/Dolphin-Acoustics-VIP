#Set working directory
#PC users
setwd("C:/Users/Kirsty/Documents/ARTwarp/artwarp-stable-1/artwarp-stable-1")
#Mac users
#setwd("~/Documents/uni/VIP/ARTwarp/artwarp-stable-1")

#install.packages("R.matlab")
#install.packages("tidyverse")
#install.packages("writexl")
library(R.matlab)
library(tidyverse)
library(writexl)

### Make discovery curve

#Read table
MATLABoutput <- readMat("ARTwarp95FINAL.mat")
str(MATLABoutput)

#Extract DATA
DATA <- MATLABoutput$DATA

#Convert into an R data frame
DATA <- as.data.frame(MATLABoutput$DATA)

#Transpose table
DATA_transposed <- as.data.frame(t(DATA))

write_xlsx(DATA_transposed, "PC-VP95-DTW3-pelagic-ARTwarp-run1-all-RESULTS-correct.xlsx")

#Remove single whistle categories
DATA_filtered <- DATA_transposed %>%
  group_by(category) %>%
  filter(n() > 1) %>%
  ungroup()

# Categories that were deleted (had only one observation)
deleted_categories <- DATA_transposed %>%
  group_by(category) %>%
  filter(n() == 1) %>%
  pull(category) %>%
  unique()

#Make dataframe for discovery curve
DATA_DC <- tibble(
  species = "Pseudorca",
  category = DATA_filtered$category,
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
write_xlsx(DATA_DC, "nw-VP95-DTW3-ARTwarp-run-DC.xlsx")

####
######
#####
## code to match first run to second run
######
######
######
###Plot reference contours

#Read table
MATLABoutput <- readMat("ARTwarp95FINAL.mat")
str(MATLABoutput)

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

#Remove single whistle catagories
#cols_to_remove <- as.character(deleted_categories)
#NET.weight.filtered <- NET.weight[, !colnames(NET.weight) %in% cols_to_remove, drop = FALSE]
#write_csv(Weight_DF, "NW-VP95-DTW3-ARTwarp-REFERENCE-CONTOURS.csv")

cols_to_remove <- as.character(deleted_categories)
NET.weight.filtered <- NET.weight[, !colnames(NET.weight) %in% cols_to_remove, drop = FALSE]
write_csv(NET.weight.filtered, "NW-VP95-DTW3-ARTwarp-REFERENCE-CONTOURS.csv")

############
#at this point go back to MATLAB and navigate to code_to_extract_loaded_contours and open it
#In line 3 within data=load(…) write the file you are processing results for
#save and then press run

#open the files 'contourMatrix' and 'categoryLabels' and save them to artwarp-stable-1 as .mat files

#Load files and convert to R data frame
contourMatrix <- readMat("contourMatrix_NW_RUN.mat")
contourMatrix <- as.data.frame(contourMatrix$contourMatrix, check.names = FALSE)

categoryLabels <- readMat("categoryLabels_NW_RUN.mat")
categoryLabels <- as.data.frame(categoryLabels$categoryLabels)
categoryLabels_transposed <- as.data.frame(t(categoryLabels))
str(categoryLabels_transposed)

#Make the category labels the column headings
colnames(contourMatrix) <- categoryLabels_transposed
library(tibble)
contourMatrix <- as_tibble(contourMatrix, .name_repair = "minimal")

###Save the data used to plot reference contours
write_csv(contourMatrix, "NW-VP95-DTW3-ARTwarp-INPUT-CONTOURS.csv")

###### CODE TO PLOT REFERENCE CONTOURS FIGURES AND ALL CONTOUR FIGURES
#### BY Rosie Day (crdd), Emily McCloskey (egm25) and Amelia Goetz(ag410)

#All files necessary for the analysis are loaded into R.
ref <- read.table("NW-VP95-DTW3-ARTwarp-REFERENCE-CONTOURS.csv", header=T, sep="," )
allcont<-read.table("NW-VP95-DTW3-ARTwarp-INPUT-CONTOURS.csv", header=T, sep=",")

str(ref)

###Add a time variable:
# number of rows-1*0.01  ( the number of rows minus 1)
#ref$time <- c(seq(from = 0, to = 2.08, by = 0.01))
#allcont$time<- c(seq(from = 0, to = 2.48, by = 0.01))

#Edited code:
ref$time <- c(seq(from = 0, to = 8.8, by = 0.01))
allcont$time<- c(seq(from = 0, to = 8.8, by = 0.01))

##### install needed packages
#install.packages("ggpubr")
#install.packages("readr")
#install.packages("ggplot2")
#install.packages("tidyverse")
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
                 "x51","x52","x53","x54","x55","x56","x57","x58","x59")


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
    geom_line(data = ref, aes(x = time, y = frequency), color = "blue", size = 1.5) +
    labs(x = "Time (s)", y = "Frequency (kHz)") +
    xlim(0, 2.5) +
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


########################################################################
### Code to just plot refernce contours
### Figure facet-wrapped by category so each box of figure represents one reference category

ggplot(tidyref) +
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


##########################################################################
#### code to plot the reference contours and input contours
#install.packages("patchwork")
library(patchwork)
# Combine the plots into a single panel
panel_plot2 <- wrap_plots(plot_list2, ncol = 10)  # Adjust ncol as needed

# Display the panel
print(panel_plot2)
#blue = reference contour, each black line is an individual input contour






