###################################################################################
###### CODE TO PLOT REFERENCE CONTOURS FIGURES AND ALL CONTOUR FIGURES 
#### BY Rosie Day (crdd), Emily McCloskey (egm25) and Amelia Goetz(ag410) 

#First, the working directory is set.
setwd("C:/Users/chris/Documents/R/ARTWARP-sarasota-ref-contours-run/OCT-25-REDO")
setwd("C:/Users/chris/OneDrive - University of St Andrews/PhD/Chapter2-delphis repertoire/October-redo")
#for emily
setwd("C:/Users/chris/Documents/emily")
#ukirsc chap 4
setwd("C:/Users/chris/Documents/R/Chapter_4_Biodiversity_turn_over/UKIRSC")


#Next, all files necessary for the analysis are loaded into R.

ref <- read.table("Sonar-experi-728-VP95-DTW3-VP95-DTW2-REF-Contours.csv", header=T, sep="," )
allcont<-read.table("NEAt_HWDT_1271_VP95-DTW3-VP95-DTW2-input-contours.csv", header=T, sep=",")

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
  ## VP95 DTW3 Sarasota Chapter 1
  column_list<-c("x1","x2","x3","x4","x5","x6","x7","x8","x9","x10",
                 "x11","x12","x13","x14","x15","x16","x17","x19","x20","x21",
                 "x22","x23","x24","x25","x26","x27","x28","x29","x30","x31",
                 "x32","x33","x34","x35","x36","x37","x38","x39","x40","x41",
                 "x42","x43","x44","x45","x46","x47","x48","x50","x51","x52",
                 "x54","x55","x56","x57","x58","x59","x60","x61","x62","x63",
                 "x65","x66","x68","x70","x71","x72","x73","x74","x75","x77",
                 "x79","x81","x83","x86","x87","x88","x89","x92","x93","x95",
                 "x96","x98","x100","x101","x104","x105","x106","x107","x108",
                 "x109","x110","x111","x112")
  ### VP95 dtw3- VP95 DTw2
  column_list<-c("x1","x2","x3","x4","x5","x6","x8","x9","x10","x11",
    "x12","x13","x14","x15","x16","x17","x18","x19","x21","x22",
    "x23","x25","x26","x27","x28","x29","x31","x32","x33","x34",
    "x35","x36","x37","x39","x41","x43","x45","x50","x51","x53",
    "x54","x55","x57","x58","x59","x61","x62","x63","x64","x67",
    "x68","x69","x70","x71","x72","x73","x74","x75","x76","x77",
    "x79")
  
  ##### D.delphis ARTwarp MASTS
  column_list<-c("x1", "x2", "x4", "x5", "x6", "x7", "x8", "x11", "x12", "x13", 
                 "x14", "x15", "x16", "x18", "x20", "x22", "x23", "x25", "x26", 
                 "x27", "x28", "x29", "x30", "x31", "x32", "x33", "x34", "x35", 
                 "x36", "x37", "x38", "x39", "x40", "x41", "x43", "x44", "x47",
                 "x48", "x49", "x50", "x51", "x52", "x53", "x54", "x56", "x57",
                 "x59", "x61", "x63", "x64", "x65", "x66", "x69", "x70", "x71",
                 "x72", "x73", "x76", "x77", "x78", "x79", "x80", "x81", "x83", 
                 "x84", "x85", "x86", "x88", "x91", "x95", "x97", "x98", "x101",
                 "x106", "x107", "x108", "x110", "x114", "x115")
  #single enc categories 
  column_list<-c("x1","x11","x12","x27","x34","x40","x41","x50","x52","x66","x83",
                 "x84","x98","x101","x110")
  # 15 or more encounter categories 
  column_list<-c("x2","x4","x25","x39")
  #emily
  column_list <- c("x1","x2","x3","x4","x5","x6","x7","x8","x9","x10",
                   "x11","x12","x13","x14","x16","x17","x19","x20",
                   "x21","x22","x23","x24","x27","x28","x29","x30",
                   "x31","x32","x34","x35","x36","x38","x39","x40",
                   "x41","x42","x43","x44","x45","x46","x47","x49",
                   "x51","x52","x53","x54","x55","x56","x57","x58","x59","x60",
                   "x61","x62","x63","x66","x67","x68","x69","x70",
                   "x71","x72","x73","x74","x76","x77","x79","x80",
                   "x81","x84","x85","x87","x88",
                   "x92","x94","x95","x96","x99","x100",
                   "x101","x102","x103","x104","x107","x109","x110",
                   "x111","x112","x114","x115","x116","x117","x119","x120",
                   "x121","x122","x126","x128","x129",
                   "x131","x133","x134","x138",
                   "x142",
                   "x152","x156","x158",
                   "x161","x163","x166","x167","x168","x169","x170")
  #####UKIRSC
  ### Experi-pre
  column_list <- c(
    "x31","x85","x118","x59","x76","x107","x119","x65","x1","x23",
    "x39","x91","x112","x41","x50","x62","x68","x3","x99","x115",
    "x17","x42","x45","x48","x63","x88","x100","x114","x2","x24",
    "x26","x29","x30","x54","x71","x73","x77","x87","x92","x96",
    "x98","x102","x116","x4","x12","x13","x15","x19","x20","x25",
    "x28","x37","x38","x43","x49","x57","x60","x61","x74","x90",
    "x93","x104","x109","x117","x122"
  )
  
  ### experi-cee- in shape order 
  column_list <- c(
    "x112","x23","x63","x107","x118","x45","x31","x41","x92","x12",
    "x68","x115","x43","x66","x65","x102","x3","x17","x20","x90",
    "x119","x60","x70","x114","x38","x91","x72","x61","x24","x112",
    "x81","x88","x100","x26","x74","x104","x96","x105","x1","x87",
    "x93","x111","x59","x30","x15","x53","x88","x73","x37","x117",
    "x76","x85","x62","x99","x29","x51","x39","x4","x28","x116"
  )
  
  #### experi- POST shape order
  column_list <- c("x31","x23","x63","x112","x107","x85","x45","x1","x76","x41",
    "x92","x65","x68","x13","x3","x116","x17","x19","x115","x43",
    "x81","x50","x49","x57","x99","x114","x70","x119","x91","x61",
    "x104","x111","x38","x24","x122","x26","x25","x109","x29","x96",
    "x54","x93","x75","x105","x37","x59","x30","x88","x73","x48",
    "x118","x60","x39","x4","x62","x28","x40","x55","x98")
  
  
  
  
  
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
      geom_line(aes(x = time, y = frequency, group = category),size=3) +
      labs( x = "Time (s)", y = "Frequency (kHz)") + 
      xlim(0, 2.2) +
      scale_y_continuous(
        limits = c(3500, 25000),  # Custom y-axis limits in Hz
        labels = function(x) x / 1000  # Convert Hz to kHz
      ) +
      theme(legend.position = "none",  # Remove the legend
      axis.text = element_text(size=14),#chnage size of axis lables
    axis.title=element_text(size=20), #chnage size of axis titles
    strip.text.x = element_text(size = 18))#+
      #ggtitle(prefix) # Add title with the prefix
      
    
    
    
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
      labs(x = "Time (s)", y = "Frequency (kHz)",size=20) + 
      xlim(0, 1.6) +
      scale_y_continuous(
        limits = c(3500, 25000),  # Custom y-axis limits in Hz
        labels = function(x) x / 1000  # Convert Hz to kHz
      ) +
      theme(legend.position = "none") +  # Remove the legend
      ggtitle(prefix) + # Add title with the prefix
    theme(
      plot.title = element_text(size = 22), axis.text = element_text(size = 10),
      text = element_text(size=20))
    
    # Step 4: Save the plot to the list
    plot_list2[[prefix]] <- plot
  }
  
  # Optional: Print all the plots
  print(plot_list)
  
  
  ########################################################################
  ### Code to just plot refernce contours
  ### Figure facet-wrapped by category so each box of figure represents one reference category 
  
  ggplot(tidyref) +
    geom_line(aes(x=time, y=frequency)) +
    labs( x = "Time (s)", y = "Frequency (kHz)",size=18) + 
    xlim(0, 2.1)+
    scale_y_continuous(
      limits = c(3500, 25000),  # Custom y-axis limits in Hz
      labels = function(x) x / 1000) + # Convert Hz to kHz
    theme(legend.position="none",#remove legend
          axis.text = element_text(size=16),#chnage size of axis lables
          axis.title=element_text(size=20), #chnage size of axis titles
         strip.text.x = element_text(size = 18) )+ #change size of plot lables
    facet_wrap(~category,ncol=10 ) # this makes the figure have multiple columns and you can alter 
  
  #code to save the image
  ggsave(
    width=22,
    height = 16, 
    device='png', #type of image
    dpi=300, "PRE2-Sonar-experi-728-VP95-DTW3-VP95-DTW2-REF-Contours.png" # name of file
  )
  
  
##########################################################################
  #### code to plot the reference contours and input contours
  library(patchwork)
  # Combine the plots into a single panel
  panel_plot2 <- wrap_plots(plot_list, ncol = 10)  # Adjust ncol as needed
  
  # Display the panel
  print(panel_plot2)
  
  
  #code to save the image
  ggsave(
    width=22,
    height = 16, 
    device='png', #type of image
    dpi=300, ".png" # name of file
  )
  
  ######################################################################
  #### code to plot all graphs together by shape
  library("patchwork")
  
  #make new plot list variable that orders the contours by shape type
  plot_list<-c("x1_ref", "x4_ref", "x7_ref", "x11_ref", "x13_ref", "x14_ref", "x19_ref", "x23_ref", "x28_ref", "x32_ref", "x41_ref", "x43_ref", "x53_ref",
               "x56_ref", "x59_ref", "x64_ref", "x65_ref", "x66_ref", "x9_ref", "x10_ref", "x16_ref", "x24_ref", "x26_ref", "x35_ref", "x36_ref", "x38_ref",
               "x44_ref", "x45_ref", "x50_ref", "x54_ref", "x55_ref", "x62_ref", "x63_ref", "x3_ref", "x5_ref", "x6_ref", "x8_ref", "x18_ref",
               "x22_ref", "x27_ref", "x29_ref", "x49_ref", "x57_ref", "x58_ref", "x60_ref", "x25_ref", "x31_ref", "x34_ref", "x39_ref", "x40_ref", "x47_ref",
               "x51_ref", "x15_ref", "x17_ref", "x20_ref", "x21_ref", "x33_ref", "x42_ref", "x46_ref", "x52_ref", "x61_ref", "x67_ref", "x2_ref", "x12_ref",
               "x48_ref", "x30_ref", "x37_ref")
  ##common dolphin hwdt- october run 
  plot_list<-c("x5_ref", "x7_ref", "x11_ref", "x22_ref", "x25_ref", "x27_ref", "x28_ref", 
               "x29_ref", "x33_ref", "x38_ref", "x39_ref", "x65_ref", "x66_ref", "x72_ref", 
               "x97_ref", "x101_ref", "x86_ref", "x88_ref", "x95_ref", "x2_ref", "x4_ref", 
               "x6_ref", "x8_ref", "x13_ref", "x34_ref", "x35_ref", "x41_ref", "x48_ref",
               "x50_ref", "x56_ref", "x61_ref", "x69_ref", "x71_ref", "x73_ref", "x106_ref",
               "x81_ref", "x85_ref", "x91_ref", "x15_ref", "x20_ref", "x23_ref", "x36_ref", 
               "x37_ref", "x40_ref", "x43_ref", "x49_ref", "x54_ref", "x59_ref", "x63_ref", 
               "x76_ref", "x98_ref", "x107_ref", "x108_ref", "x110_ref", "x16_ref", "x26_ref",
               "x31_ref", "x32_ref", "x47_ref", "x51_ref", "x52_ref", "x53_ref", "x57_ref", 
               "x70_ref", "x77_ref", "x79_ref", "x1_ref", "x12_ref", "x14_ref", "x18_ref", 
               "x30_ref", "x44_ref", "x64_ref", "x114_ref", "x80_ref", "x83_ref", "x84_ref", 
               "x78_ref", "x115_ref")
  #### experi-pre
  plots_list<- c(
    "x19_ref","x43_ref","x49_ref","x90_ref","x92_ref","x96_ref","x102_ref","x116_ref",
    "x12_ref","x13_ref","x31_ref","x85_ref","x76_ref","x107_ref","x65_ref","x1_ref",
    "x23_ref","x112_ref","x41_ref","x50_ref","x68_ref","x3_ref","x115_ref","x17_ref",
    "x45_ref","x63_ref","x77_ref","x29_ref","x119_ref","x91_ref","x99_ref","x100_ref",
    "x114_ref","x24_ref","x26_ref","x25_ref","x36_ref","x60_ref","x61_ref","x75_ref",
    "x104_ref","x109_ref","x112_ref","x54_ref","x87_ref","x57_ref","x93_ref","x59_ref",
    "x42_ref","x48_ref","x88_ref","x30_ref","x71_ref","x73_ref","x15_ref","x20_ref",
    "x37_ref","x117_ref","x118_ref","x39_ref","x62_ref","x4_ref","x28_ref","x2_ref",
    "x98_ref"
  )
  
  
  # Combine the plots into a single panel
  panel_plot2 <- wrap_plots(plot_list, ncol = 10)  # Adjust ncol as needed
  
  # Display the panel
  print(panel_plot2)
  
  wrap_plots(plot_list, ncol =10)+
    plot_layout(axes="collect")
  
  