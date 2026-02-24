#### code to make reference contours into invidiaul csv files 

#setwd("C:/Users/chris/OneDrive - University of St Andrews/PhD/Chapter2-delphis repertoire/October-redo")
#setwd("C:/Users/chris/Documents/R/ARTWARP-sarasota-ref-contours-run/caitlin-s-undergrad-work")
setwd("C:/Users/Kirsty/Documents/ARTwarp/artwarp-stable-1/artwarp-stable-1")
df<-read.csv("PC-VP95-DTW3-pelagic-run1-ARTwarp-NETweight.csv", header=TRUE)
#df<-read.csv("NEAt_HWDT_1271_VP95-DTW3-run-1-REF-CONTOURS.csv", header=TRUE)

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




# side note- 
# attempt to plot ref contours with other code
ref<-df
#Next, all files necessary for the analysis are loaded into R.
str(ref)
head(ref)
tail(ref)
dim(ref)

#Add a time variable:
#299*0.01 = 2.99
ref$time <- c(seq(from = 0, to = 2.98, by = 0.01))
str(ref)
head(ref)
tail(ref)

library(ggplot2)
install.packages("ggpubr")
library("ggpubr")


names(ref)


### final code used for creating a loop and saving each reference contour as a jpeg
### collated by rosie, emily, tom and tristan

for (n in names(ref)){
  ytemp=ref[[n]]
  filename=n
  timen=c(seq(from=1,to=length(ytemp), by=1))
  plot<-ggplot() +
    geom_line(data = ref , aes(x = timen, y = ytemp, colour="a1"), linetype = 1, size = 2) +
    xlab("Time(s)")+
    ylab("Frequency(Hz)")+
    scale_colour_manual(values=c(a1="#0000FF")) + 
    xlim(0,8.5) + 
    ylim(0,15000) +
    theme_bw() + 
    theme( panel.border = element_blank(),  
           panel.background = element_blank(),   
           axis.line.x = element_line(size = 0.5, colour = "black"), 
           axis.line.y = element_line(size = 0.5, colour = "black"),    
           axis.text=element_text(size=20),    
           axis.title.y=element_text(vjust=0, size=20, margin=margin(0,10,0,0)), 
           axis.title.x=element_text(vjust=0, size=20, margin=margin(10,0,0,0)),
           legend.position="none") 
  ggsave(sprintf("%s.jpeg", filename), plot = plot, dpi = 400)
  print(plot)
  dev.off()
}