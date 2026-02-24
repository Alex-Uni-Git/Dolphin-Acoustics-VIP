## code to match the reference contour run categories to the input contours
#### Rosie Day


#First, the working directory is set.
#setwd("C:/Users/chris/OneDrive - University of St Andrews/PhD/ARTwarp manuscript/ARTwarp results/October-25-REDO/Ref-runs/vp96-dtw3")
setwd("C:/Users/Kirsty/Documents/ARTwarp/artwarp-stable-1/artwarp-stable-1")

#Next, all files necessary for the analysis are loaded into R.
df1 <- read.table("PC-VP95-DTW3-pelagic-run1-ARTwarp-all-RESULTS.csv", header=T, sep="," ) # add the results from run1
df2<-read.table("PC-VP95-DTW2-pelagic-run2-ARTwarp-all-RESULTS.csv", header=T, sep=",")# add the results from run2 (ref run)


#### make variables into factors
df1$category<-as.factor(df1$category)
df2$name<-as.factor(df2$name)

# Make sure dplyr is loaded
library(dplyr)


# Join based on df1$category and df2$name--> get the reference contour run category to match the input category from the first run
df1_updated <- df1 %>%
  left_join(df2 %>% select(name, category), by = c("category" = "name")) %>%
  rename(`ref-run-cat` = category.y) %>%
  select(category = category, match, `ref-run-cat`)

### save as a csv
write.csv(df1_updated,"PC-VP95-DTW3-pelagic-run1-run2-matched-categories.csv")

### take this and add the column to your excel results file
