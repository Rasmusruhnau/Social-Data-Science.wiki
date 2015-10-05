# Assignment 1
# Loading packages

library("readr")
library("knitr")
library("devtools")
library("dplyr")
library("ggplot2")
library("plyr")
library("lubridate")
library("countrycode")
library("mapdata")
library("ggmap")
library("maps")

#####################################
#            Question 1
#####################################

# Loading data
df = read_csv("https://raw.githubusercontent.com/MuseumofModernArt/collection/master/Artworks.csv")
summary(df)
head(df)

# Cleaning data - removing observations without DateAcquired and selecting paintings only
df = df %>% filter(!is.na(DateAcquired))
df = df %>% filter(Classification == "Painting")

# Change DateAcquired to date format
as.Date(df$DateAcquired, "%Y-%M-%D")

# Sorting data by Acquired date to get the cumulative stock
df <- df[order(as.Date(df$DateAcquired, format="%Y-%M-%D")),]

# Creating a new column with the cumulative stock of works
df <- data.frame(df[1:14],1)
colnames(df)[15] <- "antal"
df2 <- data.frame(df[1:15],cumsum(df$antal))
colnames(df2)[16] <- "Stock"

#####################################
#            Question 2
#####################################

# Creating figure
p = ggplot(df2, aes(x = as.Date(DateAcquired), y =cumsum(antal))) + labs(x = "Time", y = "Cumulative stock", title = "Stock of Paintings in MoMA")
p + geom_line(color="red")

#####################################
#            Question 3
#####################################

# Creating two different data frames based on CuratorApproved
# Y
df2y = df %>%  filter(CuratorApproved == "Y") %>% 
       select(CuratorApproved, DateAcquired, antal) %>%   
       data.frame()

df2yplot = df2y %>%
  group_by(DateAcquired, CuratorApproved) %>%
  data.frame
df2yplot$cum=cumsum(df2yplot$antal)

#N
df2n = df %>%  filter(CuratorApproved == "N") %>% 
  select(CuratorApproved, DateAcquired, antal) %>%   
  data.frame()

df2nplot = df2n %>%
  group_by(DateAcquired, CuratorApproved) %>%
  data.frame
df2nplot$cum=cumsum(df2nplot$antal)

# Merging the two data frames
df.agg.merge= rbind(df2yplot, df2nplot)

# Plotting the data frame 
p= ggplot(df.agg.merge, aes(x=DateAcquired, y=cum, colour=CuratorApproved))
p= p + geom_line() + labs(x = "Time", y = "Cumulative stock", title = "Stock of Paintings in MoMA")
plot(p)

#####################################
#            Question 4
#####################################

# Grouping paintings by departments
# List of departments: Painting & Sculpture,Prints & Illustrated Books, 
#                      Fluxus Collection, Media and Performance Art

df.Department = df %>%
  group_by(Department) %>%
  data.frame

# Creating cumulative stock for each department
df.Department <- ddply(df.Department, .(Department), transform, Stock = cumsum(antal))


  
#####################################
#            Question 5
#####################################

# Creating figure
p= ggplot(df.Department, aes(x=DateAcquired, y=Stock, colour=Department))
p= p + geom_line() + labs(x = "Time", y = "Cumulative stock", title = "Stock of Paintings in MoMA")
plot(p)

# Note: The figure looks a little odd (very similar to earlier). This is due
#       to the fact that the "Painting & Sculpture" departments has almost all
#       the paintings of MoMA

#####################################
#            Question 6
#####################################

# In order to get the number of paintings by different artists in MoMA
# it is needed to count the number of times an artist is named. 
# The following code counts this number
df.artist = count(df, c("Artist"))

# To get the top 10 artists, the dat ais sorted according to the number of 
# paitings by each artist
df.artist <- df.artist[order(df.artist$freq, decreasing= TRUE),]

# To see the top 10, the simple head() is used
head(df.artist,10)

# Result:   
#      Artist          freq
# 702  Pablo Picasso   55
# 367  Henri Matisse   34
# 693      On Kawara   32
# 406 Jacob Lawrence   30
# 433  Jean Dubuffet   25
# 688   Odilon Redon   25
# 120    Ben Vautier   24
# 283   Frank Stella   23
# 732  Philip Guston   23
# 452     Joan MirÃ³   20

#####################################
#            Question 7
#####################################

grepl("France|French", df$ArtistBio) data.frame

 
