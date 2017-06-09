I've decided to focus my first R project building a very simple scoring system to help narrow down the counties in the US where there is the potential for good surf and cheap housing. I apologize in advance for what I am sure is bloated and hammered code. I am open to any suggestions. 

For the choropleth, red means the county is not a candidate, and light yellow means that it is. I did this exercise for the entire country, but decided to focus on certain states in the Southeast after a little bit of research. Green counties are an arbitrary overlay of places I'd like to focus on. 

In an ideal scenario, there would be little red dots off the coast representing buoys that provided wave data that met my requirements. 

# Current problem
**I can't add a geom layer to provide the point location of nearby buoys without breaking my choropleth. The choropleth is of US counties and the buoys are geom_points outside of those counties, but still on the same coordinate grid, I think.**


My first errors are related to trying to create a data frame that is not a vector. I get the following warning:

***
_"Warning messages:_
_1: In as.data.frame.numeric(buoyID, index, lat, lon) :_
  _'row.names' is not a character vector of length 2 -- omitting it. Will be an error!_
_2: In if (!optional) names(value) <- nm :_
  _the condition has length > 1 and only the first element will be used "_
***


Later, when I'm trying to plot, I get a couple different error messages relating to trying to use discrete data on a continuous scale, and the inverse.
Right now, I get:

***
_ "Error in (function (..., row.names = NULL, check.rows = FALSE, check.names = TRUE,  :_
  _arguments imply differing number of rows: 2, 0 "_
***

I've tried setting inherit.aes to false and making sure my data frame is not a factor but a numeric. I can't seem to execute those fixes well. 




# Choropleth
![current choropleth](https://github.com/lanceDamage/R/blob/master/RplotSENoB.png)

# My code so far
[repository](https://github.com/lanceDamage/R/blob/master/zhvimapSE.R)

    #clean up environment
    rm(list = ls())

    #get some libraries
    library(zipcode)
    library(ggplot2)
    library(maps)
    library(viridis)
    library(scales)
    library(ggmap)
    library(choroplethr)
    library(noncensus)
    library(dplyr)
    library(httr)
    library(XML)
    library(RCurl)
    data(counties)

    #data
    url <- "http://files.zillowstatic.com/research/public/County/County_Zhvi_Summary_AllHomes.csv"
    urldata <- GET(url)
    zchomes <- read.csv("http://files.zillowstatic.com/research/public/County/County_Zhvi_Summary_AllHomes.csv", header = 
    TRUE, sep = ",")
    county_df <- map_data("county")
    state_df <- map_data("state")

    #creating a data frame of weather buoys I'd like to plot. Also tring to convert factors which I hope will avert errors I'm 
    getting below.
    buoyID.factor <- factor(c(41110,44096))
    index.factor <- factor(c(2713480,2791621))
    lat.factor <- factor(c(34.141,37.023))
    lon.factor <- factor(c(-77.709,-75.810))

    buoyID <- as.numeric(as.character(buoyID.factor))
    index <- as.numeric(as.character(index.factor))
    lat <- as.numeric(as.character(lat.factor))
    lon <- as.numeric(as.character(lon.factor))

    buoyPassSE <- as.data.frame(buoyID, index, lat, lon, row.names = NULL)
    #first error message above. ....row names is not a character vector length of 2

    #data formatting so that I'm only focusing on certain states
    zchomesCoast <- filter(zchomes, grepl('FL|SC|NC', zchomes$State))
    countyCoast_df <- filter(county_df, grepl('florida|south carolina|north carolina', county_df$region))
    countyCoastSurf_df <- filter(countyCoast_df, grepl('brevard|onslow|duval|new hanover|volusia|st lucie|indian river', 
    countyCoast_df$subregion))
    stateCoast_df <- filter(state_df, grepl('florida|south carolina|north carolina', state_df$region))
    colnames(countyCoast_df) <- c("long","lat","group", "order","state","county") #for ggplot
    zchomesCoast$county <- tolower(zchomesCoast$RegionName)

    #data merge
    choropleth <- merge(countyCoast_df, zchomesCoast, by = c("county"))
    choropleth <- choropleth[order(choropleth$order), ]

    #now for the plotting
    ggplot(choropleth, aes(long, lat, group=group), environment = environment())+
      geom_polygon(data=countyCoast_df, aes(long, lat,group=group), fill='#ffffff', colour= alpha("gray", 1 /2))+
      geom_polygon(aes(fill=Zhvi), colour=alpha("gray", 1/2), size = 0.2) +
      geom_polygon(data = state_df, colour = "white", fill=NA)+
      theme(axis.line = element_blank(), axis.text=element_blank(),
            axis.ticks=element_blank(),axis.title=element_blank())+
       scale_fill_gradient(low = '#ffff99', high = '#ff0000',
                          breaks=c(300000,800000,1200000),
                          label = comma)+
 
    #this provides an overlay of certain counties of interest to me
       geom_polygon(data = countyCoastSurf_df, aes(long, lat,group=group), fill='#66ff66', colour= (alpha=1))+
  
    #I can't get the following points to also show up on this map.
    #without this line, the choropleth works.
      geom_point(data = buoyPassSE, aes(x = lon, y = lat, fill = diff, group=group), inherit.aes = FALSE, alpha = 0.8, 
      size = 5, pch = 21) +

      theme_nothing()+ 
      coord_map(xlim = c(-90, -70),ylim = c(25, 37))

# Scoring system 

I'm focusing on county data for this project. I've evaluated two types of data features in order to narrow down the counties I'm interested in: home prices and wave quality. I've focused the analysis on CA, NC, SC, and FL.

Home prices are currently coming from the zillow home value index (zhvi). Wave quality data comes from buoy data provided by the National Buoy Data Center. 

As far as I can tell, the zhvi does not have data for some counties, which explains the blanks in the choropleth. I verified this for Brewster County in in Texas, and La Paz county in Arizona.