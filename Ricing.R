#things just got more intResting

desiredStop <- "High St"

totalUp <- 30

#USEFUL LINKS
#http://www.cookbook-r.com/
#https://www.geeksforgeeks.org/r-language/change-theme-color-in-ggplot2-plot-in-r/
#https://github.com/louh/mta-subway-bullets/tree/main/dist/png
#https://github.com/Andrew-Dickinson/nyct-gtfs
#https://github.com/Andrew-Dickinson/nyct-gtfs/blob/master/nyct_gtfs/gtfs_static/stops.txt
#https://gtfs.org/documentation/realtime/proto/
#https://catalog.data.gov/dataset/mta-subway-stations
#https://geo.nyu.edu/catalog/nyu-2451-60068
#^ this NYU one sucks dick but its an honourable mention

#something something cran packages something something R something I think they're installed
install.packages(c("httr", "RProtoBuf", "ggplot2", "readr","ggimage"))
library(httr)
library(RProtoBuf)
library(ggplot2)
library(readr)
library(ggimage)



readProtoFiles("gtfs-realtime.proto")

stopDecoder <- read_csv("stops.csv")

colorDecoder <- read_csv("MTA_Colors.csv")

#hashmap
trainColors <- setNames(colorDecoder$'Hex color', colorDecoder$Service)

trainColorMap <- c()

for (colorVal in names(trainColors)) {
  
  
  color <- trainColors[[colorVal]]
  
  trainGroups <- strsplit(colorVal, ",")[[1]]
  
  
  for (train in trainGroups){
    
    #add members to map
    trainColorMap[[train]] <- color
    
  }
  
  
  
}

apiEndpointVector <- c(
  "https://api-endpoint.mta.info/Dataservice/mtagtfsfeeds/nyct%2Fgtfs-ace", #A C E
  "https://api-endpoint.mta.info/Dataservice/mtagtfsfeeds/nyct%2Fgtfs-bdfm", #B F D M
  "https://api-endpoint.mta.info/Dataservice/mtagtfsfeeds/nyct%2Fgtfs-g", #live mas -taco bell
  "https://api-endpoint.mta.info/Dataservice/mtagtfsfeeds/nyct%2Fgtfs-jz", #RIP in peace
  "https://api-endpoint.mta.info/Dataservice/mtagtfsfeeds/nyct%2Fgtfs-nqrw", # N Q R W
  "https://api-endpoint.mta.info/Dataservice/mtagtfsfeeds/nyct%2Fgtfs-l", # L train
  "https://api-endpoint.mta.info/Dataservice/mtagtfsfeeds/nyct%2Fgtfs", # 1 2 3 4 5 6 7 S
  "https://api-endpoint.mta.info/Dataservice/mtagtfsfeeds/nyct%2Fgtfs-si" # road island train staten rail
)







now <- Sys.time()

upcoming <- list()

stops <- character()

relStopIDs <- stopDecoder$stop_id[stopDecoder$stop_name == desiredStop]




for (endPoints in apiEndpointVector){

  #use protobuf method to define incoming API data
  response <- transit_realtime.FeedMessage$read(content(GET(endPoints), as = "raw"))
  
  
  
  #each response is a route
  for (responses in response$entity) {
    
    
    
  
    trip <- (responses$trip_update)
    
    #fuck i named the variable befoer I knew ball
    currTrain <- trip$trip$route_id
    
    if (is.null(trip) || !length(trip) || !length(trip$stop_time_update)) next
    
    #each stoptimeupdate is a train
    for(i in seq_along(trip$stop_time_update)){
      
  
      id = (trip$stop_time_update[[i]]$stop_id)
      
      bound <- NULL
      
      
      #if our station is not in the stop id
      if(id %in% relStopIDs){
        
        
        #if northbound, up
        if(endsWith(id,'N')){
          
          bound <- '↑'
          
        }else{
        
          bound <- '↓'
        }
        
        stops <- c(stops, stopDecoder$stop_name[stopDecoder$stop_id == id])
        
        
        
        time <- as.POSIXct(as.numeric(trip$stop_time_update[[i]]$arrival$time), origin="1970-01-01", tz="America/New_York")
  
        
        
        
        currTrainTime <- list(currTrain, time, bound)
        
        print(currTrain)
        
        
        
        upcoming[[length(upcoming) + 1]] <- currTrainTime
  
      }
      
    } # end of per train loop
  } # end of per trip loop


}#end of per endpoint



#get 2 similar vectors, somehow a function is indexing
incTrains <- sapply(upcoming, `[[`, 1)
incTrainsTimes <- sapply(upcoming, `[[`, 2)
incTrainsBounds <- sapply(upcoming, `[[`, 3)

#^normal data formatted



#ENTER THE DATA VARIABLE
#ALL HAIL THE DATA VARIABLE

data <- data.frame(
  
  nextFrame = incTrains,
  
  timeFrame = as.POSIXct(
    incTrainsTimes,
    origin = "1970-01-01",
    tz = "America/New_York"
    
  ),

  boundFrame = incTrainsBounds
)



#such time much wow
data$calcMinDiff <- as.numeric(difftime(data$timeFrame, Sys.time(), units = "mins"))

#0 minutes fucks it
data <- subset(data, calcMinDiff >= 0)

#order data by timeframe instead of how it came in
data <- data[order(data$timeFrame), ]
#order returns indicies

data <- data[1:totalUp,]

#idx
data$idx <- seq_len(nrow(data))





#plotting \/\/\/\/\/\/
quartz()


p <- ggplot(data, aes(x = idx, y = calcMinDiff, fill = nextFrame)) + 
  
  geom_text(
    aes(label = desiredStop , y= Inf, x = -Inf),
    vjust = 5,
    hjust = -0.1,
    size = 4,
    color = "white"
    
  )+
  
  
  guides(fill="none")+
  
  geom_col() +
  
  scale_fill_manual(values = trainColorMap)+
  
  geom_text(
    aes(label = round(calcMinDiff, digits = 0) , y= 0.1,),#end of aes the rest is 
    size = 4,
    color = "white"
    
  )+
  
  geom_text(
    aes(label = boundFrame , y= calcMinDiff,),#end of aes the rest is 
    vjust = -2,
    size = 4,
    color = "white"
    
  )+

  geom_image(
    
    aes(image=paste0("trainIcons/", nextFrame, ".png")),
    size = 0.05
    
    
  )+
  
  

  theme_void()+
  
  theme(axis.text.x=element_blank(),
        axis.ticks.x=element_blank(),
        panel.background = element_rect(fill = 'black', color = 'grey'),
        plot.background = element_rect(fill = "black"),
        legend.background = element_rect(fill = "black"),
        )


print(p)
