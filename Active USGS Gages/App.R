#https://poldham.github.io/abs/mapgbif.html#creating_a_web_app_with_shiny
#options(scipen=999)

library(leaflet)
library(leaflet.extras)
library(shiny)
library(shinyjs)
library(shinydashboard)
library(rgdal)
library(tidyverse)
library(sp)
#source('HUCScript.R')
big_data<-read.csv("SQW/Output/USGSBigDataDRB.csv")
shapeData <- readOGR("Shapefiles/drb_bnd_polygon/.",'drb_bnd_polygon')
shapeData <- spTransform(shapeData, CRS("+proj=longlat +ellps=GRS80"))


## import data ##
grp <- c("USGS Topo", "USGS Imagery Only", "USGS Imagery Topo",
         "USGS Shaded Relief", "Hydrography")

att <- paste0("<a href='https://www.usgs.gov/'>",
              "U.S. Geological Survey</a> | ",
              "<a href='https://www.usgs.gov/laws/policies_notices.html'>",
              "Policies</a>")

GetURL <- function(service, host = "basemap.nationalmap.gov") {
  sprintf("https://%s/ArcGIS/rest/services/%s/MapServer/tile/{z}/{y}/{x}",
          host, service)
}



# ui <- fillPage( 
#                useShinyjs(),
#     tags$style(type = "text/css", "#map {height: calc(width:100%)}"),
#     leafletOutput("basingage", height=1000))

ui <- fillPage(
  useShinyjs(),
  tags$style(type = "text/css", "html, body {width:100%,height:100%}}"),
  leafletOutput("basingage", height=1000)
)




server <- function(input, output) {
  
  #addClass(selector = "body", class = "sidebar-collapse") #Hiding the Dashboard Sidebar
  
  library(stringr)
  big_data$site_tp_cd<-str_replace(big_data$site_tp_cd, "-", "") #Removing "-" from character abbrevation string
  
  big_data <- big_data %>%
    mutate(site_tp_cd = recode(site_tp_cd, ES="Estuary", FADV="Diversion", GW="Well",GWMW="Multiple Wells",LK="Lake, Reservoir",
                               SBTSM="Tunnel, Shaft, Mine",SP="Spring", ST="Stream",STCA="Canal", STTS="Tidal Stream"))
  #"Estuary","Diversion","Well","Multiple Wells","Lake, Reservoir","Tunnel, Shaft, Mine""Spring","Stream","Canal","Tidal Stream"
  
  #Mapping all USGS Gages by Group:Gw, SW, etc... 
  pal <- colorFactor(
    palette=c("navy", "red", 'green','green', 'yellow'), 
    domain = big_data$site_tp_cd)
  
  #groups = unique(big_data$site_tp_cd)
  
  output$basingage <- renderLeaflet({
    leaflet(data = big_data, options = leafletOptions(dragging = TRUE ,zoomSnap = 0.01,zoomDelta = 0.01)) %>% # set zoom level

      setView(-75, 39.9, zoom =7.6)%>%
      addTiles(urlTemplate = GetURL("USGSTopo"),group = "USGSTopo", attribution = att)%>%
      addTiles(urlTemplate = GetURL("USGSImageryOnly"),group = "USGSImageryOnly", attribution = att)%>%
      addTiles(urlTemplate = GetURL("USGSImageryTopo"),group = "USGSImageryTopo", attribution = att)%>%
      addTiles(urlTemplate = GetURL("USGSShadedReliefOnly"),group = "USGSShadedReliefOnly", attribution = att)%>%
      addProviderTiles(providers$Stamen.Toner, group="Stamen.Toner")%>%
      addTiles(urlTemplate = GetURL("USGSHydroCached"),group = "USGSHydroCached", attribution = att)%>%
      #hideGroup(group = c("USGSHydroCached","Estuary","Diversion","Well","Multiple Wells","Lake, Reservoir","Tunnel, Shaft, Mine","Spring"))%>%
      addPolygons(data=shapeData,weight=2,fillOpacity = 0.01,col = 'black') %>%
      addCircleMarkers(~dec_long_va, ~dec_lat_va, 
                       #addMarkers(~dec_long_va, ~dec_lat_va), 
                       popup = paste0( "site_no: "
                                       , big_data$site_no 
                                       , "<br>"
                                       , "<a href='"
                                       , big_data$web_page
                                       , "' target='_blank'>"
                                       , "USGS WaterData</a>"
                       ),
                       color=~pal(site_tp_cd),
                       fillOpacity = 0.5,
                       #stroke=FALSE,
                       label =  ~paste(site_no,";",station_nm),
                       radius = 3.5,
                       group = ~site_tp_cd)%>%
      addLayersControl( baseGroups = c("USGSTopo","USGSImageryOnly","USGSImageryTopo","USGSShadedReliefOnly","Stamen.Toner")
                      ,overlayGroups = c("USGSHydroCached",big_data$site_tp_cd)
                      ,options = layersControlOptions( collapsed = TRUE ), position = "topright")%>%
      #addPopups(site_no, content,options = popupOptions(closeButton = FALSE))%>%
      addLegend(pal = pal, values = ~site_tp_cd,position = "topleft",
                title = NULL, className = "info legend") %>%
      #addSearchGoogle() %>%
      addResetMapButton()
      
    
  })
  
}

# Run the application 
shinyApp(ui = ui, server = server)

