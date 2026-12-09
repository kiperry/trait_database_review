# This script is to recreate Figure 1, plotting the geographic coverage of insect
# trait databases

# Set up geographic placeholders -----------------------------------------------

world <- sp::spTransform(sf::as_Spatial(rnaturalearth::ne_countries()), "+proj=times")
world <- world[!world$name=="Antarctica",] # Sorry, Belgica antarctica...

states <- sp::spTransform(sf::as_Spatial(rnaturalearth::ne_states()), "+proj=times")

# Read in and clean trait databases --------------------------------------------
dat <- read.csv("./trait_review_regions.csv")

# extract geographic regions
regions <- dat$Geographic.coverage

# replace some biogeographic regions with lists of countries for easier plotting
regions[regions=="Neotropics"] <- "Haiti, Dominican Rep., Bahamas, Mexico, Panama, Costa Rica, Nicaragua, Honduras, El Salvador, Guatemala, Belize, Jamaica, Puerto Rico, Cuba, Trinidad and Tobago, South America"

# separate regions into a long list because some databases cover multiple areas
regions <- gsub(";", ",", regions)
regions <- trimws(unlist(strsplit(regions, ",")))

# replace some region names to match the standard names from rnaturalearth
regions[regions=="Singapore"] <- "Central Singapore"
regions[regions=="Western Palaearctic"] <- "Palearctic"
regions[regions=="Western Ghats of India"] <- "India"
regions[regions=="south-western Mediterranean"] <- "Mediterranean"
regions[regions=="Maghreb (northwest Africa)"] <- c("Morocco, Algeria, Tunisia, Libya, Mauritania, Western Sahara")

# split regions once again because of the Maghreb countries
regions <- trimws(unlist(strsplit(regions, ",")))

# check with place names still don't match to a country, continent, or state
table(regions[!regions%in%c(world$name, world$continent, states$name)])

# most of the 'europe' databases do not include all of Eurasia
world$continent[world$name=="Russia"] <- "other"


# Named biogeographic regions --------------------------------------------------

# some named biogeographic regions need special shapefiles to plot
# these must be read in separately
palearc <- sp::spTransform(sf::as_Spatial(sf::read_sf("./shapefiles/tnc_terr_eco_realms/tnc_terr_eco_realms.shp")), "+proj=times")
palearctic <- raster::aggregate(raster::intersect(palearc, world), dissolve=T)

europe <- world[world$continent=="Europe",]
bb <- raster::bbox(europe)
bb[c(1,2)] <- c(-2000000, 2000000) # need to drop French Guiana from plots
europe <- raster::crop(europe, bb)

# one database is specifically for French Guiana
fr.guiana <- sp::spTransform(sf::as_Spatial(sf::read_sf("./shapefiles/worldcountries_esri_2014/worldcountries_esri_2014.shp")), "+proj=times")
dominica <- sp::spTransform(sf::as_Spatial(sf::read_sf("./shapefiles/worldcountries_esri_2014 (1)/worldcountries_esri_2014.shp")), "+proj=times")
singapore <- sp::spTransform(sf::as_Spatial(sf::read_sf("./shapefiles/worldcountries_esri_2014 (2)/worldcountries_esri_2014.shp")), "+proj=times")
hongkong <- sp::spTransform(sf::as_Spatial(sf::read_sf("./shapefiles/level4/level4.shp")), "+proj=times")
amazon <- sp::spTransform(sf::as_Spatial(sf::read_sf("./shapefiles/AmazonBasinLimits-master/amazon_sensulatissimo_gmm_v1.shp")), "+proj=times")
macaronesia <- sp::spTransform(sf::as_Spatial(sf::read_sf("./shapefiles/europe_biogeoregions_2011/europe_biogeoregions_2011.shp")), "+proj=times")
mediterranean <- sp::spTransform(sf::as_Spatial(sf::read_sf("./shapefiles/medit/europe_biogeoregions_2011.shp")), "+proj=times")
mediterranean <- raster::aggregate(raster::intersect(mediterranean, world))

# Set up table -----------------------------------------------------------------
# count the frequency of databases per region
regs <- as.data.frame(table(regions))

# specify the type of data source to use for plotting
regs$country <- regs$regions%in%world$name
regs$continent <- regs$regions%in%world$continent
regs$state <- regs$regions%in%states$name
regs$global <- regs$regions=="Global"

# countries named the same as states should plot country borders
regs[which(rowSums(regs[,-c(1:2)])>1),5] <- F

# special cases of biogeographic regions which need to be done manually
regs[which(rowSums(regs[,-c(1:2)])==0),]

# Generate map of database counts ----------------------------------------------

# set up a placeholder grid
gridcells <- raster::raster(array(dim=c(1000, 1000)))
gridcells[is.na(gridcells)] <- 1
raster::extent(gridcells) <- raster::extent(world)
raster::crs(gridcells) <- raster::crs(world)

# baseline for global count
gridcells[raster::mask(gridcells, world)] <- gridcells[raster::mask(gridcells, world)] + 38
raster::plot(gridcells)

# keep a running list of special cases to make sure we plot them
spcase <- c()

# for loop to add in the count of databases per region, filled in only within
# the region that is covered
for(i in 1:nrow(regs)){
  if(regs$country[i]==T){
    gridcells[raster::mask(gridcells, world[world$name==regs$regions[i],])] <- gridcells[raster::mask(gridcells, world[world$name==regs$regions[i],])] + regs$Freq[i]
  }
  
  if(regs$continent[i]==T){
    if(i==23){
      gridcells[raster::mask(gridcells, europe)] <- gridcells[raster::mask(gridcells, europe)] + regs$Freq[i]
      
    }else{
      gridcells[raster::mask(gridcells, world[world$continent==regs$regions[i],])] <- gridcells[raster::mask(gridcells, world[world$continent==regs$regions[i],])] + regs$Freq[i]
      
    }
    
  }
  
  if(regs$state[i]==T){
    gridcells[raster::mask(gridcells, states[states$name%in%regs$regions[i],])] <- gridcells[raster::mask(gridcells, states[states$name%in%regs$regions[i],])] + regs$Freq[i]
  }
  # keep a running list of special cases
  if(all(regs[i,3:5]==F)){
    spcase[i] <- regs$regions[i]
  }
  
}

# check which regions need to be done manually and fill those in
regs[unique(spcase),]

gridcells[raster::mask(gridcells, amazon)] <- gridcells[raster::mask(gridcells, amazon)] + 1
gridcells[raster::mask(gridcells, dominica)] <- gridcells[raster::mask(gridcells, dominica)] + 1
gridcells[raster::mask(gridcells, fr.guiana)] <- gridcells[raster::mask(gridcells, fr.guiana)] + 1
gridcells[raster::mask(gridcells, hongkong)] <- gridcells[raster::mask(gridcells, hongkong)] + 1
gridcells[raster::mask(gridcells, macaronesia)] <- gridcells[raster::mask(gridcells, macaronesia)] + 1
gridcells[raster::mask(gridcells, mediterranean)] <- gridcells[raster::mask(gridcells, mediterranean)] + 2
gridcells[raster::mask(gridcells, palearctic)] <- gridcells[raster::mask(gridcells, palearctic)] + 2

# replace background with NA values
gridcells[gridcells==1] <- NA
gridcells[gridcells==2] <- 40 # global + 2

cr <- colorRampPalette(c("#f9e9c9", "#95ccbaff", "#4e8573",  "#4e857388", "#7e5591", "#483154"))(84)

# export final figure, to be cleaned up post-hoc in Inkscape (e.g., legend mods)
svg("./trait-db-map.svg")
raster::plot(gridcells, col=cr, axes=F, box=F)
raster::plot(world[!world$name=="Antarctica",], add=T, border="white", lwd=0.5)
dev.off()

