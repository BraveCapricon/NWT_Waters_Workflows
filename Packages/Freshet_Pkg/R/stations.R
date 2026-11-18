# Station groupings -------------------------------------------------------

#' Station groupings
#'
#' Station number vectors used to group gauges in the report.
#' * `Post_Bennett` - stations whose record is only used after the W.A.C. Bennett Dam (1972).
#' * `*_List` - stations in each river basin section of the report.
#' * `WSC_images_*` - stations with WSC field cameras, by province/territory.
#'
#' @name station_lists
#' @export
Post_Bennett <- c(
  "07NB001", # SLAVE RIVER AT FITZGERALD
  "07OB002", # GREAT SLAVE LAKE AT HAY RIVER
  "07SB001" # GREAT SLAVE LAKE AT YELLOWKNIFE BAY
)

#' @rdname station_lists
#' @export
Slave_River_GSL_List <- c(
  # Slave River Basin
  "07KC001", # Peace River at Peace Point
  "07DD001", # Athabasca River at Embarras Airport
  "07NB001", # Slave River at Fitzgerald

  # Great Slave Lake
  "07SB001", # Great Slave Lake at Yellowknife Bay
  "07OB002" # Great Slave Lake at Hay River
)

#' @rdname station_lists
#' @export
Hay_River_List <- c(
  # Hay River Basin
  "07OB001", # Hay River at Hay River
  "07OB008", # Hay River at the border
  "07OB004", # **Seasonal** Steen River near Steen River
  "07OB006", # **Seasonal** Lutose Creek near Steen River
  "07OB003", # **Seasonal** Hay River near Meander River
  "07OC001", # **Seasonal** Chinchaga River near High Level
  "07OA001" # **Seasonal** Sousa Creek near High Level
)

#' @rdname station_lists
#' @export
Liard_River_List <- c(
  # Liard River Basin
  "10AA006", # Liard River below Scurvy Creek
  "10AA001", # Liard River at Upper Crossing
  "10BE001", # Liard River at Lower Crossing,
  "10ED001", # Liard River at Fort Liard,
  "10EB001", # South Nahanni River above Virginia Falls
  "10ED002", # Liard River near the mouth
  "10DA001"
)

#' @rdname station_lists
#' @export
Mackenzie_River_List <- c(
  # Mackenzie River Basin (Upper + Sahtu)
  "10FB001", # Mackenzie River near Fort Providence
  "10FB006", # Mackenzie River at Strong Point
  "10FB007", # Mackenzie River at JMR
  "10GC001", # Mackenzie River at Fort Simpson
  "10KA001", # Mackenzie River at Norman Wells
  "10LA002", # Arctic Red River near the mouth
  "10KD001", # Mackenzie River at Sans Sault Rapids
  "10LD001"  # Mackenzie River at Fort Good Hope
)

#' @rdname station_lists
#' @export
Beaufort_Delta_List <- c(
  # Beaufort Delta
  "10LC002", # Mackenzie River (East Channel) at Inuvik
  "10LC014", # Mackenzie River at Arctic Red River
  "10LC015", # Mackenzie River at Confluence East Channel
  "10MC003", # Mackenzie River (Peel Channel) above Aklavik
  "10MC008", # Mackenzie River (Middle Channel) below Raymond Channel
  "10LC019", # Mackenzie River (Kumak Channel) below Middle Channel
  "10MC023"  # Mackenzie River (Napoiak Channel) above Shallow Bay
)

#' @rdname station_lists
#' @export
Peel_River_list <- c(
  # Peel River Basin
  "10MA001", # Peel River above Canyon Creek
  "10MC002", # Peel River above Fort McPherson
  "10MC022" # **Seasonal** Peel River at Frog Creek
)

#' @rdname station_lists
#' @export
WSC_images_NT <- c(
  "07OB008", "07OB001", 
  "10ED001", "10ED002", "10FB006", "10GC001", "10KA001", "10LC014", "10LD001",
  "10MC002", "10MC008","10PA001",
  #"10KD001", # Mack river at sans sault rapids - last photo from Jan 28, 2025
  #"10LC015", # Mack River at confluence east channel - last photo from Oct 1, 2024 - NO LONGER found on url (last checked 2025-04-17)
  #"10MC003", # last photo from Dec 13, 2024 - NO LONGER found on url as of 2025-04-17
  #"10ND002, # TVC -  last photo from Mar 19, 2025
  "10PB001"
)

#' @rdname station_lists
#' @export
WSC_images_AB <- c(
  "07KC001",
  "07BE001", 
  #"07DAX04", # last photo taken Oct 17, 2024
  "07GJ001", # last photo taken Feb 28, 2025
  "05AAX08", "05BN012", "05CBX04", "05FE004", 
  "07NB001", "07CD005",  "07HA001",
  "11AA001", "11AA005", "11AA031" 
)

#' @rdname station_lists
#' @export
WSC_images_YT <- c(
  "10AA001", "10MB004",
  "09AH001", "09BC002", "09CB001", "09CD001", "09DA001", "09DC006","09EA003", "09EB001", "09FA001", "09FD003"
) 

#' @rdname station_lists
#' @export
WSC_images_BC <- c(
  "08EE005", # this stns photos are v sporadic
  #"08NM085", # last photo taken Aug 30, 2024 - NO LONG found on url as of 2025-04-17
  "07FA006", "07FB008", "07FD010", 
  "08CE001", "08CG001", "08FC003", "08GD004", "08JD006", "08LE027", "08MD013", "08ME023", "08MG025", "08NF001", "08NG002", "08NH119", "08NN026"
)

#' Time zone for a station's field camera
#'
#' @export
get_station_timezone <- function(station_id) {
  if (station_id %in% WSC_images_BC) {
    return("America/Vancouver")  # Pacific Time
  } else if (station_id %in% WSC_images_AB) {
    return("America/Edmonton")   # Mountain Time
  } else if (station_id %in% WSC_images_YT) {
    return("America/Whitehorse") # Yukon Time
  } else if (station_id %in% WSC_images_NT) {
    return("America/Yellowknife") # Mountain Time (NT)
  } else {
    return(NULL)
  }
}



# ALL STATIONS W IMAGES - incl YT, AB, BC

# Stations_w_images <- c(
#   "05AAX08", "05BN012", "05CBX04", "05FE004",
#   "07BE001","07CD005", "07FA006", "07FB008", "07FD010", "07GJ001","07HA001", "07KC001","07NB001", "07OB001", "07OB008",
#   "08EE005","08FC003", "08GD004", "08JD006", "08LE027", "08MD013", "08ME023", "08MG025", "08NF001", "08NG002", "08NH119", "08NN026",
#   "09AH001", "09BC002", "09CB001", "09CD001", "09DA001", "09DC006", "09EA003", "09EB001", "09FA001", "09FD003",
#   "10AA001", "10ED001", "10ED002", "10FB006", "10GC001", "10KA001", "10LC014","10LD001","10MB004", "10MC002", "10MC008", "10ND002", "10PA001", "10PB001",
#   "11AA001", "11AA005", "11AA031"
# )
