#' SEAFO Convention Area Spatial Boundaries
#'
#' Spatial polygon dataset representing the South East Atlantic Fisheries
#' Organisation (SEAFO) Convention Area transformed to WGS84.
#'
#' @format An `sf` (simple features) data frame with rows and variables:
#' \describe{
#'   \item{geometry}{Polygon geometry in WGS84 (EPSG:4326)}
#' }
#' @source South East Atlantic Fisheries Organisation (SEAFO)
"dfSEAFO_CA"



#' SEAFO Closed Areas Spatial Boundaries
#'
#' Spatial polygon dataset representing the South East Atlantic Fisheries
#' Organisation (SEAFO) VME / Closed Areas transformed to WGS84.
#'
#' @format An `sf` (simple features) data frame with rows and variables:
#' \describe{
#'   \item{geometry}{Polygon geometry in WGS84 (EPSG:4326)}
#' }
#' @source South East Atlantic Fisheries Organisation (SEAFO)
"dfSEAFO_ClosedAreas"



#' African Exclusive Economic Zones (EEZ v11, 2019)
#'
#' High-resolution spatial polygon dataset of African Exclusive Economic Zones
#' (MarineRegions EEZ v11, 2019) in WGS84.
#'
#' @format An `sf` (simple features) data frame with rows and variables:
#' \describe{
#'   \item{geometry}{Polygon geometry in WGS84 (EPSG:4326)}
#' }
#' @source Flanders Marine Institute (VLIZ), Maritime Boundaries GeoDataBase v11 (2019)
"dfSEAFO_EEZv11"



#' SEAFO Fishing Footprint Spatial Boundaries
#'
#' Spatial polygon dataset representing the latest SEAFO fishing footprint
#' (bottom fishing areas for all gears and only longline gear) in long
#' latitude/longitude coordinates (WGS84).
#'
#' @format A `data.frame` with 120 rows and 14 variables:
#' \describe{
#'   \item{OBJECTID}{object identifier}
#'   \item{Id}{record identifier}
#'   \item{File_ID}{source shapefile identifier}
#'   \item{Color}{numeric colour code}
#'   \item{Shape_Leng}{polygon perimeter from the source shapefile}
#'   \item{Shape_Area}{polygon area from the source shapefile}
#'   \item{NotesGears}{allowed-gear description}
#'   \item{ColorAsText}{colour name}
#'   \item{Projection}{coordinate reference system (`"WGS 84"`)}
#'   \item{sfg_id}{polygon identifier for `sfheaders` conversion}
#'   \item{polygon_id}{polygon identifier for `sfheaders` conversion}
#'   \item{linestring_id}{linestring identifier for `sfheaders` conversion}
#'   \item{x}{longitude (decimal degrees)}
#'   \item{y}{latitude (decimal degrees)}
#' }
#' @source South East Atlantic Fisheries Organisation (SEAFO)
"dfSEAFO_Fish_Foot_Print_Latest"



#' SEAFO GPS Catch-Per-Unit-Effort (CPUE) Records
#'
#' Set-by-set georeferenced catch-effort (CPUE / GPS) records from the SEAFO
#' Convention Area, including vessel, gear, set and species information,
#' start-of-set/haul coordinates, catch totals and discard flags.
#'
#' @format A `data.frame` with 8785 rows and 16 variables:
#' \describe{
#'   \item{ves_Name}{vessel name}
#'   \item{SEAFO Div}{SEAFO fishing division}
#'   \item{gear_id_fk}{gear identifier/code}
#'   \item{set_ID}{set identifier}
#'   \item{Year}{fishing year}
#'   \item{set Number}{set number}
#'   \item{target species}{target species code}
#'   \item{start set latitude}{latitude at the start of the set (decimal degrees)}
#'   \item{start set longitude}{longitude at the start of the set (decimal degrees)}
#'   \item{start haul latitude}{latitude at the start of the haul (decimal degrees)}
#'   \item{start haul longitude}{longitude at the start of the haul (decimal degrees)}
#'   \item{species_code}{species code}
#'   \item{sp_SEAFO_VME_indicator}{logical flag for a SEAFO VME indicator}
#'   \item{Total Catch Weight kg}{total catch weight in kilograms}
#'   \item{Total Catch Number}{total catch number}
#'   \item{cat_Is_discard}{logical flag indicating whether the record is discard catch}
#' }
#' @source South East Atlantic Fisheries Organisation (SEAFO)
#' @name dfSEAFO_GPS_CPUE
#' @docType data
#' @usage dfSEAFO_GPS_CPUE
#' @keywords datasets
NULL



#' SEAFO GPS Vessel Monitoring System (VMS) Records
#'
#' Anonymised Vessel Monitoring System (VMS) position records from the SEAFO
#' Convention Area with timestamps, coordinates, course/speed fields and
#' anonymised vessel, flag and call-sign identifiers.
#'
#' @format A `data.frame` with 3981 rows and 15 variables:
#' \describe{
#'   \item{DT}{position report date (`dd/mm/yyyy` string)}
#'   \item{LAT_DeciDegree}{latitude in decimal degrees}
#'   \item{LON_DeciDegree}{longitude in decimal degrees}
#'   \item{SP}{numeric SP code}
#'   \item{CO}{numeric CO code}
#'   \item{EmailDT}{report/transmission date (`dd/mm/yyyy` string)}
#'   \item{Speed_Corr_kt}{corrected speed in knots}
#'   \item{Flag_Anon}{anonymised flag state identifier}
#'   \item{Ship_ID_Anon}{anonymised vessel identifier}
#'   \item{Ship_IRCS_Anon}{anonymised vessel IRCS/call-sign identifier}
#'   \item{Ship_Name_Anon}{anonymised vessel name}
#'   \item{VMS_Year}{VMS record year}
#'   \item{VMS_Month}{VMS record month (name)}
#'   \item{VMS_Date}{VMS record date (`dd/mm/yyyy` string)}
#'   \item{VMS_Time}{VMS record time (`H:MM` string)}
#' }
#' @source South East Atlantic Fisheries Organisation (SEAFO)
#' @name dfSEAFO_GPS_VMS
#' @docType data
#' @usage dfSEAFO_GPS_VMS
#' @keywords datasets
NULL
