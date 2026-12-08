# OMFacility ####
#' Feature entity data object
#' @description Object for storing a single feature with attribute and
#'   timeseries related
#' @details Has standard methods for managing data and meta data for facilities
#'   in the dh_feature table within the OWS database or those with water
#'   withdrawal data in CEDS. Data is derived from the foundation datasets, so
#'   the user must provide the DEQ onedrive location to proceed
#' @param hydroid The primary key of the facility as in dh_feature. This
#'   feature must have a bundle of 'facility'
#' @param onedrive_location The relative location of the OWSPA folder, used
#'   to identify the location of the foundation datasets
#' @return Instance of OMFacility populated by returned foundation data
#' @examples \dontrun{
#' basepath <- '/var/www/R'
#' source(paste(basepath,'config.R',sep='/'))
#' 
#' fc_fac <- OMFacility$new(hydroid = 72273, onedrive_location = onedrive_location)
#' fc_fac$facility_annual
#' fc_fac$calc_historic_percentatge(
#'   2020,2024
#' )
#'}
#' @export OMFacility
OMFacility <- R6::R6Class(
  "OMFacility",
  public = list(
    #' @field hydroid kind of entity (general OWS database structure)
    hydroid = 'dh_feature',
    #' @field foundation_monthly MP level data containing monthly withdrawals
    #'   and some additional information about the measuring points
    foundation_monthly = NULL,
    #' @field foundation_annual MP level data containing annual withdrawals
    #'   and some additional information about the measuring points. This is a
    #'   further aggregated version of foundation_monthly
    foundation_annual = NULL,
    #' @field facility_monthly Facility level data containing monthly withdrawals
    #'   and some additional information about the facility
    facility_monthly = NULL,
    #' @field facility_annual Facility level data containing annual
    #'   withdrawals and some additional information about the facility. This is
    #'   a further aggregated version of facility_monthly
    facility_annual = NULL,
    #' @description
    #' Initialize an instance of OMFacility This method will create an
    #' instance of OMFacility populated with fields based on the user input 
    #' hydroid. Foundation data and analysis will be populated on the object.
    #' @param hydroid The primary key of the facility as in dh_feature. This
    #'   feature must have a bundle of 'facility'
    #' @param onedrive_location The relative location of the OWSPA folder, used
    #'   to identify the location of the foundation datasets
    #' @return object instance with populated fields based on user hydroid and
    #'   methods to analyze the facility
    initialize = function(
     hydroid = NULL, 
     onedrive_location = onedrive_location
    ) {
      self$hydroid <- hydroid
      self$get_foundation_data(onedrive_location = onedrive_location)
      #Is data populated?
      QC <- private$check_valid_facility()
      if(!QC){
        message("This facility is not in the foundation data at ", onedrive_location)
        return(NA)
      }else{
        self$get_facility_data()
      }
    },
    #' @description Get the most recent foundation data for this facility
    #' @param onedrive_location The relative location of the OWSPA folder, used
    #'   to identify the location of the foundation datasets
    #' @return The monthly and annual intake-level foundation datasets, also set
    #'   on object
    get_foundation_data = function(onedrive_location = onedrive_location) {
      mo_foundDat <- read.csv(paste0(onedrive_location,"/OWS/foundation_datasets/awrr/monthly_foundation_dataset.csv"))
      foundDat <- read.csv(paste0(onedrive_location,"/OWS/foundation_datasets/awrr/foundation_dataset_mgy.csv"))
      
      #Find only data for this facility
      foundDat <- foundDat[foundDat$facility_hydroid == self$hydroid & 
                             !is.na(foundDat$facility_hydroid),] |> 
        tidyr::pivot_longer(
          dplyr::matches("X[0-9]+"),
          values_to = "wd_mgy",
          names_to = "year") |> 
        dplyr::mutate(year = as.numeric(gsub("X","",year))) |> 
        as.data.frame()

      #Repeat using monthly foundation data
      mo_foundDat <- mo_foundDat[mo_foundDat$facility_hydroid == self$hydroid &
                                   !is.na(mo_foundDat$facility_hydroid),] |> 
        #Pivot longer using all month_year columns
        tidyr::pivot_longer(
          dplyr::matches("[A-Za-z]{3}_[0-9]{4}"),
          values_to = "wd_mg",
          names_to = "time") |> 
        #Create a numeric year and character month col
        dplyr::mutate(mo = gsub("_.*","",time),
                      year = as.numeric(gsub("[A-Za-z]*_","",time))) |> 
        #Convert the monthly abbreviations to numbers e.g. Jan = 1
        dplyr::mutate(month = match(mo, month.abb)) |> 
        dplyr::select(-mo,-time) |>
        dplyr::arrange(month) |> 
        as.data.frame()
      
      #Store on self
      self$foundation_monthly <- mo_foundDat
      self$foundation_annual <- foundDat
      
      return(
        list(
          foundation_monthly = mo_foundDat,
          foundation_annual = foundDat
        )
      )
    },
    #' @description Summarize/aggregate foundation (measuring point) data to the
    #'   facility level
    #' @return The monthly and annual acility-level foundation datasets, also
    #'   set on object
    get_facility_data = function(){
      #Rearrange the data to have a column with year and one with withdrawal in
      #MG
      facility_monthly <- self$foundation_monthly |> 
        #Filter for only the surface intake
        dplyr::group_by(
          facility_hydroid, CEDS_Facility_Id, Facility,
          Facility_Status, month, year
        ) |> 
        dplyr::summarize(wd_mg = sum(wd_mg, na.rm = TRUE)) |> 
        as.data.frame()
      
      #Annual summary of withdrawals at the facility level
      facility_annual <- facility_monthly |> 
        dplyr::group_by(year) |> 
        dplyr::summarize(wd_mgy = sum(wd_mg)) |> 
        as.data.frame()
      
      #Store on self
      self$facility_annual <- facility_annual
      self$facility_monthly <- facility_monthly
      
      return(
        list(
          facility_annual = facility_annual,
          facility_monthly = facility_monthly
        )
      )
    },
    #' @description Calculate the facility use percentage for each month over a
    #'   given year range.
    #' @param mp_hydroid Numeric or NULL. If NULL, facility level data is used
    #'   to set model parameters. If numeric, withdrawals for that measuring
    #'   point are used to populate model parameters if it exists
    #' @param startYear Numeric. The first year to be included in the analysis
    #' @param endYear Numeric. The end year to be included in the analysis
    #' @return A data frame indicating the average percent of annual use over
    #'   the input time span
    calc_historic_percentatge = function(
      mp_hydroid = NULL,
      startYear = lubridate::year(Sys.Date()) - 5, 
      endYear = lubridate::year(Sys.Date()) - 1
    ){
      if(is.null(mp_hydroid)){
        dataToSum <- self$facility_monthly
        annualData <- self$facility_annual
      }else{
        dataToSum <- self$foundation_monthly[self$foundation_monthly$MP_Hydroid == mp_hydroid,]
        annualData <- self$foundation_annual[self$foundation_annual$MP_Hydroid == mp_hydroid,]
        if(nrow(dataToSum) == 0){
          stop("No data was found for this mp_hydroid, confirm input.")
        }
      }
      
      #Get the summary of use per month over the past X years
      mo_summary <- dataToSum |> 
        #Join in the annual withdrawal to find the percentage use by month
        dplyr::inner_join(annualData |> 
                            dplyr::filter(
                              year <= endYear & 
                                year >= startYear),
                          by = 'year') |> 
        dplyr::mutate(historic_pct = wd_mg / wd_mgy) |> 
        #Get the mean use across the years of interest
        dplyr::group_by(month) |> 
        dplyr::summarize(mo_frac = mean(historic_pct,na.rm = TRUE)) |> 
        #Convert the monthly abbreviations to numbers e.g. Jan = 1
        dplyr::select(month,mo_frac) |> 
        dplyr::arrange(month) |> 
        as.data.frame()
      
      return(mo_summary)
    }
  ),
  private = list(
    check_valid_facility = function(){
      #' description: Check to ensure all foundation and facility data exits
      #' return: Logical. TRUE indicates data is present in all foundation fields.
      #'   FALSE indicates data is not populated or not found, potentially
      #'   indiciating an invalid facility
      return(
        all(
          !is.null(self$foundation_monthly),
          !is.null(self$foundation_annual)
        ) &&
          all(
            nrow(self$foundation_monthly) > 0,
            nrow(self$foundation_annual) > 0
          )
      )
    }
    
  )
  
)