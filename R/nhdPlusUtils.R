#'@title process_foundation
#'@description Process foundation data to get intake capacity and facility
#'  Exempt_Status
#' @importFrom rlang .data
#'@param onedrive_location Character, location of OneDrive
#'@param conn_ODS Pool, connection to ODS
#'@param github_location Character, location of github OWS repos locally
#'@return a simple feature sf of foundation intakes with averages and exemption
#'  information
process_foundation <- function(onedrive_location, conn_ODS, github_location){
  foundation <- utils::read.csv(paste0(onedrive_location,"\\OWS\\foundation_datasets\\awrr\\foundation_dataset_mgy.csv"))
  
  foundation <- foundation |> 
    dplyr::mutate(
      fiveyr_avg_mgd = .data$fiveyr_avg_mgy / 365,
      permit_limit_mgd = .data$Annual_Limit / 1000000 / 365
    )
  
  all_intake_info <- utils::read.csv(paste0(github_location,"\\vahydro\\R\\drought\\data\\all_intake_info.csv")) |>
    dplyr::filter(
      .data$MP_Status != "Abandoned" &
        .data$Facility_Status != "Abandoned" &
        .data$Use_Type != "Hydroelectric Power"
    ) |> 
    dplyr::mutate(Source_Type = "Surface Water") |> 
    #PLACEHOLDER: This is an unsophisticated way to remove MPs that have
    #multiple models when joining by riverseg, a clear indication of model error
    dplyr::filter(!duplicated(.data$MP_CEDSid))
  
  all_intake_info$RFI_Intake_Capacity[all_intake_info$RFI_Intake_Capacity == "Reported no longer in existance"] <- 0
  all_intake_info$pre_89_MGY[all_intake_info$RFI_Intake_Capacity == "Reported no longer in existance"] <- 0
  all_intake_info$RFI_Intake_Capacity <- as.numeric(all_intake_info$RFI_Intake_Capacity)
  #Groundwater withdrawals
  foundation_gw <- foundation |> 
    dplyr::filter(foundation$Source_Type == "Groundwater") |>
    dplyr::mutate(
      Exempt_Status = "NPNE",
      Existing_Intake_Capacity = NA,
      RFI_Intake_Capacity = NA,
      pre_89_MGY = NA,
      pre_2007_MGY = NA
    ) |> 
    dplyr::select(
      "MP_CEDSid", "MP_Hydroid", "MP_Name", "facility_hydroid","Source_Type",
      "Facility", "Facility_Status", "Permit_Classification",
      "Exempt_Status", "Existing_Intake_Capacity", 
      "RFI_Intake_Capacity", "pre_89_MGY", "pre_2007_MGY"
    ) |> 
    as.data.frame()
  
  #Join foundation and simplify dataset
  data_out <- all_intake_info[
    , c("MP_CEDSid", "MP_Hydroid", "MP_Name", "facility_hydroid", "Facility", 
    "Source_Type","Facility_Status", "Permit_Classification", "Exempt_Status",
    "Existing_Intake_Capacity", "RFI_Intake_Capacity", "pre_89_MGY", "pre_2007_MGY")
  ] |> 
    as.data.frame() |> 
    rbind(foundation_gw) |> 
    dplyr::left_join(
      by = "MP_CEDSid",
      foundation |> 
        dplyr::select("MP_CEDSid", "fiveyr_avg_mgd", 
                      "permit_limit_mgd", "Longitude", "Latitude")
    ) |> 
    dplyr::filter(!is.na(.data$Longitude) & !is.na(.data$Latitude)) |> 
    dplyr::mutate(
      wkt = paste0('POINT (',.data$Longitude,' ', .data$Latitude,')')
    ) |> 
    dplyr::select(-"Longitude", -"Latitude")
  
  out_sf <- sf::st_as_sf(data_out, wkt = "wkt", crs = 4326)
  
  return(out_sf)
}

#'@title get_consumption
#'@description Get estimated consumption for features of hydroids based on
#'  available model information stored in conumption or conumption_monthly
#'  properties
#'@param ds RomDataSource with connection to dbase
#'@param hydroids Integer, hydroids of features of interest to seearch for
#'  consumption
#'@return a data.frame of with maximum and average consumption for each hydroid
#'  input by user as well as the month the maximum consumption occurred
get_consumption <- function(ds, hydroids){
  consumption <- DBI::dbGetQuery(
    ds$connection,
    paste0(
      "WITH json_elements AS ( 
           SELECT p.entity_id, prop.propname,
             (json_tbl.json_element->>0)::varchar AS month,
             (json_tbl.json_element->>1)::numeric AS frac
           FROM field_data_field_dh_matrix p
           CROSS JOIN jsonb_array_elements(p.field_dh_matrix_json) AS json_tbl(json_element)
           LEFT JOIN dh_properties prop 
             ON p.entity_id = prop.pid
           WHERE prop.propname = 'consumption_monthly' 
             AND json_tbl.json_element->>1 NOT IN 
               ('xFrac','xMonth', 'xFactor','consumption_current','consumption_proposed','1.12161692293888e-05')
         )
      
         SELECT f.hydroid, modelprop.pid, modelprop.propname, 
            rseg.propcode as rseg, 
            j.month as max_frac_month,
            COALESCE(max_frac, CAST(sc.propcode AS float)) AS max_frac,
            COALESCE(avg_frac, CAST(sc.propcode AS float)) AS avg_frac
         FROM dh_feature as f
         LEFT JOIN dh_properties as modelprop
           ON modelprop.featureid = f.hydroid
           AND modelprop.propcode = 'vahydro-1.0'
         LEFT JOIN dh_properties as rseg
           ON rseg.featureid = modelprop.pid
           AND rseg.propname = 'riverseg'
         LEFT JOIN dh_properties as p
           ON p.featureid = modelprop.pid 
           AND p.propname = 'consumption_monthly'
         --Any static consumption set on property
         LEFT JOIN dh_properties as sc
           ON sc.featureid = modelprop.pid
           AND sc.propname = 'consumption'
           AND sc.propcode != 'consumption_monthly'
           
         LEFT JOIN json_elements j
           ON p.pid = j.entity_id
         --But we only care about the max row for each 
         LEFT JOIN (
           SELECT entity_id, MAX(frac) AS max_frac
           FROM json_elements
           GROUP BY entity_id
         ) get_max
           ON get_max.entity_id = j.entity_id 
           AND get_max.max_frac = j.frac
         --Average consumption
         LEFT JOIN (
           SELECT entity_id, AVG(frac) as avg_frac
           FROM json_elements
           GROUP BY entity_id
         ) get_avg
           ON get_avg.entity_id = j.entity_id
      
        WHERE f.hydroid IN (",paste0(hydroids,collapse = ","),")
          AND ( (get_max.max_frac = j.frac) OR (j.frac IS NULL))
          AND modelprop.propcode IS NOT NULL"
    ))
  return(consumption)
}

#'@title make_network_df
#' @importFrom rlang .data
#'@description Simplify and standardize facility withdrawal and point source
#'  data frames
#'@param entity_df data.frame, contains info derived from
#'  \code{nhdPlusRouting$get_intake_wshd_dfs}
#'@param entity_type Character. "wd", "ps", or "nhdplus" to represent the input
#'  data frame type which determines processing
#'@param consumption_df data.frame. Contains consumtpion factors from
#'  \code{nhdPlusRouting$get_intake_wshd_dfs} for entity_type "ps" only
#'@return a processed data frame
make_network_df <- function(entity_df, entity_type = "wd",
                            consumption_df = NULL){
  #Drop geometry if present
  entity_df <- sf::st_drop_geometry(entity_df)
  #If analyzing point source, join consumption if available
  if(entity_type == "ps"){
    entity_df <- entity_df |> 
      dplyr::mutate(rseg = gsub("vahydrosw_wshed_","",.data$feat_hydrocode)) |>
      dplyr::left_join(consumption_df,
                       by = c("facility_hydroid" = "hydroid",
                              "rseg" = "rseg")) |> 
      dplyr::mutate(max_frac = dplyr::case_when(
        is.na(.data$max_frac) ~ 1,
        TRUE ~ .data$max_frac
      )) |>
        dplyr::select(-"rseg")
  }else if(entity_type == "wd"){
    entity_df <- entity_df |> 
      dplyr::mutate(max_frac = NA)
  }
  
  if(entity_type == "nhdplus"){
    out <- entity_df |> 
      dplyr::select(
        tidyselect::all_of(
          c(
            "hydroid", "Hydroseq", "UpHydroseq", "DnHydroseq", "AreaSqKM", "TotDASqKM", 
            "feat_hydroid", "feat_hydrocode",
            "nhd_Qbaseline",
            "geometry" 
          )
        )
      ) |> 
      dplyr::mutate(
        Exempt_Status = NA,
        consumption_frac = NA,
        fiveyr_avg_mgd = NA, 
        Source_Type = NA,
        Existing_Intake_Capacity = NA, RFI_Intake_Capacity = NA,
        pre_89_MGY = NA, permit_limit_mgd = NA, pre_2007_MGY = NA,
        object_class = "nhdplus"
      )
  }else{
    out <- entity_df |> 
      dplyr::mutate(
        Hydroseq_fac = paste0(entity_type,"_",.data$MP_Hydroid, .data$facility_hydroid),
        UpHydroseq = 0,
        geometry = NA,
        AreaSqKM = 0,
        TotDASqKM = 0,
        nhd_Qbaseline = 0,
        object_class = paste0("facility_",entity_type),
        hydroid = .data$MP_Hydroid,
        DnHydroseq = .data$Hydroseq,
        Hydroseq = .data$Hydroseq_fac,
        feat_hydroid = .data$hydroid, 
        consumption_frac = .data$max_frac
      )
  }
  
  #For withdrawals, set consumption_frac to NA
  if(entity_type == "wd"){
    out <- out |> 
      dplyr::mutate(
        consumption_frac = NA
      )
  }
  #Select only the relevant fields to make data frame smaller
  out <- out |> 
    dplyr::select(
      tidyselect::all_of(
        c(
          "object_class", "hydroid", "Hydroseq",
          "UpHydroseq", "DnHydroseq",
          "geometry",
          "AreaSqKM", "TotDASqKM", 
          "feat_hydroid", "feat_hydrocode",
          "nhd_Qbaseline",
          "Exempt_Status","Source_Type",
          "consumption_frac",
          "fiveyr_avg_mgd", 
          "Existing_Intake_Capacity", "RFI_Intake_Capacity",
          "pre_89_MGY", "pre_2007_MGY", "permit_limit_mgd"
        )
      )
    )
  
  return(out)
}
