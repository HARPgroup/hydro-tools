# ModelElementBase ####
#' Watershed Model Node data object
#' @title ModelElementBase
#' @description Utility class for interacting with a watershed feature/model combo
#' @details This R6 object has standard methods for managing the data and meta
#'   data related to OWS model data. These objects may be initialized with OWS
#'   model data. The objects will store relevant model data and has methods to
#'   load related feautre or model data.
#' @importFrom R6 R6Class  
#' @param ds RomDataSource for remote and local storage (required; often
#'   provided in DEQ config files)
#' @param config list of attributes to set/query and used to identify model
#'   elements in datasource
#' @param ds_om RomDataSource for legacy model connection (optional)
#' @return R6Class of type ModelElementBase
#' @examples \dontrun{
#' #Model element base for Town of Amherst:
#' library(hydrotools)
#' basepath <- '/var/www/R'
#' source(paste0(basepath,'/config.R'))
#' 
#' toa_obj <- ModelElementBase$new(
#'   config = list(version = 'vahydro-1.0', hydroid = 72446),
#'   ds = ds, ds_om = ds_om
#' )
#' toa_obj$load_json_model()
#' rundata <- toa_obj$get_run_data(600, outaszoo = FALSE, ds_om = ds_om)
#' }
#' @export ModelElementBase
ModelElementBase <- R6Class(
  "ModelElementBase",
  public = list(
    #' @field ds RomDataSource often provided in DEQ config files and features a
    #'   local data storage or a connection to a database/RESTful service
    ds = NA,
    #' @field ds_om RomDataSource points to legacy model database and may also
    #'   be provided in DEQ config file upon request to OWS modelling staff
    ds_om = NA,
    #' @field hydroid unique ID from dh_feature database to identify the
    #'   physical feature that is or has been modelled by OWS
    hydroid = NA,
    #' @field hydrocode non-numeric identifier in dh_feature that often defines
    #'   external data source connections or identifiers
    hydrocode = NA,
    #' @field bundle type of feature in dh_feature. See ReadMe for more details.
    bundle = NA,
    #' @field ftype sub-type of feature in dh_feature. See ReadMe for more details.
    ftype = NA,
    #' @field feature a \code{RomFeature} entity that has found a valid feature in dh_feature
    feature = NA,
    #' @field pid integer identifier of the model as found in dh_properties
    pid = NA,
    #' @field version descriptive code for the model version. Often 'vahydro-1.0'
    version = NA,
    #' @field prop a RomProperty that is defined by the model base property
    prop = NA,
    #' @field json Modelling data (inputs) JSON
    json = NA,
    #' @field xml as list
    xml = NA,
    #' @field elementid An integer identifier of the OM model element
    elementid = NA,
    #' @field rocode describes runoff type default = 'cbp6_lrseg'
    rocode = 'cbp6_lrseg',
    #' @field name The model name
    name = NA,
    #' @field riverseg The riverseg code defined for the watershed node in VA
    #'   Hydro OM model (often derived or related to the river segment codes
    #'   used in the CB Watershed Model)
    riverseg = NA,
    #' @field site URI base for the legacy model scripts assumes global var omsite exists for default
    site = NA,
    #' @description
    #' Initialize a ModelElementBase instance, returning an R6 object that is
    #' now populated with model data in its fields through queries of the
    #' provided ds using the \code{handle_config()}, \code{get_feature()} and
    #' \code{get_model()} methods. This object will also have numerous methods
    #' that are described in \code{?ModelElementBase}.
    #' @param ds RomDataSource object mandatory. This is most often created in
    #'   DEQ config files and will feature connections to local or OWS data
    #'   bases
    #' @param config list of attributes to set, may include pid, hydroid,
    #'   hydrocode, feature, bundle, etc. These will be used in the
    #'   \code{get_model()} and \code{get_feature()} methods to identify the
    #'   users model and feature
    #' @param ds_om RomDataSource object pointing to OM (optional)
    #' @param site URI base for the legacy model scripts assumes global var
    #'   omsite exists for default (as often created in DEQ config files)
    #' @param load_json Logical, default FALSE. Should the method 
    #' \code{get_json_model()} be called on initialize?
    #' @return object instance
    initialize = function(
      ds, config = list(),
      ds_om = NA, site = omsite,
      load_json = FALSE
    ) {
      #message("Created plugin")
      self$ds = ds
      self$ds_om = ds_om
      self$site = site
      self$handle_config(config)
      self$get_feature()
      self$get_model()
      self$get_om_model()
      
      if(load_json && inherits(self$prop, "RomProperty")){
        json <- self$get_json_model()
      }
    },
    #' @description
    #' Parse the user provided config list to define essential fields to be used
    #' in ds queries to identify relevant model and feature
    #' @param config list of attributes to set, see also: to_list() for format,
    #' often provided in initialize call of the instance
    #' @return TRUE, to indicate successful config parsing. Populates pid,
    #'   hydroid, bundle, ftype, hydrocode, version, and rocode fields on instance
    #'   depending on user config.
    handle_config = function(config) {
      
      if ("pid" %in% names(config)) {
        self$pid = config[['pid']]
      }
      if ("hydroid" %in% names(config)) {
        self$hydroid = config[['hydroid']]
      }
      if ("bundle" %in% names(config)) {
        self$bundle = config[['bundle']]
      }
      if ("ftype" %in% names(config)) {
        self$ftype = config[['ftype']]
      }
      if ("hydrocode" %in% names(config)) {
        self$hydrocode = config[['hydrocode']]
      }
      if ("version" %in% names(config)) {
        self$version = config[['version']]
      }
      if ("rocode" %in% names(config)) {
        self$rocode = config[['rocode']]
      }
      if ("elementid" %in% names(config)) {
        self$elementid = config[['elementid']]
      }
      return(TRUE)
    },
    #' @description
    #' Initialize a \code{RomFeature()} using the data source and either the hydroid
    #' field or the hydrocode, bundle, and ftype on this object instance. Some
    #' of these latter fields may be NULL per RomFeature.
    #' @return The R6 RomFeature found. This will also populate the feature
    #'   field of this object instance.
    get_feature = function() {
      if (!is.na(self$hydroid)) {
        self$feature = RomFeature$new(self$ds, list(hydroid=self$hydroid), TRUE)
      } else if (!is.na(self$pid)) {
        # get model, then get feature
        self$get_model()
        self$feature = RomFeature$new(self$ds, list(hydroid=self$prop$featureid), TRUE)
      } else {
        if ( !is.na(self$hydrocode) & !is.na(self$bundle) ) {
          self$feature = RomFeature$new(ds, list(hydrocode=self$hydrocode, bundle=self$bundle, ftype=self$ftype), TRUE)
        }
        else if (!is.na(self$elementid)) {
          # try to find the pid associated with thihs model, then find the feature
          matches = om_find_dh_elid(self$elementid, self$ds)
          if (!is.logical(matches)) {
            pid = om_find_dh_elid(self$elementid, self$ds)[1,]$pid
          } else {
            pid = NA
          }
          if (!is.na(pid)) {
            self$pid = pid
            self$get_model()
            self$feature = RomFeature$new(self$ds, list(hydroid=self$prop$featureid), TRUE)
          }
        }
      }
      return(self$feature)
    },
    #' @description
    #' A simple function that gets the self pid or returns FALSE if not
    #' populated. A placeholder for future development that serves as QC to
    #' ensure a PID has been populated.
    #' @return Self PID field if present or FALSE if not.
    get_model_pid = function() {
      if (is.na(self$pid)) {
        return(FALSE)
      }
      return(self$pid)
    },
    #' @description
    #' Populates the prop field of this object instance by either querying the
    #' datasource field (if the PID field of this object is populated) or
    #' otherwise using the \code{get_prop(propcode = self$version)} method on
    #' the feature field to find the appropriate property by querying off the
    #' feature
    #' @return The R6 RomProperty found. This will also populate the prop field of
    #'   this object instance.
    get_model = function() {
      if (is.na(self$pid)) {
        # check for feature and version
        if (inherits(self$feature, "RomFeature")) {
          if (!is.na(self$version)) {
            self$prop = self$feature$get_prop(propcode=self$version)
            self$pid = self$prop$pid
          }
        }
      }
      if (!is.na(self$pid)) {
        self$prop = RomProperty$new(self$ds,list(pid=self$pid), TRUE)
      }
      return(self$prop)
    },
    #' @param refresh TRUE/FALSE use XML if already retrieved
    #' @return xml of model from om
    get_om_model = function(refresh=FALSE) {
      if (!is.na(self$elementid)) {
        if (is.na(self$xml) || (refresh == TRUE)) {
          self$xml = self$get_elem_xml()
        }
      }
      return(self$xml)
    },
    #' @description Gets and returns the model run data for a given model
    #' elementID and scenario runID. Model data will be returned as a zoo or a
    #' data frame depending on user request
    #' @param runid integer run id representing the scenario. Ask the modeling team
    #'   for scenario IDs if you are unsure otherwise see the WSPA Shiny Dashboard
    #'   for more information
    #' @param cached boolean - if TRUE will use recently stored local copy
    #' @param hydrowarmup boolean - if TRUE will trim beginning of model time frame
    #'   to account for potential model warm up as water routes downstream from the
    #'   headwaters and operational rules engage
    #' @param cleanup Logical. Should the function delete the log file create for
    #'   the cached argument? If this is TRUE, the .log files will be deleted after
    #'   download from OM server
    #' @param outaszoo boolean return as a zoo timeseries with numeric mode if TRUE,
    #'   or as data frame if FALSE. Default is TRUE.
    #' @param ds_om RomDataSource for querying model databases to identify run
    #'   log file location
    #' @return timeseries of run file as either data frame or zoo depending on
    #'   user input
    get_run_data = function(
      runid, cached = FALSE, hydrowarmup = TRUE, cleanup = FALSE, outaszoo = TRUE,
      ds_om = FALSE
      ) {
      if (!is.na(self$elementid)) {
        self$prop <- RomProperty$new(self$ds,list(pid=self$pid), TRUE)
      }
      dat <- hydrotools::om_get_rundata(
        self$elementid, runid, site = self$site,
        cached = cached, hydrowarmup = hydrowarmup,
        cleanup = cleanup,  outaszoo = outaszoo, ds_om = self$ds_om)
      return(dat)
    },
    
    #' @description Uses the \code{get_json_prop()} method on this objects data
    #'   source to get model json from this object's PID field. Stores the json
    #'   as a field on this object. This method will then try to populate the
    #'   elementid and riverseg fields on this object based on values in the
    #'   JSON, if they exist. If its a list, the value will be set in
    #'   alphabetical order on the object
    #' @return Nothing
    load_json_model = function() {
      self$json <- self$ds$get_json_prop(self$get_model_pid())
      if (typeof(self$json) == "list") {
        self$json <- self$json[order(names(self$json))]
        if ("om_element_connection" %in% names(self$json)) {
          self$elementid <- self$json$om_element_connection$value
        }
        if ("riverseg" %in% names(self$json)) {
          self$riverseg <- self$json$riverseg$value
        }
      }
    },
    #' @description Calls the \code{load_json_model()} method to load the model
    #'   json and returns it. If the json field on this object is already
    #'   populated, will return what's available
    #' @return json of model from dh_properties as set in
    get_json_model = function() {
      if (typeof(self$json) != "list") {
        self$load_json_model()
      }
      return(self$json)
    },
    #' @description Summarizes all variables that are cast or listened for in
    #'   model broadcast objects (dHOMbroadCastObject) by parsing model json. If
    #'   model JSON is not loaded, will first call \code{load_json_model()}
    #' @return A data.frame of all the variables cast and listened for in this
    #'   model from dHOMbroadCastObject
    get_broadcast_summary = function() {
      if (typeof(self$json) != "list") {
        self$load_json_model()
      }
      #Find each broadcast in the model JSON list, searching by plugin
      broadcastIndex <- lapply(self$json,
                               FUN = function(x){
                                 (length(x) > 1 && !is.null(x$plugin) && x$plugin == 'dHOMbroadCastObject')
                               })
      broadcasts <- self$json[unlist(broadcastIndex)]
      #Summarize the broadcasts into a neat data frame
      castSummary <- lapply(broadcasts, 
                            FUN = function(casti){
                              broadcastParameters <- casti$broadcast_params$value
                              broadParams <- data.frame("BroadcastName"= casti$name,
                                                        "LocalVariable"= broadcastParameters[,1],
                                                        "RemoteVariable"= broadcastParameters[,2],
                                                        "Hub"= casti$broadcast_hub$value,
                                                        "Mode"= casti$broadcast_mode$value,
                                                        "Class"= casti$broadcast_class$value)
                              return(broadParams)
                            })
      castSummary <- do.call(rbind,castSummary)
      #Organize data to be more legible
      castSummary <- castSummary[order(castSummary$Mode,castSummary$LocalVariable),]
      
      return(castSummary)
    },
    #' @description Grabs the original model XML file and converts it to a
    #'   readible list to return to the use
    #' @param elementid target model container to search (OM model ID)
    #' @param oborops target container to search
    #' @return elemxml converted to list
    get_elem_xml= function(elementid = FALSE, oborops='object') {
      if (elementid == FALSE) {
        elementid = self$elementid
      }
      #Get the xml from model db
      raw_xml <- sqldf::sqldf(
        paste(
          "select elem_xml, elemoperators 
           from scen_model_element 
           where elementid =", elementid
        ), 
        connection = self$ds_om$connection
      )
      #If user only wants operators, get those only
      if (oborops == 'operators') {
        rxx = as.character(raw_xml[['elemoperators']])
        rxx = stringi::stri_unescape_unicode(rxx)
        # doing this we get an entry for each inside a wrapper
        exp <- xml2::as_list(xml2::read_xml(paste0("<container>",rxx,"</container>")))
        # now extract from wrapper
        exp <- exp[[1]]
        if (exp[[1]] == "{\"") {
          exp <- exp[2:length(exp)]
        }
        if (exp[[length(exp)]] == "\"}") {
          exp <- exp[1:(length(exp) - 1)]
        }
        # the first and last elements could be the curly braces
        rxp <- list()
        n = 0
        for (i in 1:length(exp)) {
          rstr <- exp[i]
          if (rstr == "\",\"") {
            next 
          }
          n = n + 1
          rsl = stringr::str_length(rstr)
          # strip quotes from beginning and end of string
          if (i == length(exp)) {
            # strip ending "}" from the last element
            if (substr(rstr, rsl - 3, rsl) == "}") {
              rstr <- substr(rstr, 1, rsl - 3)
            }
          }
          rstr <- rstr[[1]]
          if ("name" %in% names(rstr)) {
            rxp[[rstr$name[[1]]]] <- rstr
          } else {
            rxp[[n]] <- rstr
          }
          # todo: use php_unserialize() defined below to handle matrixes
        }
        exp = rxp
      } else {
        trim_xml = raw_xml[['elem_xml']]
        exp <- xml2::read_xml(trim_xml)
      }
      if (!is.list(exp)) {
        exp <- xml2::as_list(exp)
      }
      return(exp)
    },
    #' @description Returns all model elementids that are upstream and
    #'   optionally downstream of the target model with linktypes of 1 (no
    #'   virutal or file links). These VAHydro OM elementids can be used to
    #'   identify related models within a modelElementBase() object
    #' @param elementid target OM elementid to build the tree off of (e.g. the container to search)
    #' @param include_children recurse through children? default = 1
    #' @param max_recursion_level integer how far to search if include_children = 1
    #' @param exclude_custom1 custom1 to exclude (use cova_upstream prevent upstream recursion)
    #' @param target_custom1 custom1 to find
    #' @return dataframe of elementids
    om_element_tree = function(
    elementid=FALSE, include_children=1, max_recursion_level=-1, 
    exclude_custom1=-1, target_custom1=-1) {
      if (elementid == FALSE) {
        elementid = self$elementid
      }
      sql <- paste0(
        "WITH RECURSIVE element_tree AS (
           SELECT p.*, 1 AS level, e.custom1, e.elemname
           FROM map_model_linkages as p
           LEFT JOIN scen_model_element as e
           ON ( e.elementid = p.src_id )
           WHERE p.dest_id = ", elementid, "
             AND linktype = 1
           UNION
           SELECT c.*, p.level + 1 as level, e.custom1, e.elemname
           FROM map_model_linkages as c
           LEFT JOIN scen_model_element as e
           ON ( e.elementid = c.src_id )
           INNER JOIN element_tree as p
           ON (c.dest_id = p.src_id and c.linktype = 1 and ",
             include_children, " = 1)
           WHERE ( (e.custom1 <> '", exclude_custom1, "') 
               OR ('", exclude_custom1, "' = '-1') )
         ), 
         src_prop as (
           SELECT 0 AS level, src.src_id, src.dest_id, e.custom1, e.elemname
           FROM map_model_linkages as src
           LEFT JOIN scen_model_element as e
           ON ( e.elementid = src.src_id )
           WHERE src.src_id = ", elementid, "
             AND linktype = 1
         )
         SELECT level, src_id, dest_id, elemname
         FROM element_tree
         UNION 
         SELECT level, src_id, dest_id, elemname FROM src_prop
         WHERE ((level <= ", max_recursion_level, ") OR (", max_recursion_level, " = -1))
           AND ( (custom1 = '", target_custom1, "') 
           OR ('", target_custom1, "' = '-1') );"
      )
      message(sql)
      elids <- DBI::dbGetQuery(statement = sql, conn =self$ds_om$connection)
      return(elids)
    },
    #' @description Render the CIA brief with basic parameters set by user for
    #'   this model
    #' @param runid runid to summarize
    #' @param export_path path to render the word document
    #' @param github_location library to load rendering code (R markdown), may
    #'   be set in DEQ config file
    #' @param cu_pre_var variable for "BEFORE" flow values e.g. before permit
    #'   implementation
    #' @param cu_post_var variable for "AFTER" flow values e.g. after permit
    #'   implementation
    #' @param doc_title document title page text. The default value, auto, will
    #'   create a title based on the feature name
    #' @param cu_threshold thresholds of change to code yellow, orange, red in
    #'   display CIA tables drawn from \code{om_cu_table()}
    #' @param include_appendices options for appendices like 'hydropower', ...
    #' @return file path of rendered output
    render_cia_brief = function(
    runid, export_path=export_path, github_location=github_location, 
    cu_pre_var = "Qout", cu_post_var="Qout", doc_title = 'auto',
    cu_threshold = c(-10, -20, -30), include_appendices = c()) {
      if (doc_title == 'auto') {
        doc_title = paste('Instream Flows Analysis', self$feature$name)
      }
      rmarkdown::render(
        paste0(github_location,'/vahydro/R/OWS_summaries/model_run_brief.Rmd'), 
        output_file = paste0(export_path, paste0('te_', self$feature$hydrocode, '_', runid,'.docx')), 
        params = list( 
          doc_title = doc_title,
          model_feature = self$feature$hydroid, 
          scenario = runid, model_version = self$version, 
          cu_pre_var = cu_pre_var, cu_post_var=cu_post_var, table_cols = 1, 
          model_pid = self$pid, cu_threshold = cu_threshold,
          image_names = c(), image_descriptions = c(),
          include_appendices = include_appendices
        )
      )
    }
  )
)


# WatershedModelNode ####
#' Watershed Model Node data object
#' @title WatershedModelNode
#' @description Utility class for interacting with a watershed feature/model combo
#' @details This R6 object has standard methods for managing the data and meta
#'   data related to OWS model data for watershed model nodes (e.g. river
#'   segment models). These objects may be initialized with OWS model data. The
#'   objects will store relevant model data and has methods to load related
#'   feautre or model data. Inherits additional methods from
#'   \code{ModelElementBase()}.
#' @importFrom R6 R6Class  
#' @param ds RomDataSource for remote and local storage (required; often
#'   provided in DEQ config files)
#' @param config list of attributes to set/query and used to identify model
#'   elements in datasource
#' @param ds_om RomDataSource for legacy model connection (optional)
#' @return R6Class of type WatershedModelNode
#' @examples \dontrun{
#' riverseg ="JA4_7280_7340"
#' hydrocode=paste0('vahydrosw_wshed_',riverseg)
#' model = WatershedModelNode$new(
#' ds,list(
#'  hydrocode=hydrocode, 
#'  bundle='watershed', 
#'  ftype='vahydro', 
#'  version="vahydro-1.0"),
#'  ds_om=ds_om
#'  )
#'  }
#' @export WatershedModelNode
WatershedModelNode <- R6Class(
  "WatershedModelNode",
  inherit = ModelElementBase,
  public = list(
    #' @field ds RomDataSource often provided in DEQ config files and features a
    #'   local data storage or a connection to a database/RESTful service
    ds = NA,
    #' @field ds_om RomDataSource points to legacy model database and may also
    #'   be provided in DEQ config file upon request to OWS modelling staff
    ds_om = NA,
    #' @field hydroid unique ID from dh_feature database to identify the
    #'   physical feature that is or has been modelled by OWS
    hydroid = NA,
    #' @field hydrocode non-numeric identifier in dh_feature that often defines
    #'   external data source connections or identifiers
    hydrocode = NA,
    #' @field bundle type of feature in dh_feature. See ReadMe for more details.
    bundle = NA,
    #' @field ftype sub-type of feature in dh_feature. See ReadMe for more details.
    ftype = NA,
    #' @field feature a \code{RomFeature} entity that has found a valid feature in dh_feature
    feature = NA,
    #' @field pid integer identifier of the model as found in dh_properties
    pid = NA,
    #' @field version descriptive code for the model version. Often 'vahydro-1.0'
    version = NA,
    #' @field prop a RomProperty that is defined by the model base property
    prop = NA,
    #' @field json Modelling data (inputs) JSON
    json = NA,
    #' @field elementid An integer identifier of the OM model element
    elementid = NA,
    #' @field rocode describes runoff type default = 'cbp6_lrseg'
    rocode = 'cbp6_lrseg',
    #' @field name The model name
    name = NA,
    #' @field riverseg The riverseg code defined for the watershed node in VA
    #'   Hydro OM model (often derived or related to the river segment codes
    #'   used in the CB Watershed Model)
    riverseg = NA,
    #' @description
    #' Initialize a WatershedModelNode() instance, returning an R6 object that is
    #' now populated with model data in its fields through queries of the
    #' provided ds using the \code{ModelElementBase$initialize()} inherited method.
    #' This object will also have numerous methods that are described in 
    #' \code{?WatershedModelNode()}.
    #' @param ds RomDataSource object mandatory. This is most often created in
    #'   DEQ config files and will feature connections to local or OWS data
    #'   bases
    #' @param config list of attributes to set, may include pid, hydroid,
    #'   hydrocode, feature, bundle, etc. These will be used in the
    #'   \code{get_model()} and \code{get_feature()} methods to identify the
    #'   users model and feature
    #' @param ds_om RomDataSource object pointing to OM (optional)
    #' @param site URI base for the legacy model scripts assumes global var
    #'   omsite exists for default (as often created in DEQ config files)
    #' @param load_json Logical, default FALSE. Should the method 
    #' \code{get_json_model()} be called on initialize?
    #' @return object instance
    initialize = function(ds, config = list(), ds_om=NA, site=omsite, 
                          load_json = FALSE) {
      super$initialize(ds, config, ds_om, site=omsite, load_json = load_json)
    },
    #' @description
    #' Based on the rocode field (default is cbp6_lrseg), return a list of model
    #' OM elementids that correspond to the runoff models upstream by leveraging
    #' the inherited \code{om_element_tree()} method
    #' @return list of elementids corresponding to runoff props uses rocode prop to filter
    get_runoff_elids = function() {
      # TBD
      # try to load dH linkages
      #self$json = self$get_json_model()
      #if ('1. Local Runoff Inflows' %in% names(self$json)) {
      #  ro = find_name(self$json, '1. Local Runoff Inflows')
      #}
      # query ds_om for
      if (!is.logical(self$ds_om)) {
        exclude_custom1 = "cova_upstream"
        include_children = 1
        max_recursion_level=4
        target_custom1 = self$rocode
        elementid = self$elementid
        elids = self$om_element_tree(elementid, include_children, max_recursion_level, exclude_custom1, target_custom1)
      }
      return(elids)
    },
    #' @description
    #' Uses \code{usgs_nearest_gage()} to find all intersecting USGS gaged
    #' watersheds and returns that with a drainage area closest to the target
    #' watershed feature (i.e. the feature in the feature field on this object)
    #' drainage area
    #' @return data frame with the closest gage
    nearest_gage = function() {
      usgs_nearest_gage(watershed_feature = self$feature,
                        watershed_json = self$get_json_model(),
                        ds = self$ds)
    },
    #' @description Coming Soon!!!
    #'   Render the detailed CIA R markdown with basic parameters set
    #'   by user for this model
    #' @param runids runids to summarize
    #' @param export_path path to render the word document
    #' @param github_location library to load rendering code (R markdown), may
    #'   be set in DEQ config file
    #' @return file path of rendered output
    render_cia_detailed = function(runids, export_path, github_location) {
      # TBD
      return(FALSE)
    },
    #' @description Render the CIA brief R markdownd with basic parameters set
    #'   by user for this model. This method calls the inherited
    #'   \code{ModelElementBase$render_cia_brief()} method and is largely
    #'   identical to that method, but was included here for future
    #'   customization
    #' @param runid runid to summarize
    #' @param export_path ath to render the word document
    #' @param github_location library to load rendering code (R markdown), may
    #'   be set in DEQ config file
    #' @param cu_pre_var variable for "BEFORE" flow values e.g. before permit
    #'   implementation
    #' @param cu_post_var variable for "AFTER" flow values e.g. after permit
    #'   implementation
    #' @param doc_title document title page text. The default value, auto, will
    #'   create a title based on the feature name
    #' @param cu_threshold thresholds of change to code yellow, orange, red in
    #'   display CIA tables drawn from \code{om_cu_table()}
    #' @param include_appendices options for appendices like 'hydropower', ...
    #' @return file path of rendered output
    render_cia_brief = function(
      runid, export_path=export_path, github_location=github_location, 
      cu_pre_var = "Qout", cu_post_var="Qout", doc_title = 'auto',
      cu_threshold = c(-10, -20, -30), include_appendices = c()) {
      if (doc_title == 'auto') {
        doc_title = paste('Instream Flows Analysis', self$feature$name)
      }
      super$render_cia_brief(
        runid, export_path, github_location, 
        cu_pre_var, cu_post_var, doc_title,
        cu_threshold, include_appendices
      )
    },
    #' @description Render gage vs model calibration description markdown. This
    #'   markdown will provide information about how gage and model flows
    #'   compare.
    #'   \code{ModelElementBase$render_cia_brief()} method and is largely
    #'   identical to that method, but was included here for future
    #'   customization
    #' @param runid runid to summarize
    #' @param export_path where to render the word document to
    #' @param gage A USGS gage to compare model flows to. If gage is set to
    #'   auto, the \code{nearest_gage()} method will be called and the selected
    #'   gage used automatically
    #' @param github_location library to load rendering code (R markdown), may
    #'   be set in DEQ config file
    gage_vs_model = function(
    runid, gage='auto', export_path=export_path, github_location = github_location) {
      if (gage == 'auto') {
        gage = self$nearest_gage()
      } 
      gage_info = dataRetrieval::readNWISsite(gage$gageid)
      render_params <- usgs_calib_rarray(self$json, gage_info, runid)
      rmarkdown::render(
        paste0(github_location,'/hydro-tools/USGS/gage_vs_model.Rmd'),
        output_file = paste0(
          export_path, 
          gage_info$site_no, '_',
          self$riverseg,".docx"
        ),
        params = render_params
      )
    }
  )
)


# WaterSupplyElement ####
#' Watershed Model Node data object
#' @title WaterSupplyElement
#' @description Utility class for interacting with a facility feature/model combo
#' @details This R6 object has standard methods for managing the data and meta
#'   data related to OWS model data for water supply element models (e.g.
#'   facility models). These objects may be initialized with OWS model data. The
#'   objects will store relevant model data and has methods to load related
#'   feautre or model data. Inherits additional methods and fields from
#'   \code{ModelElementBase()}.
#' @importFrom R6 R6Class  
#' @param ds RomDataSource for remote and local storage (required; often
#'   provided in DEQ config files)
#' @param config list of attributes to set/query and used to identify model
#'   elements in datasource
#' @param ds_om RomDataSource for legacy model connection (optional)
#' @return R6Class of type WaterSupplyElement
#' @seealso WatershedModelNode
#' @examples \dontrun{
#' 
#' library(hydrotools)
#'basepath <- '/var/www/R'
#'source(paste0('/var/www/R','/config.R'))
#'#Load ACSA Model:
#'model_obj <- hydrotools::WaterSupplyElement$new(
#'  ds, ds_om = ds_om,
#'  config = list(
#'    pid = 8192075, 
#'    model_version = "vahydro-1.0"),
#'  site = omsite)
#'
#'model_obj$load_json_model()
#'View(model_obj$json)
#'model_obj$elementid
#'
#'ac_600 <- model_obj$get_run_data(runid = 600,outaszoo = FALSE, ds_om = ds_om)
#'  }
#' @export WaterSupplyElement
WaterSupplyElement <- R6Class(
  "WaterSupplyElement",
  inherit = ModelElementBase,
  public = list(
    #' @field OMFacility The OMFacility object to represent this facility
    OMFacility = NA,
    #' @description
    #' Initialize a WaterSupplyElement() instance, returning an R6 object that
    #' is now populated with model data in its fields through queries of the
    #' provided ds using the \code{ModelElementBase$initialize()} inherited
    #' method. This object will also have numerous methods that are described in
    #' \code{?WaterSupplyElement()}.
    #' @param ds RomDataSource object mandatory. This is most often created in
    #'   DEQ config files and will feature connections to local or OWS data
    #'   bases
    #' @param config list of attributes to set, may include pid, hydroid,
    #'   hydrocode, feature, bundle, etc. These will be used in the
    #'   \code{get_model()} and \code{get_feature()} methods to identify the
    #'   users model and feature
    #' @param ds_om RomDataSource object pointing to OM (optional)
    #' @param site URI base for the legacy model scripts assumes global var
    #'   omsite exists for default (as often created in DEQ config files)
    #' @param load_json Logical, default FALSE. Should the method 
    #' \code{get_json_model()} be called on initialize?
    #' @return object instance
    initialize = function(ds, config = list(), ds_om=NA, site=omsite,
      load_json = FALSE) {
      super$initialize(ds, config, ds_om, site=omsite, load_json = load_json)
    },
    #' @description
    #' Based on the rocode field (default is cbp6_lrseg), return a list of model
    #' OM elementids that correspond to the runoff models upstream by leveraging
    #' the inherited \code{om_element_tree()} method
    #' @return list of elementids corresponding to runoff props uses rocode prop to filter
    get_runoff_elids = function() {
      # TBD
      # try to load dH linkages
      #self$json = self$get_json_model()
      #if ('1. Local Runoff Inflows' %in% names(self$json)) {
      #  ro = find_name(self$json, '1. Local Runoff Inflows')
      #}
      # query ds_om for
      if (!is.logical(self$ds_om)) {
        exclude_custom1 = "cova_upstream"
        include_children = 1
        max_recursion_level=4
        target_custom1 = self$rocode
        elementid = self$elementid
        elids = self$om_element_tree(elementid, include_children, max_recursion_level, exclude_custom1, target_custom1)
      }
      return(elids)
    },
    #' @description
    #' Uses \code{usgs_nearest_gage()} to find all intersecting USGS gaged
    #' watersheds and returns that with a drainage area closest to the target
    #' feature (i.e. the feature in the feature field on this object) drainage
    #' area
    #' @return data frame with the closest gage
    nearest_gage = function() {
      usgs_nearest_gage(watershed_feature = self$feature,
                        watershed_json = self$get_json_model(),
                        ds = self$ds)
    },
    #' @description Set fac_current_mgy and current_mgy model properties using
    #'   foundation data. fac_current_mgy represents the five year average usage
    #'   of the facility, and current_mgy represent the five year average usage
    #'   of the measuring point in the model. The facility usage may be used for
    #'   both properties by leaving mp_hydroid as NULL
    #' @param mp_hydroid Numeric or NULL. If NULL, facility level data is used
    #' to set model parameters. If numeric, withdrawals for that measuring point
    #' are used to populate model parameters assuming its a valid measuring
    #' point on that facility
    #' @return A list containing the model properties fac_current_mgy and
    #'   current_mgy as RomProperties, now with newly set propvalues.
    set_common_demand = function(mp_hydroid){
      #Set facility five year average using the data set on the facility feature
      wd_current_mgy <- self$feature$get_prop("wd_current_mgy")$propvalue
      fac_current_mgy <- self$prop$set_prop("fac_current_mgy", wd_current_mgy)
      
      #Set the MP five year average using the data set on the MP feature
      if(is.null(mp_hydroid)){
        #If no MP propvided, use the facility
        mp_use <- wd_current_mgy
        
      }else{
        #Find the measuring point
        mp_feature <- RomFeature$new(
          ds, 
          config = list(hydroid = mp_hydroid), 
          TRUE)
        #Verify measuring point is properly linked to parent
        if(mp_feature$parent_id == self$hydroid &&
           mp_feature$bundle == "intake"){
          #Set current measuring point useage
          mp_use <- mp_feature$get_prop("wd_current_mgy")$propvalue
          
        }else{
          stop("No valid MP found using the provided hydroid on feature ",self$hydroid)
        }
      }
      #Set MP use
      current_mgy <- self$prop$set_prop("current_mgy", mp_use)
      
      message("fac_current_mgy set to ",wd_current_mgy, "MGY")
      message("current_mgy set to ",mp_use," MGY")
      
      return(
        list(
          current_mgy = current_mgy,
          fac_current_mgy = fac_current_mgy
        )
      )
    },
    #' @description Set sw_frac and gw_frac using the facility feature
    #'   properties which are updated on an annual basis with the foundation
    #'   data
    #' @return A list containing the model properties sw_frac and
    #'   gw_frac as RomProperties, now with newly set propvalues.
    set_gwsw_fracs = function(){
      #Set groundwater and surface water fractions based on those of the
      #facility
      sw_frac <- self$prop$set_prop(
        "sw_frac",
        self$feature$get_prop("sw_frac")$propvalue
      )
      gw_frac <- self$prop$set_prop(
        "gw_frac",
        self$feature$get_prop("gw_frac")$propvalue
      )
      
      return(
        list(
          sw_frac,
          gw_frac
        )
      )
    },
    #' @description Set historic_annual and historic_monthly_pct model
    #'   properties using foundation data for the facility (by leaving
    #'   mp_hydroid as NULL) or a given measuring point of the facility.
    #'   historic_annual is simply set to be a data.frame of annual useage and
    #'   historic_monthly_pct is set to the average usage each month compared to
    #'   annual use over the course of startYear - endYear. The set properties
    #'   are returned.
    #' @param mp_hydroid Numeric or NULL. If NULL, facility level data is used
    #' to set model parameters unless more than one measuring point exists. If
    #' numeric, withdrawals for that measuring point are used to populate model
    #' parameters
    #' @param startYear Numeric. The start of the analysis e.g. the first year
    #'   to include when calculating historic percentage use, typically done
    #'   over a five year period
    #' @param endYear Numeric. The end of the analysis e.g. the final year
    #'   to include when calculating historic percentage use, typically done
    #'   over a five year period
    #' @param onedrive_location The relative location of the OWSPA folder, used
    #'   to identify the location of the foundation datasets
    #' @return A list containing the model properties historic_annual and
    #'   historic_monthly_pct as RomProperties, now with newly set propvalues.
    set_historic = function(mp_hydroid, startYear, endYear, 
                            onedrive_location = onedrive_location){
      ## OMFacility Init ####
      #If the OMFacility has not been populated, create it
      if(!inherits(self$OMFacility, "OMFacility")){
        self$OMFacility <- OMFacility$new(hydroid = self$hydroid,
                                          onedrive_location = onedrive_location)
      }
      if(!inherits(self$OMFacility,"OMFacility")){
        stop("Non-facility data detected, double check this instance's feature")
      }
      
      ## Get MP Data ####
      #Cannot function if user does not specify MP hydroid and the facility has
      #multiple
      if(
        is.null(mp_hydroid) &&
         length(unique(self$OMFacility$foundation_annual$MP_Hydroid)) > 1){
        stop("This facility has more than one measuring point - please specify
        the MP hydroid to proceed")
      }else if(is.null(mp_hydroid)){
        mp_data <- self$OMFacility$facility_annual
      }else{
        mp_data <- self$OMFacility$foundation_annual[
          self$OMFacility$foundation_annual$MP_Hydroid == mp_hydroid,
          c("year", "wd_mgy")
        ]
      }
      
      #Historic use percentages
      his_pctg <- self$OMFacility$calc_historic_percentatge(
        mp_hydroid = mp_hydroid, startYear = startYear, endYear = endYear
      )
      
      
      ## Set values ####
      ### Historic Annual ####
      #Set the historic_annual to be up to date to current foundation:
      historic_annual <- self$prop$get_prop("historic_annual")
      newHistoric <- data.frame(
        c('thisyear',mp_data$year),
        c('total_mg',mp_data$wd_mgy)
      )
      names(newHistoric) <- NULL
      historic_annual$data_matrix <- newHistoric
      historic_annual$save(TRUE)
      
      ### Historic Pctg ####
      #Now update the historic percentages:
      historic_monthly_pct <- self$prop$get_prop('historic_monthly_pct')
      #Add the names as the first row as expected by model:
      mo_summary <- rbind(names(his_pctg),his_pctg)
      names(mo_summary) <- NULL
      historic_monthly_pct$data_matrix <- mo_summary
      historic_monthly_pct$save(TRUE)
      
      return(
        list(
          historic_annual = historic_annual,
          historic_monthly_pct = historic_monthly_pct
        )
      )
    },
    #' @description Calculate consumption for the facility by using the winter
    #'   base rate method described in the 2020 state water resources plan and as
    #'   noted in https://github.com/HARPgroup/vahydro/issues/1419 or by comparing
    #'   VPDES discharge DMRs for a selected outfall to the foundation water
    #'   withdrawal data for this facility. Set the model property
    #'   consumption_monthly with these values
    #' @param method Character. "wbr" indicates that the winter base method
    #'   should be used to calculate consumption as described in the 2020 State
    #'   Water Resources Plan. 'VPDES' will compare to the user input VPDES
    #'   permit and outfall(s)
    #' @return The consumption_monthly model property as a RomProperty, now
    #'   updated with new values
    calc_consumtpion = function(method = "wbr"){
      
      if(method == "wbr"){
        # Calculate using Winter Base Rate method:
        # get fraction of annual from February
        historic_monthly_pct <- pdm_model$get_prop('historic_monthly_pct')
        consumption_monthly <- pdm_model$get_prop('consumption_monthly')
        pct_matrix <- historic_monthly_pct$data_matrix[-1,]
        Ff <- as.numeric(pct_matrix[2,2])
        
        for (i in 1:nrow(pct_matrix)) {
          wr <- pct_matrix[i,]
          Fx <- as.numeric(wr[2])
          # set defaults
          consumption_monthly$data_matrix[i,2] <- 0.0
          if (Ff == 0) {
            cufrac <- 0.0
          } else {
            if (Fx > 0) {
              # if this month has non-zero withdrawal we calculate CU
              cufrac <- (1.0 - ( (lubridate::days_in_month(i) * Ff) / (28 * Fx) ))
              if (cufrac < 0) {
                cufrac <- 0.0
              }
            } else {
              cufrac <- 0.0
            }
          }
          consumption_monthly$data_matrix[i,2] <- cufrac
          message(paste("Mo frac:", i, pct_matrix[i,2], Ff, Fx, "=", cufrac))
        }
        consumption_monthly$save(TRUE)
      }
      
      return(consumption_monthly)
    },
    #' @description Coming Soon!!!
    #'   Render the detailed CIA R markdown with basic parameters set
    #'   by user for this model
    #' @param runids runids to summarize
    #' @param export_path path to render the word document
    #' @param github_location library to load rendering code (R markdown), may
    #'   be set in DEQ config file
    #' @return file path of rendered output
    render_cia_detailed = function(runids, export_path, github_location) {
      # TBD
      return(FALSE)
    },
    #' @description Render the CIA brief R markdownd with basic parameters set
    #'   by user for this model. This method calls the inherited
    #'   \code{ModelElementBase$render_cia_brief()} method and is largely
    #'   identical to that method, but was included here for future
    #'   customization
    #' @param runid runid to summarize
    #' @param export_path path to render the word document
    #' @param github_location library to load rendering code (R markdown), may
    #'   be set in DEQ config file
    #' @param cu_pre_var variable for "BEFORE" flow values e.g. before permit
    #'   implementation
    #' @param cu_post_var variable for "AFTER" flow values e.g. after permit
    #'   implementation
    #' @param doc_title document title page text. The default value, auto, will
    #'   create a title based on the feature name
    #' @param cu_threshold thresholds of change to code yellow, orange, red in
    #'   display CIA tables drawn from \code{om_cu_table()}
    #' @param include_appendices options for appendices like 'hydropower', ...
    #' @return file path of rendered output
    render_cia_brief = function(
    runid, export_path=export_path, github_location=github_location, 
    cu_pre_var = "Qintake", cu_post_var="Qintake", doc_title = 'auto',
    cu_threshold = c(-10, -20, -30), include_appendices = c()) {
      if (doc_title == 'auto') {
        doc_title = paste('Instream Flows Analysis', self$feature$name)
      }
      super$render_cia_brief(
        runid, export_path, github_location, 
        cu_pre_var, cu_post_var, doc_title,
        cu_threshold, include_appendices
      )
    }
  )
)


# HydroImpoundment ####
#' Reservoir object
#' @title HydroImpoundment
#' @description Utility class for interacting with an impoundment feature/model combo
#' @details This R6 object has standard methods for managing the data and meta
#'   data related to OWS model data for impoundments (often contained in river
#'   segment or feature models). These objects may be initialized with OWS model
#'   data. The objects will store relevant model data and has methods to load
#'   related feautre or model data. Inherits additional methods from
#'   \code{ModelElementBase()}.
#' @importFrom R6 R6Class  
#' @param ds RomDataSource for remote and local storage (required; often
#'   provided in DEQ config files)
#' @param config list of attributes to set/query and used to identify model
#'   elements in datasource
#' @param ds_om RomDataSource for legacy model connection (optional)
#' @return R6Class of type HydroImpoundment
#' @seealso WatershedModelNode
#' @examples NA
#' @export HydroImpoundment
HydroImpoundment <- R6Class(
  "HydroImpoundment",
  inherit = ModelElementBase,
  public = list(
    #' @description
    #' Initialize a HydroImpoundment() instance, returning an R6 object that is
    #' now populated with model data in its fields through queries of the
    #' provided ds using the \code{ModelElementBase$initialize()} inherited method.
    #' This object will also have numerous methods that are described in 
    #' \code{?HydroImpoundment()}.
    #' @param ds RomDataSource object mandatory. This is most often created in
    #'   DEQ config files and will feature connections to local or OWS data
    #'   bases
    #' @param config list of attributes to set, may include pid, hydroid,
    #'   hydrocode, feature, bundle, etc. These will be used in the
    #'   \code{get_model()} and \code{get_feature()} methods to identify the
    #'   users model and feature
    #' @param ds_om RomDataSource object pointing to OM (optional)
    #' @param site URI base for the legacy model scripts assumes global var
    #'   omsite exists for default
    #' @param load_json Logical, default FALSE. Should the method 
    #' \code{get_json_model()} be called on initialize?
    #' @return object instance
    initialize = function(ds, config = list(), ds_om=NA, site=omsite,
                          load_json = FALSE) {
      super$initialize(ds, config, ds_om, site=omsite, load_json = load_json)
    },
    #' @param storage lookup/interpolate by storage
    #' @param stage lookup/interpolate by stage
    #' @param surface_area lookup/interpolate by surface area
    #' @return file path of rendered output
    ssa_lookup = function(storage=FALSE, stage=FALSE, surface_area=FALSE) {
      # Will return a lookup based on the first matching non-FALSE argument
      svals = FALSE
      json = self$get_json_model()
      if ( !("storage_stage_area" %in% names(json)) ){
        message("Cannot locate storage_stage_area property on", self$feature$name)
        return(FALSE)
      }
      # TODO: migrate this into the dHDataMatrix plugin?
      raw_table = self$json$storage_stage_area$matrix$value
      if (as.character(raw_table[1,1]) == "storage") {
        raw_table = raw_table[-1,]
      }
      rownames(raw_table) <- NULL # insure these are indexed beginning at 1
      colnames(raw_table) <- c('storage', 'stage', 'surface_area')
      #interpolate the input stage storage area using the standard methods
      #provided by the openmi.om.matrix
      ssa = openmi.om.matrix$new()
      ssa$datamatrix <- as.matrix(
        raw_table
      )
      ssa$datamatrix = apply(ssa$datamatrix, 2, FUN=as.numeric)
      ssa$rowtype = as.integer(2)
      ssa$colindex = 'val'
      
      if (is.numeric(storage)) {
        svals = ssa$findMatch(ssa$datamatrix, storage, "storage", 1)
      } else if (is.numeric(stage)) {
        svals = ssa$findMatch(ssa$datamatrix, stage, "stage", 1)
      } else if (is.numeric(surface_area)) {
        svals = ssa$findMatch(ssa$datamatrix, surface_area, "surface_area", 1)
      }
      return(svals)
    }
  )
)

# Note: use this for special PHP serialized things like the matrix property of flowbys and DataMatrix objects
php_unserialize <- function(string){
  # from: https://stackoverflow.com/questions/38820191/how-to-read-php-serialize-data-in-r
  first <- unlist(strsplit(string, "\\{|\\}", fixed=F))
  inside_array <- unlist(strsplit(first[-1], ";", fixed=T))
  infomation_type <- substr(inside_array, 1,1)
  
  if(any(nchar(gsub("s|i", "", unique(infomation_type) )) != 0)){
    stop("unknow datatype in serilize data")
  }
  inside_array_s <- rep(NA, length(inside_array))
  
  pos <- infomation_type == "s"
  string_length <- as.numeric(sapply(strsplit(inside_array, ":", fixed=T), function(x) x[2]))[pos]
  inside_array_s[pos] <- substr(inside_array[pos], nchar(string_length)+4, nchar(inside_array[pos]))
  
  pos <- infomation_type == "i"
  inside_array_s[pos] <- substr(inside_array[pos],3,nchar(inside_array[pos]))
  
  # create key and value for each elment
  key <- inside_array_s[seq(1,length(inside_array_s),2)]
  value <- inside_array_s[seq(2,length(inside_array_s),2)]  
  
  return(cbind(key, value))
}
