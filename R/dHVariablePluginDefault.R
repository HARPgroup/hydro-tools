#' Base entity data object
#' @title dHVariablePluginDefault
#' @description Handler class for property entities (and timeseries if needed)
#' @details Has standard methods for managing data and meta data
#' @importFrom R6 R6Class  
#' @param datasource optional RomDataSource for remote and local storage
#' @param config list of attributes to set
#' @return reference class of type openmi.om.base.
#' @seealso NA
#' @examples NA
#' @export dHVariablePluginDefault
dHVariablePluginDefault <- R6Class(
  "dHVariablePluginDefault",
  public = list(
    #' @field name what is it called
    name = NA,
    #' @field object_class model object type
    object_class = FALSE,
    #' @field entity_bundle model object type
    entity_bundle = FALSE,
    #' @param config list of attributes to set, see also: to_list() for format
    #' @return object instance
    initialize = function(config = list()) {
      #message("Created plugin")
    },
    #' @param entity a valid RomEntity object
    #' @return object instance
    populate = function(entity) {
      # add all child components
      # sub classes will do things here
      return(TRUE)
    },
    #' @return names that come from json as string values
    om_codenames = function() {
      return(c('description'))
    },
    #' @return names that come from json as numeric values
    om_valnames = function() {
      return(c('debug', 'cacheable'))
    },
    #' @param entity the local object to work on 
    #' @return an updated config if necessary or FALSE if it fails
    exportOpenMI = function(entity) {
      # creates an array that can later be serialized as json, xml, or whatever
      export = self$exportOpenMIBase(entity);
      # # load subComponents 
      # # @todo: figure this out so that other chains work better.
      # children <- self$datasource$propvalues()
      #   foreach (thischild in children) {
      #     if (exists(export[thischild$propname])) {
      #       # should we override this as the base class has already set a value ?
      #     }
      #     sub_entity = is_object(entity[[thisname]]) 
      #     ? $entity->{$thisname} 
      #     : om_load_dh_property($entity, $thisname, TRUE);
      #     $plugin = dh_variables_getPlugins($sub_entity);
      #     #dpm($plugin,'plugin');
      #     if (is_object($plugin) and method_exists($plugin, 'exportOpenMI')) {
      #       $sub_export = $plugin->exportOpenMI($sub_entity);
      #       $has_plug = TRUE;
      #     } else {
      #       $has_plug = FALSE;
      #       $sub_export = array(
      #         $sub_entity->propname => array(
      #           'host' => $_SERVER['HTTP_HOST'], 
      #           'id' => $sub_entity->pid, 
      #           'name' => $sub_entity->propname, 
      #           'value' => $sub_entity->propvalue, 
      #           'code' => $sub_entity->propcode, 
      #         )
      #       );
      #     }
      #     $export[$entity->propname][$thisname] = $sub_export[$sub_entity->propname];
      #   }
      return(export)
    },
    #' @param entity the local object to work on 
    #' @return an updated config if necessary or FALSE if it fails
    exportOpenMIBase = function(entity) {
      export = list(
        id=entity$pid,
        name=entity$propname,
        object_class=self$object_class, 
        plugin=class(self)[1],
        value=entity$propvalue,
        code=entity$propcode
      )
      return(export)
    },
    #' @param entity the local object to work on 
    #' @param export list of properties and subproperties to export
    exportOpenMIpost = function(entity, export){
      #Allows modification of exported property lists prior to JSON conversion
      return(export)
    },
    #' @param openmi_list the open MI export array/list to work on
    #' @return a Rom importable config or FALSE if it fails
    fromOpenMIBase = function(openmi_list) {
      rom_list = list(
        pid=openmi_list$id,
        propname=openmi_list$name,
        propvalue=openmi_list$value,
        propcode=openmi_list$code
      )
      return(rom_list)
    },
    #' @param om_list the simple OM format export array/list to work on
    #' @return properly formatted list to be used by RomProperty$from_list() FALSE if not successful
    fromOM = function(om_list) {
      # handles expected sub-components, and also knows whether or not the value is a str or num
      # OM entity lists should be mostly 1 deep, that is, a sub-comp can have other components
      # at the first level but will not have them as the 2nd level, so we do not recurse
      from_list = list()
      nms = names(om_list)
      if (!("name" %in% nms)) {
        return(FALSE)
      }
      from_list$propname = om_list$name
      for (n in self$om_codenames()) {
        if (!is.na(om_list[[n]])) {
          from_list[[n]] = list(
            propname = n,
            propvalue = NULL,
            propcode = as.character(om_list[[n]])
          )
        }
      }
      for (n in self$om_valnames()) {
        if (!is.null(om_list[[n]])) {
          from_list[[n]] = list(
            propname = n,
            propvalue = as.character(om_list[[n]]),
            propcode = NULL
          )
        }
      }
      # base case has low expectations as it may be a container so it returns just the name
      return(from_list)
    },
    #' @return detailed information about this object in markdown list format
    param_info = function() {
      info = "Information about object and it's parameters
      - propname: name of the object
      - propvalue: numeric value "
      return(info)
    }
  )
)

#' Timeseries file OM object
#' @title dHOMTimeseriesFile
#' @description Handler class for timeseries files in OM
#' @details Has standard methods for managing data and meta data for timeseries
#'   file class objects in OM, most often used in impoundment or land segment
#'   meteorology
#' @importFrom R6 R6Class
#' @param entity list or object with entity info
#' @return reference class of type openmi.om.base.
#' @export dHOMTimeseriesFile
dHOMTimeseriesFile <- R6Class(
  "dHOMTimeseriesFile",
  inherit = dHVariablePluginDefault,
  public = list(
    #' @field name what is it called
    name = NA,
    #' @field object_class model object type
    object_class = 'timeSeriesFile',
    
    #' @param config list of attributes to set, see also: to_list() for format
    #' @return object instance
    initialize = function(config = list()) {
      #message("Created plugin")
    },
    #' @param entity the local object to work on 
    #' @return an updated config if necessary or FALSE if it fails
    exportOpenMIBase = function(entity) {
      export = list(
        id = entity$pid,
        name = entity$propname,
        object_class = self$object_class, 
        plugin = class(self)[1]
      )
      return(export)
    }
  )
)


#' Equation meta-model object
#' @title dHOMEquation
#' @description Handler class for property entities (and timeseries if needed)
#' @details Has standard methods for managing data and meta data
#' @importFrom R6 R6Class  
#' @param entity list or object with entity info
#' @return reference class of type openmi.om.base.
#' @seealso NA
#' @examples NA
#' @export dHOMEquation
dHOMEquation <- R6Class(
  "dHOMEquation",
  inherit = dHVariablePluginDefault,
  public = list(
    #' @field name what is it called
    name = NA,
    #' @field object_class model object type
    object_class = 'Equation',
    #' @param config list of attributes to set, see also: to_list() for format
    #' @return object instance
    initialize = function(config = list()) {
      #message("Created plugin")
    },
    #' @return names that come from json as string values
    om_valnames = function() {
      nms = unique(
        c( c('defaultval', 'nanvalue', 'strictnull', 'nonnegative', 'minvalue'), super$om_valnames() )
      )
      return(nms)
    },
    #' @return names that come from json as numeric values
    om_codenames = function() {
      nms = unique(
        c( c('equation', 'engine'), super$om_valnames() )
      )
      return(nms)
    },
    #' @param entity the local object to work on 
    #' @return an updated config if necessary or FALSE if it fails
    exportOpenMIBase = function(entity) {
      export = super$exportOpenMIBase(entity)
      export$value = entity$propcode
      export$equation = list(
        name='equation',
        value=entity$propcode
      )
      return(export)
    }
  )
)


#' Numeric Constant meta-model object
#' @title dHOMConstant
#' @description Simple class to hold numeric values
#' @details Has standard methods for managing data and meta data
#' @importFrom R6 R6Class  
#' @param entity list or object with entity info
#' @return reference class of type openmi.om.base.
#' @seealso NA
#' @examples NA
#' @export dHOMConstant
dHOMConstant <- R6Class(
  "dHOMConstant",
  inherit = dHVariablePluginDefault,
  public = list(
    #' @field name what is it called
    name = NA,
    #' @field object_class model object type
    object_class = FALSE,
    
    #' @param config list of attributes to set, see also: to_list() for format
    #' @return object instance
    initialize = function(config = list()) {
      #message("Created plugin")
    },
    #' @param entity the local object to work on 
    #' @return an updated config if necessary or FALSE if it fails
    exportOpenMIBase = function(entity) {
      export = list(
        id=entity$pid,
        name=entity$propname,
        value=entity$propvalue
      )
      if (is.na(export$value)) {
        # NA is not always handled outside R
        export$value = 0.0
      }
      return(export)
    }
  )
)

#' Text Constant meta-model object
#' @title dHOMAlphanumericConstant
#' @description Simple class to hold string values
#' @details Has standard methods for managing data and meta data
#' @importFrom R6 R6Class  
#' @param entity list or object with entity info
#' @return reference class of type openmi.om.base.
#' @seealso NA
#' @examples NA
#' @export dHOMAlphanumericConstant
dHOMAlphanumericConstant <- R6Class(
  "dHOMAlphanumericConstant",
  inherit = dHVariablePluginDefault,
  public = list(
    #' @field name what is it called
    name = NA,
    #' @field object_class model object type
    object_class = FALSE,
    #' @param config list of attributes to set, see also: to_list() for format
    #' @return object instance
    initialize = function(config = list()) {
      #message("Created plugin")
    },
    #' @param entity the local object to work on 
    #' @return an updated config if necessary or FALSE if it fails
    exportOpenMIBase = function(entity) {
      # NOTE: this one does not use the parent, as it is handled oddly by OM if we do
      export = list(
        id=entity$pid,
        name=entity$propname,
        value=entity$propcode
      )
      return(export)
    }
  )
)


#' @title dHOMPublicVars
#' @description Text that can be any of public vars list
#' @details Has standard methods for managing data and meta data
#' @importFrom R6 R6Class  
#' @param entity list or object with entity info
#' @return reference class of type openmi.om.base.
#' @seealso NA
#' @examples NA
#' @export dHOMAlphanumericConstant
dHOMPublicVars <- R6Class(
  "dHVarImage",
  inherit = dHOMAlphanumericConstant
)

#' Image URL pointer
#' @title dHVarImage
#' @description Simple class to hold string values
#' @details Has standard methods for managing data and meta data
#' @importFrom R6 R6Class  
#' @param entity list or object with entity info
#' @return reference class of type openmi.om.base.
#' @seealso NA
#' @examples NA
#' @export dHVarImage
dHVarImage <- R6Class(
  "dHVarImage",
  inherit = dHVariablePluginDefault,
  public = list(
    #' @field name what is it called
    name = NA,
    #' @field object_class model object type
    object_class = "dHVarImage",
    #' @param config list of attributes to set, see also: to_list() for format
    #' @return object instance
    initialize = function(config = list()) {
      #message("Created plugin")
    },
    #' @param entity the local object to work on 
    #' @return an updated config if necessary or FALSE if it fails
    exportOpenMIBase = function(entity) {
      # note: we export 'code' attribute but should deprecate in favor of 'value'
      export = super$exportOpenMIBase(entity)
      export$code = entity$propcode
      export$value = entity$propcode
      return(export)
    }
  )
)
#' Object class of meta-model object
#' @title dHOMObjectClass
#' @description Simple class to hold text values
#' @details Has standard methods for managing data and meta data
#' @importFrom R6 R6Class  
#' @param entity list or object with entity info
#' @return reference class of type openmi.om.base.
#' @seealso NA
#' @examples NA
#' @export dHOMObjectClass
dHOMObjectClass <- R6Class(
  "dHOMObjectClass",
  inherit = dHOMAlphanumericConstant,
  public = list(
    #' @param entity the local object to work on 
    #' @return an updated config if necessary or FALSE if it fails
    exportOpenMIBase = function(entity) {
      if ('propcode' %in% names(entity)) {
        export = entity$propcode
      }
      return(export)
    }
  )
)

#' Matrix meta-model object
#' @title dHOMDataMatrix
#' @description Simple class to hold tabular values
#' @details Has standard methods for managing data and meta data
#' @importFrom R6 R6Class  
#' @param entity list or object with entity info
#' @return reference class of type openmi.om.base.
#' @seealso NA
#' @examples NA
#' @export dHOMDataMatrix
dHOMDataMatrix <- R6Class(
  "dHOMDataMatrix",
  inherit = dHVariablePluginDefault,
  public = list(
    #' @field name what is it called
    name = NA,
    #' @field object_class model object type
    object_class = 'dataMatrix',
    #' @field entity_bundle model object type
    entity_bundle = 'om_data_matrix',
    #' @param entity the local object to work on 
    #' @return an updated config if necessary or FALSE if it fails
    exportOpenMIBase = function(entity) {
      export = super$exportOpenMIBase(entity)
      export$matrix=list(
        name="matrix",
        object_class="array",
        value=I(entity$data_matrix)
      )
      return(export)
    },
    #' @return names that come from json as string values
    om_valnames = function() {
      nms = unique(
        c( c('valuetype', 'lutype1', 'lutype2', 'numrows', 'numcols'), super$om_valnames() )
      )
      return(nms)
    },
    #' @return names that come from json as numeric values
    om_codenames = function() {
      nms = unique(
        c( c('value_dbcolumntype', 'keycol1','keycol2'), super$om_valnames() )
      )
      return(nms)
    },
    #' @param om_list the simple OM format export array/list to work on
    #' @return properly formatted list to be used by RomProperty$from_list() FALSE if not successful
    fromOM = function(om_list) {
      # handles expected sub-components, and also knows whether or not the value is a str or num
      # OM entity lists should be mostly 1 deep, that is, a sub-comp can have other components
      # at the first level but will not have them as the 2nd level, so we do not recurse
      # base case has low expectations as it may be a container so it returns just the name
      from_list = super$fromOM(om_list)
      if (is.logical(from_list)) (
        return(FALSE)
      )
      nms = names(om_list)
      if (!("matrix_rowcol" %in% nms)) {
        return(FALSE)
      }
      matrix_rowcol = data.frame()
      if (length(om_list$matrix_rowcol) > 0) {
        h = length(om_list$matrix_rowcol)
        w = length(om_list$matrix_rowcol[[1]])
        for (i in 1:h) {
          r = c()
          for (j in 1:w) {
            r[j] = om_list$matrix_rowcol[[i]][[j]]
          }
          matrix_rowcol = rbind(matrix_rowcol, r)
        }
      }
      # the from_list() method of properties expects the matrix to be in JSON
      # and by doing so, this from_list can be directly 
      # sent to the RomProperty$new() constructor
      from_list$data_matrix = jsonlite::toJSON(matrix_rowcol) 
      # read matrix behavior details
      return(from_list)
    },
    #' @return info regarding the needs and capabilities of this object
    param_info = function() {
      info = "- eval_type = 'auto'; // auto, numeric, string, reference 
      - valuetype = 1; // 0 - returns entire array (normal), 1 - single column lookup (col), 2 - 2 column lookup (col & row)
      - value_dbcolumntype = ''; // can be a db type, or an equation, which resolves to numeric in db storage
      - keycol1 = ''; // key for 1st lookup variable
      - lutype1 = 0; // lookup type for first lookup variable: 0 - exact match; 1 - interpolate values; 2 - stair step
      - keycol2 = ''; // key for 2nd lookup variable
      - lutype2 = 0; // lookup type for second lookup variable"
      return(info)
    }
  )
)

#' Annotation meta-model object
#' @title dHVarAnnotation
#' @description Simple class to hold tabular values
#' @details Has standard methods for managing data and meta data
#' @importFrom R6 R6Class  
#' @param entity list or object with entity info
#' @return reference class of type openmi.om.base.
#' @seealso NA
#' @examples NA
#' @export dHVarAnnotation
dHVarAnnotation <- R6Class(
  "dHVarAnnotation",
  inherit = dHVariablePluginDefault,
  public = list(
    #' @field name what is it called
    name = NA,
    #' @field object_class model object type
    object_class = 'textField',
    #' @param entity the local object to work on 
    #' @return an updated config if necessary or FALSE if it fails
    exportOpenMIBase = function(entity) {
      export = super$exportOpenMIBase(entity)
      export$value = entity$proptext
      return(export)
    }
  )
)

#' dHOMtextField meta-model object
#' @title dHOMtextField
#' @description Simple class to hold tabular values
#' @details Has standard methods for managing data and meta data
#' @importFrom R6 R6Class  
#' @param entity list or object with entity info
#' @return reference class of type openmi.om.base.
#' @seealso NA
#' @examples NA
#' @export dHOMtextField
dHOMtextField <- R6Class(
  "dHOMtextField",
  inherit = dHVarAnnotation,
  public = list(
    #' @field name what is it called
    name = NA,
    #' @field object_class model object type
    object_class = 'textField',
    #' @param entity the local object to work on 
    #' @return an updated config if necessary or FALSE if it fails
    exportOpenMIBase = function(entity) {
      export = super$exportOpenMIBase(entity)
      export$value = entity$propcode
      return(export)
    }
  )
)


#' dHOMConsumptiveUseFractionsPWS meta-model object
#' @title dHOMConsumptiveUseFractionsPWS
#' @description Simple class to hold tabular values
#' @details Has standard methods for managing data and meta data
#' @importFrom R6 R6Class  
#' @param entity list or object with entity info
#' @return reference class of type openmi.om.base.
#' @seealso NA
#' @examples NA
#' @export dHOMConsumptiveUseFractionsPWS
dHOMConsumptiveUseFractionsPWS <- R6Class(
  "dHOMConsumptiveUseFractionsPWS",
  inherit = dHOMDataMatrix,
  public = list(
    #' @field name what is it called
    name = NA,
    #' @field object_class model object type
    object_class = 'textField',
    #' @param entity the local object to work on 
    #' @return an updated config if necessary or FALSE if it fails
    exportOpenMIBase = function(entity) {
      export = super$exportOpenMIBase(entity)
      export$value = entity$propcode
      return(export)
    }
  )
)

#' Broadcast meta-model object
#' @title dHOMbroadCastObject
#' @description Simple class to hold tabular values
#' @details Has standard methods for managing data and meta data
#' @importFrom R6 R6Class  
#' @param entity list or object with entity info
#' @return reference class of type openmi.om.base.
#' @seealso NA
#' @examples NA
#' @export dHOMbroadCastObject
dHOMbroadCastObject <- R6Class(
  "dHOMbroadCastObject",
  inherit = dHVariablePluginDefault,
  public = list(
    #' @field name what is it called
    name = NA,
    #' @field object_class model object type
    object_class = 'broadCastObject',
    #' @param entity the local object to work on 
    #' @return an updated config if necessary or FALSE if it fails
    exportOpenMIBase = function(entity) {
      #print(paste("Entity matrix:", entity$propname))
      export = super$exportOpenMIBase(entity)
      export$value=NULL
      export$broadcast_params = list(
        name='broadcast_params',
        object_class='array',
        value=I(entity$data_matrix)
      )
      return(export)
    },
    #' @param entity a valid RomEntity object
    #' @return object instance
    populate = function(entity) {
      # add all child components
      # sub classes will do things here
      entity$set_matrix(
        data.frame(
          c('local_name1', 'local_name2'),
          c('remote_name1', 'remote_name2')
        )
      )
      entity$set_prop('broadcast_mode', varkey='om_class_AlphanumericConstant', propcode='read')
      entity$set_prop('broadcast_class', varkey='om_class_AlphanumericConstant',propcode='global')
      entity$set_prop('broadcast_hub', varkey='om_class_AlphanumericConstant',propcode='parent')
      return(TRUE)
    },
    #' @return info regarding the needs and capabilities of this object
    param_info = function() {
      info = "- object_class = 'broadcastObject'; // 0 - returns entire array (normal), 1 - single column lookup (col), 2 - 2 column lookup (col & row)
      - broadcast_params = 'array: row 1 is local names, row 2 broadcast names';
      - broadcast_mode = 'read'; // read or cast
      - broadcast_class = ''; // name of channel, ex: 'hydroObject' avoids name collisions 
      - broadcast_hub = 'parent'; // 'parent' or 'child'"
      return(info)
    }
  )
)


#' Container dHOMwaterSupplyModelNode meta-model object
#' @title dHOMwaterSupplyModelNode
#' @description Watershed model container
#' @details Has standard methods for managing data and meta data
#' @importFrom R6 R6Class  
#' @param entity list or object with entity info
#' @return reference class of type openmi.om.base.
#' @seealso NA
#' @examples NA
#' @export dHOMwaterSupplyModelNode
dHOMwaterSupplyModelNode <- R6Class(
  "dHOMwaterSupplyModelNode",
  inherit = dHVariablePluginDefault,
  public = list(
    #' @field name what is it called
    name = NA,
    #' @field object_class model object type
    object_class = 'waterSupplyModelNode',
    #' @param entity the local object to work on 
    #' @return an updated config if necessary or FALSE if it fails
    exportOpenMIBase = function(entity) {
      #print(paste("Entity matrix:", entity$propname))
      export = super$exportOpenMIBase(entity)
      
      return(export)
    },
    #' @param entity The object to find impoundmnet on
    #' @return FALSE, not yet implemented
    get_impoundment = function(entity) {
      message("Warning: get_impoundment() not yet implemented.")
      # check for full model impoundment, sub-comp impoundment, or link to feature model
      return(FALSE)
    }
  )
)


#' Tiered flowby meta-model object
#' @title dHOMWaterSystemTieredFlowBy
#' @description Simple class to hold tabular flow by values
#' @details Has standard methods for managing data and meta data
#' @importFrom R6 R6Class  
#' @param entity list or object with entity info
#' @return reference class of type openmi.om.base.
#' @seealso NA
#' @examples NA
#' @export dHOMWaterSystemTieredFlowBy
dHOMWaterSystemTieredFlowBy <- R6Class(
  "dHOMWaterSystemTieredFlowBy",
  inherit = dHOMDataMatrix,
  public = list(
    #' @field name what is it called
    name = NA,
    #' @field object_class model object type
    object_class = 'wsp_1tierflowby',
    #' @param entity the local object to work on 
    #' @return an updated config if necessary or FALSE if it fails
    exportOpenMIBase = function(entity) {
      #print(paste("Entity matrix:", entity$propname))
      export = super$exportOpenMIBase(entity)
      
      return(export)
    },
    #' @return names that come from json as string values
    om_valnames = function() {
      nms = unique(
        c( c('enable_cfb', 'enable_conservation'), super$om_valnames() )
      )
      return(nms)
    },
    #' @return names that come from json as numeric values
    om_codenames = function() {
      nms = unique(
        c( c('equation', 'cfb_condition', 'cfb_var', 'value_dbcolumntype'), super$om_valnames() )
      )
      return(nms)
    },
    #'@param l The list to convert to matrix
    #'@return A matrix of values from the list, with one value per row
    list2matrix = function(l) {
      matrix_vals = data.frame(matrix(unlist(l), nrow = length(l), byrow = TRUE)) |>
        setNames(names(l[[1]]))
      return(matrix_vals)
    },
    #'@param entity The object to store the translated JSON on via set_matrix()
    #'@param om_json The JSON to translate to a matrix and set on entity
    #'@return The entity, but the method is primarily designed to set useful
    #'  values on entity not return anything useful
    translateOMtoDH = function(entity, om_json) {
      message("Warning: translateOMtoDH is Deprecated.  See method fromOM()")
      return
      matrix_vals = self$list2matrix(om_json$processors$flowby$rule_matrix$matrix_rowcol)
      entity$set_matrix(matrix_vals)
    }
  )
)



#' Simple flowby meta-model object
#' @title dHOMWaterSystemFlowBy
#' @description Simple class to hold equation-based flow by values
#' @details Has standard methods for managing data and meta data
#' @importFrom R6 R6Class  
#' @param entity list or object with entity info
#' @return reference class of type openmi.om.base.
#' @seealso NA
#' @examples NA
#' @export dHOMWaterSystemFlowBy
dHOMWaterSystemFlowBy <- R6Class(
  "dHOMWaterSystemFlowBy",
  inherit = dHOMEquation,
  public = list(
    #' @field name what is it called
    name = NA,
    #' @field object_class model object type
    object_class = 'wsp_flowby',
    #' @param entity the local object to work on 
    #' @return an updated config if necessary or FALSE if it fails
    exportOpenMIBase = function(entity) {
      #print(paste("Entity matrix:", entity$propname))
      export = super$exportOpenMIBase(entity)
      
      return(export)
    },
    #' @param entity the local object to work on 
    #' @param export current export object
    #' @return Returns a modified list of property and children
    exportOpenMIpost = function(entity, export = list()) {
      #Copy the storage_stage_area matrix and properties over to a new list
      #matrix that is expected in the php import to OM
      message("Converting to primitive equation and data matrix")
      #Create a data matrix that has the equation above or below the variable
      #depending on the condition and the keys are controlled by the threshold
      #in cfb_var
      #Lookup type should be standard interpolate
      #Also export the equation as an equation
      # export[['matrix']] <- export[['storage_stage_area']][['matrix']]
      #Remove the original list
      # export[['enable_cfb']] <- NULL
      # export[['cfb_var']] <- NULL
      # export[['cfb_condition']] <- NULL
      export[['flowby_eqn']] <- dHOMEquation$new()$exportOpenMIBase(entity$get_prop("flowby_eqn"))
      return(export)
    },
    #' @return names that come from json as string values
    om_valnames = function() {
      nms = unique(
        c( c('enable_cfb', 'enable_conservation'), super$om_valnames() )
      )
      return(nms)
    },
    #' @return names that come from json as numeric values
    om_codenames = function() {
      nms = unique(
        c( c('flowby_eqn', 'cfb_condition', 'cfb_var', 'value_dbcolumntype'), super$om_valnames() )
      )
      return(nms)
    }
  )
)

#' VA Hydro model impoundment plugin
#' @title dHOMHydroImpoundment
#' @description Simple class to deal with hydro impoundment class model objects
#' @details Has standard methods for exporting impoundment properties and subproperties
#' @importFrom R6 R6Class  
#' @param entity list or object with entity info
#' @return reference class of type openmi.om.base.
#' @seealso NA
#' @examples NA
#' @export dHOMHydroImpoundment
dHOMHydroImpoundment <- R6Class(
  "dHOMHydroImpoundment",
  inherit = dHOMDataMatrix,
  public = list(
    #' @field name what is it called
    name = NA,
    #' @field object_class model object type
    object_class = 'hydroImpoundment',
    #' @param entity the local object to work on 
    #' @return an updated config if necessary or FALSE if it fails
    exportOpenMIBase = function(entity) {
      #print(paste("Entity matrix:", entity$propname))
      export = super$exportOpenMIBase(entity)
      
      return(export)
    }
  )
)

#' hydroimp
#' @title dHOMHydroImpoundmentSmall
#' @description Simple class to hold tabular flow by values
#' @details Has standard methods for managing data and meta data
#' @importFrom R6 R6Class  
#' @param entity list or object with entity info
#' @return reference class of type openmi.om.base.
#' @seealso NA
#' @examples NA
#' @export dHOMHydroImpoundmentSmall
dHOMHydroImpoundmentSmall <- R6Class(
  "dHOMHydroImpoundmentSmall",
  inherit = dHOMHydroImpoundment,
  public = list(
    #' @field name what is it called
    name = NA,
    #' @field object_class model object type
    object_class = 'hydroImpSmall',
    #' @param entity the local object to work on 
    #' @return an updated config if necessary or FALSE if it fails
    exportOpenMIBase = function(entity) {
      #print(paste("Entity matrix:", entity$propname))
      export = super$exportOpenMIBase(entity)
      
      return(export)
    },
    #' @param entity the local object to work on 
    #' @param export current export object
    #' @return Returns a modified list of property and children
    exportOpenMIpost = function(entity, export = list()) {
      #Copy the storage_stage_area matrix and properties over to a new list
      #matrix that is expected in the php import to OM
      message("Copying impoundment storage_stage_area to matrix")
      export[['matrix']] <- export[['storage_stage_area']][['matrix']]
      #Remove the original list
      export[['storage_stage_area']] <- NULL
      return(export)
    }
  )
)



# 'This is here because there is no way to instantiate a dynamic class using 
# 'a string for a class name, so we have to have logic to expose allowed classes
#' Retrieve Plugin object for a variable entity
#'
#' @title get_plugin_class
#' @param plugin_name the actual class name
#' @param entity the object to apply the plugin to
#' @return class matching plugin or default generic plugin
#' @seealso NA
#' @export get_plugin_class
#' @examples NA
get_plugin_class <- function(plugin_name, entity) {
  if (is.na(plugin_name) ) {
    plugin = dHVariablePluginDefault$new(entity)
  } else if (plugin_name == "dHOMConstant") {
    plugin = dHOMConstant$new(entity)
  } else if (plugin_name == "dHOMHydroImpoundmentSmall") {
    plugin = dHOMHydroImpoundmentSmall$new(entity)
  } else if (plugin_name == "dHOMHydroImpoundment") {
    plugin = dHOMHydroImpoundment$new(entity)
  } else if (plugin_name == "dHOMEquation") {
    plugin = dHOMEquation$new(entity)
  } else if (plugin_name == "dHOMAlphanumericConstant") {
    plugin = dHOMAlphanumericConstant$new(entity)
  } else if (plugin_name == "dHOMPublicVars") {
    plugin = dHOMPublicVars$new(entity)
  } else if (plugin_name == "dHOMObjectClass") {
    plugin = dHOMObjectClass$new(entity)
  } else if (plugin_name == "dHOMDataMatrix") {
    plugin = dHOMDataMatrix$new(entity)
  } else if (plugin_name == "dHVarImage") {
    plugin = dHVarImage$new(entity)
  } else if (plugin_name == "dHVarAnnotation") {
    plugin = dHVarAnnotation$new(entity)
  } else if (plugin_name == "dHOMtextField") {
    plugin = dHOMtextField$new(entity)
  } else if (plugin_name == "dHOMWaterSystemPermitStatus") {
    # note dHOMWaterSystemPermitStatus is currently handled by dHOMAlphanumericConstant
    plugin = dHOMAlphanumericConstant$new(entity)
  } else if (plugin_name == "dHOMbroadCastObject") {
    plugin = dHOMbroadCastObject$new(entity)
  } else if (plugin_name == "dHOMWaterSystemTieredFlowBy") {
    plugin = dHOMWaterSystemTieredFlowBy$new(entity)
  } else if (plugin_name == "dHOMWaterSystemFlowBy") {
    plugin = dHOMWaterSystemFlowBy$new(entity)
  } else if (plugin_name == "dHOMTimeseriesFile") {
    plugin = dHOMTimeseriesFile$new(entity)
  }else {
    plugin = dHVariablePluginDefault$new(entity)
  }
  return(plugin)
}

# Is this useful?
# give an element and it loads it from the plugin?
# can't we just use the id field which is pid, to load it instead?
# however, if we have modified the tree element in place, then
# this would effectively preseve those changes/sending them to RomProperty
# also, if we were loading a new element that was created in the tree
# but this is hypothetical use case
load_tree_prop <- function(ds, tree_element) {
  omid_plugin <- get_plugin_class(tree_element$plugin, tree_element)
  prop <- RomProperty$new(ds, omid_plugin$fromOpenMIBase(tree_element))
  return(prop)
}