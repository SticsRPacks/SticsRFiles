#' @title Generating one or several usms directories with STICS input files
#' from a javastics workspace content
#'
#' @description The function creates sets of input files for one or multiple
#' usms from usms data stored in a JavaSTICS workspace. For multiple usms,
#' sets will be generated into individual folders named with usm names.
#' For one usm, files will be generated either in the workspace directory
#' or in a subdirectory.
#' The JavaSTICS path must be provided if all the needed files for the model
#' are not stored in the workspace, in order to generate full sets of the model
#' input files in each generated usms directory.
#' The needed files are:
#' - plant files: if they are not in a sub-directory `plant` of the workspace,
#' JavaStics files from its `plant` subdirectory will be used
#' - general parameter files (param_gen.xml and param_newform.xml) of JavaStics
#' will be also used if they do not exist in the workspace
#' - Output definition files (var.mod, prof.mod, rap.mod) will be copied
#' from the JavaStics folder (default ones) if they do not exist in the
#' workspace
#'
#' Apart from input files, observations and standard deviation data files
#' (`[usm_name].obs`, `[usm_name].sd`) will be also copied if they exist
#' in the workspace.
#'
#' @param javastics Path of JavaSTICS (Optional), must be set if all the
#' needed files are not stored in the workspace
#' @param workspace Path of a JavaSTICS workspace
#' (i.e. containing the STICS XML input files). Optional, if not provided
#' the current workspace stored in JavaSTICS preferences will be used.
#' @param out_dir The path of the directory where to create usms directories
#' (Optional), if not provided the JavaSTICS workspace will be used as root
#' @param usm List of usms to generate (Optional). If not provided, all
#' usms contained in workspace/usms.xml file will be generated.
#' @param stics_version the STICS files version to use (optional,
#' default to latest).
#' @param verbose Logical value TRUE (default) for displaying information
#' while running, FALSE otherwise
#' @param dir_per_usm_flag logical, optional; TRUE (default)
#' if one want to create one directory per USM, FALSE if USM files
#' are generated in the out_dir (only useful for usm of size one)
#' @param java_cmd For unix like systems, the java virtual machine command
#' name or executable path. Useful only if the JavaSTICS command line
#' is used for generating files. "java" is the default system command,
#' but a full path to a java executable (other than the default one)
#' may be given
#' @param parallel Boolean. Is the computation to be done in parallel ?
#' @param cores Number of cores to use for parallel computation.
#'
#' @return A list with named elements:
#' usms_path : created directories paths (for storing STICS input files),
#' files : generated files list (in JavaSTICS workspace origin),
#' copy_status : logical value vector, indicating if all files have been
#' generated for each usm
#' obs_copy_status : logical value vector, indicating if observation files
#' have been successfully copied in usms directories
#'
#' @examples
#' \dontrun{
#' javastics <- "/path/to/JavaSTICS/folder"
#' workspace <- "/path/to/workspace"
#'
#' # For a full workspace (containing all the needed files) and all usms
#' gen_usms_xml2txt(workspace)
#'
#' # For all usms
#' gen_usms_xml2txt(javastics, workspace)
#'
#' # For an usms list
#' usm_list <- c("usm1", "usm2")
#' gen_usms_xml2txt(javastics, workspace, usms = usm_list)
#' }
#'
#' @export
#'
#' @importFrom foreach %dopar% %do%
#' @importFrom parallel stopCluster
#'

gen_usms_xml2txt <- function(
  javastics = NULL,
  workspace = NULL,
  out_dir = NULL,
  usm = NULL,
  stics_version = "latest",
  verbose = TRUE,
  dir_per_usm_flag = TRUE,
  java_cmd = "java",
  parallel = FALSE,
  cores = NA
) {
  # Setting the javastics workspace as root directory where to generate
  # usms files or directories (dir_per_usm_flag value is TRUE)
  if (base::is.null(out_dir)) {
    out_dir <- workspace
  }

  # Creating target dir if not exists
  if (!dir.exists(out_dir)) {
    dir.create(out_dir)
  }

  usms_file_path <- file.path(workspace, "usms.xml")
  usms_doc <- xmldocument(usms_file_path)

  # Retrieving usm names list from the usms.xml file
  full_usms_list <- get_usms_list(file = usms_file_path)

  lai_file_path <-
    file.path(
      workspace,
      get_param_value(usms_doc, param_name = "flai")$flai
    )

  dominance <- get_param_value(usms_doc, param_name = "dominance")$dominance
  names(dominance) <- full_usms_list
  nbplantes <- get_param_value(usms_doc, param_name = "nbplantes")$nbplantes
  names(nbplantes) <- full_usms_list
  flai_usms <- vector(mode = "list", length = length(full_usms_list))
  names(flai_usms) <- full_usms_list
  usm_index <- 1 # This is equivalent of i, but tracks which usm we are doing in
  # the for loop below, because sometimes we have two lai files

  for (i in seq_along(lai_file_path)) {
    if (dominance[i] == 1) {
      flai_usms[[usm_index]] <- lai_file_path[i]
    } else if (nbplantes[usm_index] == 2) {
      # Here we provide the lai file for the second plant, but just if
      # nbplantes = 2 because it can still be parameterized or be =null when
      # nbplantes = 1 (but we don't want the 2nd file in this case)
      flai_usms[[usm_index]] <- c(flai_usms[[usm_index]], lai_file_path[i])
    }

    # We increment the usm_index if we just treated plant 2 or if the dominance
    # of the next i is 1 (case were we only have lai file for plant 1)
    if (i < length(lai_file_path)) {
      if (dominance[i] == 2 || dominance[i + 1] == 1) {
        usm_index <- usm_index + 1
      }
    }
  }

  if (is.null(usm)) {
    usm <- full_usms_list
  } else {
    # Checking if the input usm is included in the full list
    usms_exist <- usm %in% full_usms_list

    # Error if any unknown usm name !
    if (!any(usms_exist)) {
      stop(
        "Not any usm exists in usms.xml file : ",
        usm[!usms_exist]
      )
    } else {
      if (!all(usms_exist)) {
        warning(
          "Not all usm exist in usms.xml file : ",
          paste(usm[!usms_exist], collapse = ", ")
        )
      }
    }

    # Update usm list for existing usms only in the usms.xml file
    usm <- usm[usms_exist]
  }

  # Getting files named list per usm
  # (with fields `paths` and `exist`;files existence status)
  all_files_list <- get_files_list(
    workspace = workspace,
    javastics = javastics,
    usm = usm,
    only_existing = TRUE
  )

  # Checking XML files existence, check_files
  all_files_exist <- unlist(
    lapply(all_files_list, function(x) {
      all(x$exist)
    })
  )

  if (!all(all_files_exist)) {
    unknown_files <-
      unlist(
        lapply(
          all_files_list[!all_files_exist],
          function(x) {
            x$paths[!x$exist]
          }
        ),
        use.names = FALSE
      )
    miss_files_mess <- paste(
      sprintf(
        fmt = "%s: %s \n",
        usm[!all_files_exist],
        unknown_files
      ),
      collapse = ""
    )
  }

  # Removing usms with missing files
  all_files_list <- all_files_list[all_files_exist]

  # Updating usm list according to complete data sets
  usm <- names(all_files_list)

  # Updating usm_number
  usms_number <- length(usm)

  # Fixing dir_per_usm_flag value if FALSE and there are
  # multiple usms. In that case files will be overwritten.
  # So fixing it to TRUE
  if (!dir_per_usm_flag && usms_number > 1) {
    warning(
      "Generating files in the JavaSTICS workspace",
      " is not compatible with multiple usms !"
    )
    dir_per_usm_flag <- TRUE
  }

  # Full list of the text files to copy
  files_list <- c(
    "climat.txt",
    "param.sol",
    "ficini.txt",
    "ficplt1.txt",
    "fictec1.txt",
    "station.txt",
    "new_travail.usm",
    "tempopar.sti",
    "tempoparv6.sti",
    "ficplt2.txt",
    "fictec2.txt"
  )

  # Generating source files paths
  files_path <- file.path(workspace, files_list)

  # outputs definition files
  # Looking for them first in workspace, and then
  # in javastics for those that do not exist in
  # workspace
  out_files_def <- c("var.mod", "rap.mod", "prof.mod")

  out_files_work_path <- file.path(workspace, out_files_def)

  out_files_idx_path <- file.exists(out_files_work_path)
  out_files_path <- out_files_work_path[out_files_idx_path]
  if (!all(out_files_idx_path) && !is.null(javastics)) {
    out_files_path <- c(
      out_files_path,
      file.path(javastics, "config", out_files_def)[!out_files_idx_path]
    )
  }
  # Warning if any file is missing
  missing_idx <- !(out_files_def %in% basename(out_files_path))
  if (any(missing_idx)) {
    if (verbose) {
      cli::cli_alert_warning(paste0(
        "Output definition files do not exist: ",
        sprintf("%s,", out_files_def[missing_idx])
      ))
    }
  }

  # Extracting usms data once from usms.xml, as plain R lists, instead of
  # parsing the whole file again for each usm in the loop (in parallel mode,
  # XMLInternalDocument objects cannot be sent to workers, and re-parsing
  # usms.xml for each usm leads to a huge memory consumption).
  usms_data <- lapply(usm, function(x) get_usm_xml_data(usms_doc, x))
  names(usms_data) <- usm
  # removing file and object
  delete(usms_doc)
  rm(usms_doc)

  # Converting only once xml files shared by usms
  set_xml2txt_cache(TRUE)
  on.exit(set_xml2txt_cache(FALSE), add = TRUE)

  if (parallel) {
    cl <- setup_parallelism(usms_number, cores)
    on.exit(stopCluster(cl), add = TRUE)
    `%do_par_or_not%` <- foreach::`%dopar%`
  } else {
    `%do_par_or_not%` <- foreach::`%do%`
  }
  i <- 1
  results <- foreach::foreach(
    i = seq_len(usms_number)
  ) %do_par_or_not%
    {
      usm_name <- usm[i]

      i_exec_status <- TRUE
      i_global_copy_status <- FALSE
      i_obs_copy_status <- FALSE
      i_obs_sd_copy_status <- FALSE
      i_lai_copy_status <- FALSE

      # Removing all previous generated files, to be sure.
      file.remove(files_path[file.exists(files_path)])

      #  dir creation for the curent usm, if needed
      if (dir_per_usm_flag) {
        usm_path <- file.path(out_dir, usm_name)
        if (!dir.exists(usm_path)) dir.create(usm_path)
      } else {
        usm_path <- out_dir
      }

      # Enabling the conversions cache in the worker,
      # (stopped with the cluster at the end)
      if (parallel) set_xml2txt_cache(TRUE)

      usm_data <- get_usm_data(usms_data[[usm_name]], usm_name, workspace)

      # Getting the usm files paths
      usm_files_path <- all_files_list[[usm_name]]$paths

      # Getting climate files paths (unique paths)
      clim_files_path <- unique(
        grep(
          pattern = "\\.[0-9]{4}$",
          x = usm_files_path,
          value = TRUE
        )
      )

      # Getting xml files paths
      files_idx <- grep(
        pattern = "\\.xml$",
        usm_files_path
      )
      xml_files_path <- usm_files_path[files_idx]

      # Generation status vector for xml files and new_travail.usm
      # and climate.txt
      gen_files_status <- rep(TRUE, length(xml_files_path) + 2)
      plant_id_plt <- 0
      plant_id_tec <- 0
      plant_id <- 0

      # Converting xml files to txt files
      for (f in seq_along(xml_files_path)) {
        file_path <- xml_files_path[f]

        if (grepl(pattern = "usms.xml", x = file_path)) {
          # usms.xml file is not converted
          next
        }

        found_plt <- grepl(pattern = "_plt", x = file_path, fixed = TRUE)
        found_tec <- grepl(pattern = "_tec", x = file_path, fixed = TRUE)

        if (found_plt) {
          plant_id_plt <- plant_id_plt + 1
          plant_id <- plant_id_plt
        }

        if (found_tec) {
          plant_id_tec <- plant_id_tec + 1
          plant_id <- plant_id_tec
        }

        # Getting soil name
        # useful for generating sol2txt.xsl file in
        # gen_sol_xsl_file when used in convert_xml2txt
        if (grepl(pattern = "sols", x = file_path)) {
          soil_name <- usm_data$nomsol
        } else {
          soil_name <- NULL
        }

        gen_files_status[f] <- convert_xml2txt(
          file = file_path,
          stics_version = stics_version,
          out_dir = usm_path,
          plant_id = plant_id,
          soil_name = soil_name
        )
      }

      # Generating new_travail.usm
      gen_files_status[f + 1] <- gen_new_travail(
        usm_data,
        usm = usm_name,
        workspace = workspace,
        out_dir = usm_path
      )

      # Generating climat.txt file
      gen_files_status[f + 2] <- gen_climate(
        clim_files_path,
        out_dir = usm_path
      )

      # setting exec status result
      i_exec_status <- all(gen_files_status)

      copy_status <- i_exec_status
      # }

      # Copying files for outputs definition
      out_copy_status <- all(file.copy(
        from = out_files_path,
        to = usm_path,
        overwrite = TRUE
      ))

      # If only one usm, for exiting the loop if out_dir
      # is the workspace path, no need to copy files
      if (!dir_per_usm_flag && out_dir == workspace) {
        i_global_copy_status <- TRUE
        return(list(
          usms_path = usm_path,
          exec_status = i_exec_status,
          global_copy_status = i_global_copy_status,
          obs_copy_status = i_obs_copy_status,
          obs_sd_copy_status = i_obs_sd_copy_status,
          lai_copy_status = i_lai_copy_status
        ))
      }

      i_obs_copy_status <- copy_obs_data_files(
        workspace,
        usm = usm_name,
        usm_path = usm_path,
        nbplantes[usm_name],
        file_type = "obs",
        verbose = verbose
      )
      i_obs_sd_copy_status <- copy_obs_data_files(
        workspace,
        usm = usm_name,
        usm_path = usm_path,
        nbplantes[usm_name],
        file_type = "sd",
        verbose = verbose
      )

      # Copying lai files (whatever the lai forcing value is)
      i_lai_copy_status <- unlist(
        lapply(flai_usms[[usm_name]], function(x) {
          if (
            basename(x) %in%
              c("null", "defaut.lai", "default.lai") ||
              is.null(basename(x)) ||
              dir.exists(file.path(dirname(x), basename(x)))
          ) {
            return(FALSE)
          }

          if (!file.exists(x)) {
            return(FALSE)
          } else {
            file.copy(
              from = x,
              to = usm_path,
              overwrite = TRUE
            )
            if (verbose) {
              cli::cli_alert_warning(paste0(
                "     LAI file has been copied for USM ",
                "{.val {usm_name}}: {.file ",
                "{basename(x)}}"
              ))
            }
          }
        })
      )

      # Storing global files copy status
      i_global_copy_status <- copy_status & out_copy_status

      # displaying usm name
      if (verbose) {
        cli::cli_alert_success("USM {.val {usm_name}} successfully created")
      }

      return(list(
        usms_path = usm_path,
        exec_status = i_exec_status,
        global_copy_status = i_global_copy_status,
        obs_copy_status = all(i_obs_copy_status),
        obs_sd_copy_status = all(i_obs_sd_copy_status),
        lai_copy_status = i_lai_copy_status
      ))
    }

  usms_path <- sapply(results, `[[`, "usms_path")
  exec_status <- sapply(results, `[[`, "exec_status")
  global_copy_status <- sapply(results, `[[`, "global_copy_status")
  obs_copy_status <- sapply(results, `[[`, "obs_copy_status")
  obs_sd_copy_status <- sapply(results, `[[`, "obs_sd_copy_status")
  lai_copy_status <- sapply(results, `[[`, "lai_copy_status")

  # Messages for indicating if usms have been filtered
  # in case of missing files
  if (!all(all_files_exist) && verbose) {
    message(
      "Missing files have been detected for usm(s) which will be filtered out:\n",
      sprintf("%s, ", miss_files_mess)
    )
  }

  # Messages if failing copies
  if (!all(global_copy_status)) {
    failed_usms <- usm[!global_copy_status]
    warning(paste(
      "Errors occured while generating or",
      "copying files to usms directories for usms:\n",
      paste(failed_usms, collapse = ", ")
    ))
  }

  # Message about execution errors
  if (!all(exec_status)) {
    warning(
      "Errors have been detected for usm(s):",
      paste(usm[!exec_status], collapse = ", ")
    )
  }

  # Returning a list of created directories and files copy status
  # for each directory ( FALSE if any files copy error )
  invisible(list(
    usms_path = usms_path,
    files = basename(files_path),
    copy_status = global_copy_status,
    obs_copy_status = obs_copy_status,
    obs_sd_copy_status = obs_sd_copy_status,
    lai_copy_status = lai_copy_status
  ))
}


copy_obs_data_files <- function(
  workspace,
  usm,
  plant_num,
  usm_path,
  file_type = "obs",
  verbose = FALSE
) {
  i_obs_copy_status <- FALSE
  file_ext <- paste0(".", file_type)
  # Copying observation files or observation standard deviation
  if (plant_num == 2) {
    obs_path <- c(
      file.path(workspace, paste0(usm, "p", file_ext)),
      file.path(workspace, paste0(usm, "a", file_ext))
    )
  } else {
    obs_path <- file.path(workspace, paste0(usm, file_ext))
  }

  # Copying obs files
  if (any(file.exists(obs_path))) {
    i_obs_copy_status <- file.copy(
      from = obs_path,
      to = usm_path,
      overwrite = TRUE
    )
    if (verbose) {
      cli::cli_alert_warning(paste0(
        "    ",
        toupper(file_type),
        " file has been copied for USM ",
        "{.val {usm}}: {.file {basename(obs_path)}}"
      ))
    }
  }
  i_obs_copy_status
}
