#' Create a new draft reference
#'
#' @param title The title of the reference
#' @param reference_type_code The code indicating the type of reference. See `get_reference_types()` for a full list of valid reference types.
#' @param date_published Text string with the date of publication. MUST be in "YYYY-MM-DD", "YYYY-MM", or "YYYY" format. Often the current date, but may be earlier if the resource was previously published outside of DataStore (often the case with journal articles, newsletters, etc.).
#' @param date_precision_code Optional. If `date_published` only specifies the year, you may optionally use this to specify a season or quarter. See `get_date_precision()` for valid options.
#' @inheritParams upload_file_to_reference
#' @returns A list containing information about the uploaded reference, including reference profile URL and reference ID.
#' @export
#'
#' @examples
#' \dontrun{
#'   new_ref <- create_draft_reference(title = "2024 Oakridge Goose Inventory",
#'                                     reference_type_code = "Datapackage",
#'                                     date_published = "2025-02-14",
#'                                     dev = TRUE)
#'
#'   another_new_ref <- create_draft_reference(title = "Oakridge Wildlife Hazards Update: Spring 2025",
#'                                             reference_type_code = "NewsletterArticle",
#'                                             date_published = "2025",
#'                                             date_precision_code = "Spring",
#'                                             dev = TRUE)
#' }
#'
#'
create_draft_reference <- function(title, reference_type_code, date_published, date_precision_code, dev = TRUE, verbose = FALSE) {
  # Validate inputs
  rlang::arg_match(reference_type_code, get_reference_types()$code)
  if (!missing(date_precision_code)) {
    rlang::arg_match(date_precision_code, get_date_precision()$code)
  }

  if (grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", date_published)) {
    date_published <- list(year = lubridate::year(date_published),
                           month = lubridate::month(date_published),
                           day = lubridate::day(date_published))
  } else if (grepl("^[0-9]{4}-[0-9]{2}$", date_published)) {
    date_published <- paste0(date_published, "-01")  # add a dummy day so that lubridate parses it
    date_published <- list(year = lubridate::year(date_published),
                           month = lubridate::month(date_published))
  } else if (grepl("^[0-9]{4}$", date_published)) {
    date_published <- list(year = as.numeric(date_published))
    if (!missing(date_precision_code)) {
      date_published$precision <- date_precision_code
    }
  } else {
    cli::cli_abort("{.arg date_issued} must be a text string in the format YYYY-MM-DD, YYYY-MM, or YYYY.")
  }

  nps_internal <- TRUE

  request_body <- list(referenceTypeId = reference_type_code,
                       title = title,
                       issuedDate = date_published)

  new_ref <- .datastore_request(is_secure = nps_internal, is_dev = dev, verbose = verbose) |>
    httr2::req_url_path_append("Reference", "CreateDraft") |>
    httr2::req_body_json(request_body,
                         type = "application/json") |>
    httr2::req_perform()

  .validate_resp(new_ref,
                 nice_msg_400 = "Could not create new reference. This usually happens because you are not connected to the DOI/NPS network."
  )

  new_ref <- httr2::resp_body_json(new_ref)

  new_ref <- c(referenceUrl = .get_ref_profile_url(new_ref$referenceCode, dev),
               new_ref)

  return(new_ref)
}


#' Upload file to an existing DataStore reference
#'
#' This function is only available to NPS users on the internal network. Under
#' the hood, files are broken into multiple chunks and uploaded one chunk at a
#' time. This decreases the likelihood of failure for large files on slow
#' networks.
#'
#' @inheritParams set_file_info
#' @param reference_id Numeric reference ID. You must have the appropriate permissions to edit this reference.
#' @param file_path The path to the file that you want to upload.
#' @param dev Logical. Defaults to TRUE because it's best to attempt to modify references on the development & testing version of DataStore first. When everything is working, change to `dev = FALSE` and run again to edit the real reference.
#' @param interactive Logical. Prompt for user confirmation before uploading?
#' @param chunk_size_mb The "chunk" size to break the file into for upload. If your network is slow and your uploads are failing, try decreasing this number (e.g. 0.5 or 0.25).
#' @param retry How many times to retry uploading a file chunk if it fails on the first try.
#' @param verbose Logical. Leave this option as FALSE unless you have reported a bug and are asked to provide diagnostic info.
#'
#' @returns A tibble containing information about the uploaded file.
#' @export
#'
#' @examples
#' \dontrun{
#' id <- 12345  # The ID of a reference you have edit permissions to
#' upload <- upload_file_to_reference(reference_id = id,
#'                                    file_path = here::here("data", "my_file.csv"),
#'                                    is_508 = TRUE,
#'                                    dev = TRUE,
#'                                    interactive = TRUE,
#'                                    chunk_size_mb = 1)
#' }
#'
upload_file_to_reference <- function(reference_id,
                                     file_path,
                                     is_508 = FALSE,
                                     description,
                                     dev = TRUE,
                                     interactive = TRUE,
                                     chunk_size_mb = 1,
                                     retry = 1,
                                     verbose = FALSE) {

  # Validate arguments
  .validate_ref_id(ref_id = reference_id, multiple_ok = FALSE)
  .validate_file_path(file_path)
  .validate_retry(retry)
  .validate_truefalse(is_508)
  .validate_truefalse(dev)
  .validate_truefalse(interactive)

  # Set values
  nps_internal <- TRUE
  is_508 <- dplyr::case_when(is_508 ~ 'true',
                             .default = 'false')  # convert is_508 to a string for the API
  file_name <- basename(file_path)  # Get just the filename

  # TODO: Allow user to pass in existing token?

  # Verify that we're modifying the right reference
  if (interactive) {
    .user_validate_ref_title(ref_id = reference_id,
                             is_secure = TRUE,
                             is_dev = dev,
                             verbose = verbose)
  }

  # Get a token, and retry if unsuccessful (datastore API doesn't always authenticate on first try)
  n_retries <- retry
  while (n_retries >= 0) {
    # Get a token, which we need for a multi-chunk upload
    upload_token <- .datastore_request(is_secure = nps_internal, is_dev = dev, verbose = verbose) |>
      httr2::req_url_path_append("Reference", reference_id, "UploadFile", "TokenRequest") |>
      httr2::req_body_json(list(Name = file_name,
                                Is508Compliant = is_508),
                           type = "application/json") |>
      httr2::req_perform()

    if (!httr2::resp_is_error(upload_token)) {
      # If upload is successful, don't retry
      n_retries <- -1
    } else {
      # Decrement retries remaining
      n_retries <- n_retries - 1
    }
  }

  .validate_resp(upload_token,
                 nice_msg_400 = "Could not retrieve upload token. This usually happens if you don't have permissions to edit the reference or if you are not connected to the DOI/NPS network."
  )

  upload_url <- upload_token$headers$Location

  # Get file size, set chunk size, determine number of chunks
  file_size_bytes <- file.size(file_path)
  chunk_size_bytes <- round(chunk_size_mb * 1024 * 1024)
  n_chunks <- ceiling(file_size_bytes/chunk_size_bytes)

  # Open file connection in binary mode
  file_con <- file(file_path, "rb")

  # Initialize variables and progress bar to track upload progress
  status <- NA
  total_bytes <- 0
  cli::cli_progress_bar("Uploading file", total = n_chunks)

  # Upload one chunk at a time
  for (i in 0:(n_chunks - 1)) {

    # Starting byte and ending byte for this chunk
    start <- i * chunk_size_bytes
    end <- start + chunk_size_bytes - 1

    # If we've exceeded the file size, reset ending byte
    if (end >= file_size_bytes) {
      end <- file_size_bytes - 1
    }

    n_bytes <- length(start:end)  # this should be chunk_size_bytes except on the last iteration
    total_bytes <- total_bytes + n_bytes  # total bytes uploaded so far

    # Reset the number of retries for each new chunk
    n_retries <- retry

    # Upload a single chunk. Potentially try again if it fails (retry > 0)
    while (n_retries >= 0) {
      upload_resp <- httr2::request(upload_url) |>
        httr2::req_method("PUT") |>
        httr2::req_headers(`Content-Length` = n_bytes,
                           `Content-Range` = glue::glue("bytes {start}-{end}/{file_size_bytes}")) |>
        httr2::req_body_raw(readBin(file_con, raw(), n = n_bytes)) |>
        httr2::req_options(httpauth = 4L, userpwd = ":::") |>
        httr2::req_error(is_error = \(resp) FALSE) |>
        httr2::req_perform()

      if (!httr2::resp_is_error(upload_resp) || httr2::resp_status(upload_resp) == 410) {
        # If upload is successful, or if error is due to token problem, don't retry
        n_retries <- -1
      } else {
        # Decrement retries remaining
        n_retries <- n_retries - 1
      }
    }

    # Throw an error if the chunk ultimately fails
    if (httr2::resp_status(upload_resp) == 410) {
      err_msg <- "Your upload token is invalid or has expired. Please try again. If the problem persists, contact the package maintainer or the DataStore helpdesk."
    } else {
      err_msg <- "File upload was unsuccessful. Please try again. If the problem persists, contact the package maintainer or the DataStore helpdesk."
    }
    .validate_resp(upload_resp,
                   nice_msg_400 = err_msg)


    cli::cli_progress_update()
  }
  cli::cli_progress_done()

  close(file_con)

  file_info <- list(url = upload_resp$headers$Location,
                    file_id = httr2::resp_body_json(upload_resp))

  # Add a file description if provided
  if (!missing(description)) {
    all_files <- set_file_info(reference_id, file_info$file_id, description = description, dev = dev, interactive = FALSE)
  }

  file_info <- get_file_info(reference_id, file_info$file_id, nps_internal = nps_internal, dev = dev)

  return(file_info)
}


#' Use uploaded metadata file to populate a DataStore reference
#'
#' Currently, this function only works on data packages. The data package must have exactly one .xml file with a filename ending in _metadata.xml. It must have one or more .csv files. It can have no other file types or additional .xml files associated with it. If all of those are true, the function will attempt to use the metadata in the _metadata.xml file to populate the reference. Assuming the API call is successful, the function will continue to check the status of the metadata extraction until it exits the "running" state and is either successful or has failed. Checks are run at progressively longer intervals up until 60 minutes has been reached. If a function has not exited the "running" status within 60 minutes, DataStore aborts the attempt and returns a failed status.
#'
#' To run this function, you must have internal access to DataStore, either via VPN or by being on an NPS network. The reference must be in draft status and you must be an editor on the reference to be able to access it.
#'
#' @param reference_id Integer. The typically 7-digit DataStore reference ID for a specific reference.
#' @param nps_internal Logical. Is the reference set or internal or restricted (or in draft status)? If so, nps_internal should be set to TRUE (and you must be on the VPN or on an NPS network). Defaults to TRUE.
#' @param dev Logical. Defaults to FALSE. Target the development or production server?
#' @param interactive Logical. Prompt for user confirmation before uploading?
#' @param verbose Logical. Defaults to FALSE. Set to true only for API debugging as verbose responses can be quite verbose.
#' @param initial_interval Numeric. Seconds to wait before the second status
#'   check. Defaults to `5`.
#' @param max_interval Numeric. Upper limit, in seconds, on the interval between
#'   status checks after backoff is applied. Defaults to `60`.
#' @param backoff Numeric. Multiplier applied to the interval after each check.
#'   Use `1` for a constant interval. Defaults to `1.5`.
#' @param max_wait Numeric. Maximum total time, in seconds, to keep checking
#'   before giving up and returning a `"timeout"` state. Defaults to `65 * 60`
#'   (65 minutes).
#'
#' @returns a 1x4 data frame with values for the reference_id, state, attempts, and elapsed seconds
#' @export
#'
#' @examples
#' \dontrun{
#' extract_data_package_metadata(1234567)
#' }
extract_data_package_metadata <- function(reference_id,
                                          nps_internal     = TRUE,
                                          dev              = FALSE,
                                          interactive      = TRUE,
                                          verbose          = FALSE,
                                          initial_interval = 5,    # seconds
                                          max_interval     = 60,   # seconds
                                          backoff          = 1.5,
                                          max_wait         = 65 * 60) {
  # Validate arguments
  .validate_ref_id(ref_id = reference_id, multiple_ok = FALSE)

  # Set values
  nps_internal <- TRUE

  # Verify that we're modifying the right reference
  if (interactive) {
    .user_validate_ref_title(ref_id = reference_id,
                             is_secure = nps_internal,
                             is_dev = dev,
                             verbose = verbose)
  }

  # Verify that the reference_id is a data package:
  basic_info <- search_references_by_id_basic(reference_ids = reference_id,
                                              nps_internal = nps_internal,
                                              dev = dev,
                                              verbose = verbose)
  if(basic_info$referenceType != "Data Package") {
    cli::cli_warn(c("!" = paste0("Metadata extraction can only be performed ",
                                "on references of type \"data package\".")))
    return(invisible(NULL))
  }

  # returns a tibble; tibble is empty if there are no files
  resources <- get_file_info(reference_id = reference_id,
                              nps_internal = nps_internal,
                              dev = dev,
                              verbose = verbose)

  #test for no files
  if (nrow(resources)*ncol(resources) < 1 ) {
    cli::cli_warn(c("!" = paste0("There are no files associated with this ",
                                 "reference. Upload at least one .csv data ",
                                 "file and exactly one EML metadata file ",
                                 "ending in *_metadata.xml")))
    return(invisible(NULL))
  }

  # test for file types other than .csv or .xml
  bad_file_type <- resources$extension[!grepl("xml", resources$extension) &
                                         !grepl("csv", resources$extension)]
  if (length(bad_file_type) > 0) {
    cli::cli_warn(c("!" = paste0("The reference must have only one or more ",
                                ".csv data files and exactly one file ending ",
                                "in .xml. The metadata file name must end in ",
                                "\"_metadata.xml\".")))
    return(invisible(NULL))
  }

  # test for no or multiple .xml files
  extension_xml <- grepl("xml", resources$extension)
  if (sum(extension_xml) != 1) {
    cli::cli_warn(c("!" = paste0("The reference must have only one or more ",
                                ".csv data files and exactly one file ending ",
                                "in .xml. The metadata file name must end in ",
                                "\"_metadata.xml\".")))
    return(invisible(NULL))
  }
  # test for no or multiple _metadata.xml files
  meta_file <- grepl("_metadata.xml", resources$fileName)
  if (sum(meta_file) != 1) {
    cli::cli_warn(c("!" = paste0("The reference must have only one or more ",
                                ".csv data files and exactly one file ending ",
                                "in .xml. The metadata file name must end in ",
                                "\"_metadata.xml\".")))
    return(invisible(NULL))
  }

  # test for no .csv files
  extension_csv <- grepl("csv", resources$extension)
  if (sum(extension_csv) < 1) {
    cli::cli_warn(c("!" = paste0("The reference must have only one or more ",
                                ".csv data files and exactly one file ending ",
                                "in .xml. The metadata file name must end in ",
                                "\"_metadata.xml\".")))
    return(invisible(NULL))
  }
  #get resource id for metadata file:
  resource_id <- resources$resourceId[grepl("xml", resources$extension)]


  # perform metadata extraction:
  request_body <- list(fileId = resource_id)

  extraction <- .datastore_request(is_secure = nps_internal,
                                is_dev = dev,
                                verbose = verbose) |>
    httr2::req_url_path_append("Reference",
                               reference_id,
                               "MetadataExtraction") |>
    httr2::req_body_json(request_body,
                         type = "application/json") |>
    httr2::req_perform()

  extraction_result <- httr2::resp_body_json(extraction)

  ref_url <- NULL
  if (dev == TRUE) {
    ref_url <- paste0("https://irma.nps.gov/DataStore/Reference/Profile/",
                      reference_id)
  } else {
     ref_url <- paste0("https://irma.nps.gov/DataStore/Reference/Profile/",
                       reference_id)
  }
  if (httr2::resp_status(extraction) != 202) {
    cli::cli_warn(c("!" = paste0("Metadata extraction request failed. Please ",
                                "check that you have permissions to access ",
                                "the DataStore reference and are connected to ",
                                "the VPN or on an NPS network.")))
    return(invisible(NULL))
  } else {

  }
  if (extraction_result$state == "failed") {
    cli::cli_warn(c("!" = paste0("Metadata extraction failed. Make sure ",
                                 "your metadata is schema valid and ",
                                 "contains all the required components for ",
                                 "extraction on DataStore. Consider running ",
                                 "{.fn DPchecker::run_congruence_checks}.")))
    cli::cli_inform(c("!" = sapply(extraction_result$messages, `[[`, "text")))
    return(invisible(NULL))
  } else if (extraction_result$state == "succeeded") {

    cli::cli_inform(c("." = paste0("Metadata extraction succeeded. Verify ",
                                   "your results on DataStore by visiting: ",
                                   "{.url {ref_url}}")))
    return(invisible(NULL))
  } else if (extraction_result$state == "running") {
    wait_for_extraction(reference_id      = reference_id,
                         dev              = dev,
                         nps_internal     = nps_internal,
                         initial_interval = initial_interval,    # seconds
                         max_interval     = max_interval,   # seconds
                         backoff          = backoff,
                         max_wait         = max_wait,
                         verbose          = verbose)
  }
}

#' Check the status of metadata extraction
#'
#' Checks the status of metadata extraction for the reference type "Data Package" on DataStore. This check is performed only once and returns the value of "state" from the API request. This value may be "succeeded", "running", "failed", "request_error" or "unexpected". A request error likely means access was denied (try turning on the VPN; make sure you are targetting the correct server - dev vs prod). "Unexpected" means the resource likely doesn't exist (check the reference id).
#'
#' @param reference_id Integer. The typically 7-digit DataStore reference ID for a specific reference.
#' @param nps_internal Logical. Is the reference set or internal or restricted (or in draft status)? If so, nps_internal should be set to TRUE (and you must be on the VPN or on an NPS network). Defaults to TRUE.
#' @param dev Logical. Defaults to FALSE. Target the development or production server?
#' @param verbose Logical. Defaults to FALSE. Set to true only for API debugging as verbose responses can be quite verbose.
#'
#' @returns extract_status. A character string; one of "succeeded", "running", "failed", or "request_error" or "unexpected".
#' @export
#'
#' @examples
#' \dontrun{
#' check_dp_metadata_extraction(reference_id = 1234567)
#' }
check_dp_metadata_extraction <- function(reference_id,
                                         nps_internal = TRUE,
                                         dev = FALSE,
                                         verbose = FALSE) {
  # Validate arguments
  .validate_ref_id(ref_id = reference_id, multiple_ok = FALSE)

  # Verify that the reference_id is a data package:
  basic_info <- search_references_by_id_basic(reference_ids = reference_id,
                                              nps_internal = nps_internal,
                                              dev = dev,
                                              verbose = verbose)
  if(basic_info$referenceType != "Data Package") {
    cli::cli_warn(c("!" = paste0("Metadata extraction can only be performed ",
                                 "on references of type \"data package\".")))
    return(invisible("unexpected"))
  }

  tryCatch({
    resp <- .datastore_request(is_secure = nps_internal,
                               is_dev = dev,
                               verbose = verbose,
                               suppress_errors = TRUE) |>
      httr2::req_url_path_append("Reference", reference_id,
                                 "MetadataExtraction") |>
      httr2::req_perform()

    state <- httr2::resp_body_json(resp)$state
    if (is.null(state)) "unexpected" else state
  },
  error = function(e) {
    if (verbose) message("Metadata extraction check failed: ",
                         conditionMessage(e))
    "request_error"
  })
}

#' Wait for a data package metadata extraction to finish
#'
#' Repeatedly checks the status of a data package metadata extraction job and
#' blocks until the job reaches a final state or the maximum wait time is
#' exceeded. Checks are spaced using exponential backoff with random jitter, so
#' the interval between checks grows after each attempt up to a ceiling.
#'
#' The function first confirms that `reference_id` refers to a reference of type
#' "Data Package". Metadata extraction is only available for that type, so any
#' other type produces a warning and the function returns without polling.
#'
#' Each wait is the current interval multiplied by a random factor between 0.8
#' and 1.2 (jitter). It is also capped so that the function does not sleep
#' much past `max_wait`. The current interval is then multiplied by `backoff`,
#' up to `max_interval`.
#'
#' @param reference_id Character or numeric. The DataStore reference ID of a
#'   single data package. Exactly one ID is allowed; vectors of length greater
#'   than one produce an error.
#' @param dev Logical. If `TRUE`, query the development (non-production)
#'   version of the DataStore services. Defaults to `FALSE`.
#' @param nps_internal Logical. If `TRUE`, use the NPS-internal services, which
#'   require access to the NPS network. If `FALSE`, use the public services.
#'   Defaults to `TRUE`.
#' @param initial_interval Numeric. Seconds to wait before the second status
#'   check. Defaults to `5`.
#' @param max_interval Numeric. Upper limit, in seconds, on the interval between
#'   status checks after backoff is applied. Defaults to `60`.
#' @param backoff Numeric. Multiplier applied to the interval after each check.
#'   Use `1` for a constant interval. Defaults to `1.5`.
#' @param max_wait Numeric. Maximum total time, in seconds, to keep checking
#'   before giving up and returning a `"timeout"` state. Defaults to `65 * 60`
#'   (65 minutes).
#' @param verbose Logical. If `TRUE`, print a message after each check showing
#'   the time, reference ID, current state, number of checks, elapsed time, and
#'   delay before the next check. Also passed to the underlying status and
#'   lookup functions. Defaults to `FALSE`.
#'
#' @returns A one-row data frame with the following columns:
#'   \describe{
#'     \item{reference_id}{The reference ID that was checked.}
#'     \item{state}{The final state. One of `"succeeded"`, `"failed"`,
#'       `"request_error"`, `"unexpected"`, or `"timeout"`. `"timeout"` means
#'       `max_wait` elapsed before the extraction reached a final state.}
#'     \item{attempts}{The number of status checks made.}
#'     \item{elapsed_secs}{Total elapsed time in seconds, rounded to the
#'       nearest second.}
#'   }
#'   If `reference_id` is not a data package, a warning is issued and the
#'   function returns early without polling (see the notes on the code below).
#'
#' @seealso [check_dp_metadata_extraction()] for a single status check, and
#'   [search_references_by_id_basic()] for the reference type lookup.
#'
#' @export
#'
#' @examples
#' \dontrun{
#' # Wait for extraction on a data package, checking quietly
#' result <- wait_for_extraction(reference_id = 1234567)
#' result$state
#'
#' # Show progress, use the development services, and poll more often
#' wait_for_extraction(
#'   reference_id     = 1234567,
#'   dev              = TRUE,
#'   initial_interval = 2,
#'   max_interval     = 30,
#'   verbose          = TRUE
#' )
#'
#' # Give up after 10 minutes
#' wait_for_extraction(1234567, max_wait = 10 * 60)
#' }
wait_for_extraction <- function(reference_id,
                                dev              = FALSE,
                                nps_internal     = TRUE,
                                initial_interval = 5,    # seconds
                                max_interval     = 60,   # seconds
                                backoff          = 1.5,
                                max_wait         = 65 * 60,
                                verbose          = FALSE) {
  # Validate arguments
  .validate_ref_id(ref_id = reference_id, multiple_ok = FALSE)

  start    <- Sys.time()
  interval <- initial_interval
  attempts <- 0L

  finish <- function(state) {
    data.frame(reference_id = reference_id,
               state        = state,
               attempts     = attempts,
               elapsed_secs = round(as.numeric(difftime(Sys.time(),
                                                        start,
                                                        units = "secs"))))
  }

  #Verify that the reference_id is a data package:
  basic_info <- search_references_by_id_basic(reference_ids   = reference_id,
                                                nps_internal  = nps_internal,
                                                dev           = dev,
                                                verbose       = verbose)
  if(basic_info$referenceType != "Data Package") {
    cli::cli_warn(c("!" = paste0("Metadata extraction can only be performed ",
                                 "on references of type \"data package\".")))
    return(invisible(finish("unexpected")))
  }

  repeat {
    attempts <- attempts + 1L
    state <- check_dp_metadata_extraction(reference_id,
                                          nps_internal = nps_internal,
                                          dev          = dev,
                                          verbose      = verbose)

    # Final states, including request problems: stop immediately
    if (state %in% c("succeeded", "failed", "request_error", "unexpected")) {
      return(finish(state))
    }

    elapsed <- as.numeric(difftime(Sys.time(), start, units = "secs"))
    if (elapsed >= max_wait) return(finish("timeout"))

    delay <- min(interval * stats::runif(1, 0.8, 1.2), max_wait - elapsed + 1)

    if (verbose) {
      message(sprintf("[%s] Reference %s: %s (check %d, %.0fs elapsed); next check in %.0fs",
                      format(Sys.time(), "%H:%M:%S"), reference_id, state,
                      attempts, elapsed, delay))
    }

    Sys.sleep(delay)
    interval <- min(interval * backoff, max_interval)
  }
}

#' Set file information
#'
#' @inheritParams upload_file_to_reference
#' @param file_id The unique identifier for the file. Also referred to as the resource ID.
#' @param description A short description of the file
#' @param is_508 Is the file 508 compliant?
#'
#' @returns A tibble containing the updated file information.
#' @export
#'
#' @examples
#' \dontrun{
#'   set_file_info(2313985, file_id = 731902, description = "testing 123")
#' }
#'
set_file_info <- function(reference_id,
                          file_id, description,
                          is_508,
                          dev = TRUE,
                          interactive = TRUE,
                          verbose = FALSE) {
  # Validate arguments
  .validate_ref_id(ref_id = reference_id, multiple_ok = FALSE)

  # Set values
  nps_internal <- TRUE
  if (!missing(is_508)) {
    is_508 <- dplyr::case_when(is_508 ~ 'true',
                               .default = 'false')  # convert is_508 to a string for the API
  }

  # Verify that we're modifying the right reference
  if (interactive) {
    .user_validate_ref_title(ref_id = reference_id,
                             is_secure = nps_internal,
                             is_dev = dev,
                             verbose = verbose)
  }

  file_info <- get_file_info(reference_id,
                             file_id,
                             nps_internal = nps_internal,
                             dev = dev) |>
    dplyr::select(resourceId,
                  userSort,
                  description,
                  Is508Compliant = is508Compliant) |>
    as.list()

  if (!missing(description) && !is.null(description) && nchar(description) > 0) {
    file_info$description <- trimws(description, which = "both")
  }
  if (!missing(is_508)) {
    file_info$Is508Compliant <- is_508
  }
  # TODO: Add userSort option (currently not working right in the API)

  desc_resp <- .datastore_request(is_secure = nps_internal,
                                  is_dev = dev,
                                  verbose = verbose) |>
    httr2::req_url_path_append("Reference", reference_id, "DigitalFiles") |>
    httr2::req_body_json(file_info,
                         type = "application/json") |>
    httr2::req_method("PUT") |>
    httr2::req_perform()

  .validate_resp(desc_resp,
                 nice_msg_400 = "Could not update file info.")

  file_info <- get_file_info(reference_id = reference_id,
                             file_id = file_id,
                             nps_internal = nps_internal,
                             dev = dev)

  return(file_info)
}

#' Add editors to a DataStore reference
#'
#' @inheritParams active_directory_lookup
#' @inheritParams upload_file_to_reference
#'
#' @returns A tibble of all reference editors with columns userCode, lastName, firstName, and email
#' @export
#'
#' @examples
#' \dontrun{
#' upns <- c("gmwright@nps.gov", "ymexia@nps.gov")
#' emails <- c("enid_michael@nps.gov", "edward_abbey@nps.gov")
#'
#' all_editors <- add_reference_editors(reference_id = 00000, upns = upns, emails = emails, dev = TRUE)
#'
#' }
#'
add_reference_editors <- function(reference_id,
                                  upns,
                                  emails,
                                  dev = TRUE,
                                  interactive = TRUE,
                                  verbose = FALSE) {

  .validate_ref_id(reference_id)

  # Verify emails and UPNs with the AD verification API
  user_info <- active_directory_lookup(upns = upns, emails = emails, verbose = verbose)
  # Filter valid users
  valid_users <- dplyr::filter(user_info, found & !disabled)

  # Validate user identifiers
  if (nrow(user_info) > nrow(valid_users)) {

    # list users not found
    not_found <- dplyr::filter(user_info, !found)
    if (nrow(not_found) > 0) {
      not_found <- not_found %>%
        dplyr::pull(searchTerm) %>%
        stringr::str_flatten_comma(last = ", and ")
      not_found <- paste("user identifier(s) do not exist: ", not_found)
    } else {
      not_found <- NULL
    }

    # list deactivated users
    disabled <- dplyr::filter(user_info, disabled)
    if (nrow(disabled) > 0) {
      disabled <- disabled %>%
        dplyr::mutate(id_and_name = paste0(searchTerm, " (", cn, ")")) %>%
        dplyr::pull(id_and_name) %>%
        stringr::str_flatten_comma(last = ", and ")
      disabled <- paste("user(s) exist but are deactivated:", disabled)
    } else {
      disabled <- NULL
    }

    msg <- c(disabled, not_found)

    if (nrow(valid_users) > 0) {
      names(msg) <- rep("!", length(msg))
      cli::cli_warn(c(paste0("The following users could not be added as ",
                             "editors because... ",
                             msg)))  # If there are some valid users, just throw a warning
    } else {
      names(msg) <- rep("x", length(msg))
      cli::cli_abort(c("No users could be added as editors because... ",
                       msg))  # If there are no valid users, throw an error
    }
  }

  # Verify that we're modifying the right reference
  if (interactive) {
    .user_validate_ref_title(ref_id = reference_id,
                             is_secure = TRUE,
                             is_dev = dev,
                             verbose = verbose)
  }

  # Actually add the editors, finally

  # Get userCode (UPN), lastName, firstName, and email
  valid_users <- dplyr::select(valid_users,
                               userCode = userPrincipalName,
                               lastName = sn,
                               firstName = givenName,
                               email = mail)
  valid_users <- apply(valid_users, MARGIN = 1, FUN = as.list)

  added_editors <- .datastore_request(is_secure = TRUE,
                                     is_dev = dev,
                                     verbose = verbose) |>
    httr2::req_url_path_append("Reference", reference_id, "Owners") |>
    httr2::req_body_json(valid_users) |>
    httr2::req_perform()

  .validate_resp(added_editors)

  all_editors <- httr2::resp_body_json(added_editors)
  all_editors <- suppressWarnings(data.table::rbindlist(all_editors,
                                                        use.names = TRUE,
                                                        fill = TRUE))
  all_editors <- tibble::as_tibble(all_editors)

  return(all_editors)
}


#' Add keywords to a DataStore reference
#'
#' @param keywords A character vector of keywords
#' @inheritParams upload_file_to_reference
#'
#' @returns A character vector of all keywords for the reference
#' @export
#'
#' @examples
#' \dontrun{
#' my_keywords <- c("bison", "human-wildlife conflict", "visitor injuries")
#' all_keywords <- add_keywords(reference_id = 00000, keywords = my_keywords, dev = TRUE)
#' }
#'
add_keywords <- function(reference_id, keywords, dev = TRUE, interactive = TRUE, verbose = FALSE) {
  .validate_ref_id(reference_id)

  # Verify that we're modifying the right reference
  if (interactive) {
    .user_validate_ref_title(ref_id = reference_id,
                             is_secure = TRUE,
                             is_dev = dev,
                             verbose = verbose)
  }

  # Add the keywords
  added_keywords <- .datastore_request(is_secure = TRUE, is_dev = dev, verbose = verbose) |>
    httr2::req_url_path_append("Reference", reference_id, "Keywords") |>
    httr2::req_body_json(as.list(keywords)) |>
    httr2::req_method("POST") |>
    httr2::req_perform()

  .validate_resp(added_keywords)

  all_keywords <- httr2::resp_body_json(added_keywords)
  added_keywords <- unlist(all_keywords)

  return(added_keywords)
}

#' Add producing units to a DataStore reference
#'
#' @param nps_units A character vector of park/unit codes
#' @inheritParams upload_file_to_reference
#'
#' @returns A character vector of all unit codes for the reference
#' @export
#'
#' @examples
#' \dontrun{
#' my_producing_units <- c("LAKE", "DEVA", "MOJA", "JOTR")
#' all_producing_units <- add_producing_units(reference_id = 00000, parks = my_content_units, dev = TRUE)
#' }
#'

add_producing_units <- function(reference_id, nps_units, dev = TRUE,
                                interactive = TRUE) {
  .validate_ref_id(reference_id)

  # Verify that we're modifying the right reference
  if (interactive) {
    .user_validate_ref_title(ref_id = reference_id,
                             is_secure = TRUE,
                             is_dev = dev)
  }

  nps_units <- lapply(nps_units, function(nps_unit) {
    return(list(unitCode = nps_unit))
  })


  # Add the units
  added_nps_units <- .datastore_request(is_secure = TRUE, is_dev = dev) |>
    httr2::req_url_path_append("Reference", reference_id, "ProducingUnits") |>
    httr2::req_body_json(nps_units) |>
    httr2::req_method("POST") |>
    httr2::req_perform()

  .validate_resp(added_nps_units, details = "exceptionMessage")

  all_parks <- httr2::resp_body_json(added_nps_units)
  all_parks <- sapply(all_parks, function(park){
    return(park$unitCode)
  })

  return(all_parks)
}

#' Add content units to a DataStore reference
#'
#' @param parks A character vector of park/unit codes
#' @inheritParams upload_file_to_reference
#' @param include_linked_units For unit codes that contain other units (e.g. an I&M network or region), should the contained units also be added?
#' @param add_bounding_box Add the unit's bounding box to the reference's geographic coverage?
#'
#' @returns A character vector of all unit codes for the reference
#' @export
#'
#' @examples
#' \dontrun{
#' my_content_units <- c("LAKE", "DEVA", "MOJA", "JOTR")
#' all_content_units <- add_content_units(reference_id = 00000, parks = my_content_units, dev = TRUE)
#' }
#'
add_content_units <- function(reference_id, parks, include_linked_units = FALSE, add_bounding_box = TRUE, dev = TRUE, interactive = TRUE, verbose = FALSE) {
  .validate_ref_id(reference_id)

  # Verify that we're modifying the right reference
  if (interactive) {
    .user_validate_ref_title(ref_id = reference_id,
                             is_secure = TRUE,
                             is_dev = dev,
                             verbose = verbose)
  }

  parks <- lapply(parks, function(park) {
    return(list(unitCode = park,
                andLinkedUnits = include_linked_units,
                andBoundingBox = add_bounding_box))
  })

  # Add the parks
  added_parks <- .datastore_request(is_secure = TRUE, is_dev = dev, verbose = verbose) |>
    httr2::req_url_path_append("Reference", reference_id, "Units") |>
    httr2::req_body_json(parks) |>
    httr2::req_method("POST") |>
    httr2::req_perform()

  .validate_resp(added_parks, details = "exceptionMessage")

  all_parks <- httr2::resp_body_json(added_parks)
  all_parks <- sapply(all_parks, function(park){
    return(park$unitCode)
  })

  return(all_parks)
}


#' Add external links to a DataStore reference
#'
#' @param url The full URL you wish to add as an external link. Web URLs must start with "https://".
#' @param description A description of the external link.
#' @param last_verified Character. The date in ISO 8601 format (e.g. "2025-07-21") when the URL was last verified to be correct and working. You can almost always allow this to default to the current date.
#' @inheritParams upload_file_to_reference
#'
#' @returns A list of information about the link that was added
#' @export
#'
#' @examples
#' \dontrun{
#' link_added <- add_external_link(reference_id = 00000,
#' url = "https://www.nps.gov/im",
#' description = "I&M homepage",
#' dev = TRUE)
#' }
#'
add_external_link <- function(reference_id, url, description, last_verified = format(Sys.Date(), "%Y-%m-%d"), dev = TRUE, interactive = TRUE, verbose = FALSE) {

  .validate_ref_id(reference_id)

  # Verify that we're modifying the right reference
  if (interactive) {
    .user_validate_ref_title(ref_id = reference_id,
                             is_secure = TRUE,
                             is_dev = dev,
                             verbose = verbose)
  }

  links <- list(resourceId = 0,
                userSort = 0,
                description = description,
                uri = url,
                lastVerified = last_verified)

  added_link <- .datastore_request(is_secure = TRUE, is_dev = dev, verbose = verbose) |>
    httr2::req_url_path_append("Reference", reference_id, "ExternalLinks") |>
    httr2::req_body_json(links) |>
    httr2::req_method("POST") |>
    httr2::req_perform()

  .validate_resp(added_link, nice_msg_500 = httr2::resp_body_json(added_link)$exceptionMessage)

  link_info <- httr2::resp_body_json(added_link)

  return(link_info)
}

#' Replace the bibliography in a DataStore reference
#'
#' To update specific elements of the bibliography, use the "set_" functions for those elements instead.
#'
#' @param bibliography A list representing a DataStore bibliography. It is recommended that you retrieve the current bibliography using `get_bibliography_editable()` and then modify it as needed.
#' @inheritParams upload_file_to_reference
#'
#' @returns A list representing the new bibliography.
#' @export
#'
#' @examples
#' \dontrun{
#' bib <- get_bibliography(reference_id = 00000)
#' bib$description <- "This is a new description for this reference"
#' bib$notes <- "This reference is for testing purposes only"
#' new_bib <- set_bibliography(reference_id = 00000, bibliography = bib, dev = TRUE)
#' }
#'
set_bibliography <- function(reference_id, bibliography, dev = TRUE, interactive = TRUE, verbose = FALSE) {

  .validate_ref_id(reference_id)

  # Verify that we're modifying the right reference
  if (interactive) {
    .user_validate_ref_title(ref_id = reference_id,
                             is_secure = TRUE,
                             is_dev = dev)
  }

  bib <- .datastore_request(is_secure = TRUE, is_dev = dev, verbose = verbose) |>
    httr2::req_url_path_append("Reference", reference_id, "Bibliography") |>
    httr2::req_body_json(bibliography) |>
    httr2::req_method("PUT") |>
    httr2::req_perform()

  .validate_resp(bib)

  bib <- httr2::resp_body_json(bib)

  return(bib)
}

#' Set the flag that indicates whether a reference was created by or for NPS
#'
#' @param by_for_nps TRUE or FALSE: was this reference created by or for NPS?
#' @inheritParams upload_file_to_reference
#'
#' @returns A list representing the full updated bibliography.
#' @export
#'
#' @examples
#' \dontrun{
#' new_bib <- set_by_for_nps(reference_id = 000000, by_for_nps = TRUE)
#' new_bib <- set_by_for_nps(reference_id = 000000, by_for_nps = TRUE, dev = FALSE)
#' }
set_by_for_nps <- function(reference_id, by_for_nps, dev = TRUE, interactive = TRUE, verbose = FALSE) {

  # Validate arguments
  .validate_truefalse(by_for_nps)
  .validate_ref_id(reference_id)

  # Validate that reference is in draft mode, otherwise can't alter bibliography
  .validate_lifecycle(ref_id = reference_id, expected_lifecycle = "Draft", is_dev = dev)

  # Set values
  nps_internal <- TRUE
  by_for_nps <- dplyr::case_when(by_for_nps ~ 'true',
                                 !by_for_nps ~ 'false',
                                 .default = NA_character_)  # convert by_for_nps to a string for the API

  # Verify that we're modifying the right reference
  if (interactive) {
    .user_validate_ref_title(ref_id = reference_id,
                             is_secure = TRUE,
                             is_dev = dev,
                             verbose = verbose)
  }

  body <- list(isAgencyOriginated = by_for_nps)

  bib <- .datastore_request(is_secure = TRUE, is_dev = dev, verbose = verbose) |>
    httr2::req_url_path_append("Reference", reference_id, "Bibliography") |>
    httr2::req_body_json(body) |>
    httr2::req_method("PATCH") |>  # PATCH ensures that only the specified field (isAgencyOriginated) gets modified, not the whole bibliography
    httr2::req_perform()

  .validate_resp(bib)

  bib <- httr2::resp_body_json(bib)

  invisible(bib)
}

#' Set contact(s) for a reference
#'
#' Under the hood, DataStore references have up to three "contact" lists, which map to authors, creators, contacts, etc. depending on the reference type. Each contact list can contain multiple individuals or organizations.
#'
#' This function is meant to be called by reference-type-specific wrapper functions, which are more user-friendly. It's best to use those instead.
#'
#' When modifying existing contacts for a reference, it's best to retrieve the contacts list using [get_bibliography()] and modify as needed.
#'
#' @param contacts A dataframe with the following columns:
#'  * `contactTypeKey`: Required. The key corresponding to the contact type for this reference. Use [get_contact_types()] to look up the appropriate key for a given reference type.
#'  * `contactType`: Optional. This column is ignored, but allowed for code clarity and for compatibility with contacts table returned by [get_bibliography()]
#'  * `primaryName`: Required. Last name/family name. Also used for the name of an organization, corporation, or other entity.
#'  * `firstName`: First name/given name. Leave blank for organizations/corporations.
#'  * `middleName`: Middle name or middle initial. Leave blank for organizations/corporations.
#'  * `affiliation`: Employer or organization the contact belonged to when they were involved in the project
#'  * `orcid`: 16-digit unique persistent identifier for individuals engaging in research, scholarship, and innovation. If you're a contact on a DataStore reference, you should probably have an [ORCID](https://orcid.org)! You can omit this column or set it to NA if not applicable.
#'  * `isCorporate`: Required. Set to TRUE if contact is an organization/corporation. Otherwise set to FALSE.
#'
#'  Note that in DataStore, the lists for contact type keys 1, 2, and 3 each map to a specific _type_ of contact, which depends on the reference type. Not every reference uses all three contact fields. Use [get_contact_types()] if you're not sure what each contact field corresponds to.
#' @inheritParams upload_file_to_reference
#'
#' @returns A list representing the full updated bibliography.
#' @export
#'
#' @examples
#' \dontrun{
#' new_bib <- set_by_for_nps(reference_id = 000000, by_for_nps = TRUE)
#' new_bib <- set_by_for_nps(reference_id = 000000, by_for_nps = TRUE, dev = FALSE)
#' }
set_contacts <- function(reference_id, contacts, dev = TRUE, interactive = TRUE, verbose = FALSE) {

  # Validate arguments
  .validate_ref_id(reference_id)
  .validate_truefalse(dev)
  .validate_truefalse(interactive)

  # Validate contacts table
  # Are required columns present?
  req_cols <- c("contactTypeKey", "primaryName", "isCorporate")
  if (!all((req_cols %in% names(contacts)))) {
    cli::cli_abort("`contacts` dataframe must contain the following columns: {req_cols}. See `?set_contacts` for details.")
  }
  # make sure contactTypeKey and primaryName are present and valid
  if (any(is.na(contacts$contactTypeKey))) {
    cli::cli_abort("`contactTypeKey` is required for every contact.")
  }
  if (!all(contacts$contactTypeKey %in% c(1, 2, 3))) {
    cli::cli_abort("`contactTypeKey` must be 1, 2, or 3.")
  }
  if (any(is.na(contacts$primaryName))) {
    cli::cli_abort("`primaryName` is required for every contact.")
  }

  # Validate that reference is in draft mode, otherwise can't alter bibliography
  .validate_lifecycle(ref_id = reference_id, expected_lifecycle = "Draft", is_dev = dev)

  # Set values
  nps_internal <- TRUE

  # Verify that we're modifying the right reference
  if (interactive) {
    .user_validate_ref_title(ref_id = reference_id,
                             is_secure = TRUE,
                             is_dev = dev)
  }


  # Select necessary columns and add (empty) optional columns that may be missing
  contact_cols <- c("contactTypeKey", "title", "primaryName", "firstName", "middleName", "suffix", "affiliation", "isCorporate", "orcid")
  contacts <- dplyr::select(contacts, dplyr::any_of(contact_cols))
  missing_cols <- contact_cols[!(contact_cols %in% names(contacts))]
  contacts[missing_cols] <- NA_character_

  # Turn empty strings into NA
  contacts <- dplyr::mutate(contacts, dplyr::across(dplyr::where(is.character), ~dplyr::na_if(., "")))

  # Turn contacts dataframe into a properly formatted list
  body <- sapply(unique(contacts$contactTypeKey), function(key) {
    contacts_by_type <- contacts |>
      dplyr::filter(contactTypeKey == key) |>
      dplyr::select(contact_cols[2:length(contact_cols)]) |>
      dplyr::rename(ORCID = orcid)
    contacts_by_type <- purrr::transpose(contacts_by_type)
    return(contacts_by_type)
  }, simplify = FALSE, USE.NAMES = TRUE)

  names(body) <- paste0("contacts", unique(contacts$contactTypeKey))

  bib <- .datastore_request(is_secure = TRUE, is_dev = dev, verbose = verbose) |>
    httr2::req_url_path_append("Reference", reference_id, "Bibliography") |>
    httr2::req_body_json(body) |>
    httr2::req_method("PATCH") |>  # PATCH ensures that only the specified field (isAgencyOriginated) gets modified, not the whole bibliography
    httr2::req_perform()

  .validate_resp(bib)

  bib <- .tidy_bibliography(bib)

  invisible(bib$contacts)
}

#' Add DataStore reference(s) to a Project reference
#'
#' @param project_id The reference ID of the Project
#' @inheritParams search_references_by_id
#' @inheritParams upload_file_to_reference
#'
#' @returns A character vector of all keywords for the reference
#' @export
#'
#' @examples
#' \dontrun{
#'   proj_id <- 1111111
#'   ref_ids <- c(000000, 222222)
#'   add_to_project(project_id = proj_id,
#'                  reference_ids = ref_ids,
#'                  dev = TRUE)
#' }
#'
add_to_project <- function(project_id, reference_ids, dev = TRUE, interactive = TRUE, verbose = FALSE) {
  .validate_ref_id(project_id)
  .validate_ref_id(reference_ids, multiple_ok = TRUE)

  # Verify that we're modifying the right reference
  if (interactive) {
    .user_validate_ref_title(ref_id = project_id,
                             is_secure = TRUE,
                             is_dev = dev,
                             verbose = verbose)
  }

  # Add the references to the project
  added_refs <- .datastore_request(is_secure = TRUE, is_dev = dev, verbose = verbose) |>
    httr2::req_url_path_append("Reference", project_id, "ProductReference") |>
    httr2::req_body_json(as.list(reference_ids)) |>
    httr2::req_method("POST") |>
    httr2::req_perform()

  .validate_resp(added_refs)

  added_refs <- httr2::resp_body_json(added_refs)

  return(added_refs)
}

#' Set the license for a DataStore reference
#'
#' Any existing license will be overwritten.
#'
#' @param license_type_id The numeric ID of the license you wish to apply.
#' @inheritParams upload_file_to_reference
#'
#' @returns A list of the referenceId and the licenseTypeId
#' @export
#'
#' @examples
#' \dontrun{
#' new_bib <- add_license(000000,
#'                        license_id = 1)  # CC0 license
#' }
#'
set_license <- function(reference_id, license_type_id, dev = TRUE, interactive = TRUE, verbose = FALSE) {

  .validate_ref_id(reference_id)

  # Verify that we're modifying the right reference
  if (interactive) {
    .user_validate_ref_title(ref_id = reference_id,
                             is_secure = TRUE,
                             is_dev = dev,
                             verbose = verbose)
  }

  added_license <- .datastore_request(is_secure = TRUE, is_dev = dev, verbose = verbose) |>
    httr2::req_url_path_append("Reference", reference_id, "LicenseType") |>
    httr2::req_body_json(list(LicenseTypeId = license_type_id)) |>
    httr2::req_method("PUT") |>
    httr2::req_perform()

  .validate_resp(added_license)

  license_info <- httr2::resp_body_json(added_license)

  return(license_info)
}


#' Activate a reference
#'
#' Use with caution! It's usually a better idea to review the reference on the DataStore website and manually activate it.
#'
#' @inheritParams upload_file_to_reference
#'
#' @returns Invisibly returns the current lifecycle information for the reference
#'
#' @export
#'
#' @examples
#' \dontrun{
#'   lifecycle_info <- set_lifecycle_active(reference_id = 652358)
#' }
#'
set_lifecycle_active <- function(reference_id, dev = TRUE, interactive = TRUE, verbose = FALSE) {
  .validate_ref_id(reference_id)
  # Verify that we're modifying the right reference
  if (interactive) {
    .user_validate_ref_title(ref_id = reference_id,
                             is_secure = TRUE,
                             is_dev = dev,
                             verbose = verbose)
  }

  lifecycle_info <- .datastore_request(is_secure = TRUE, is_dev = dev, verbose = verbose) |>
    httr2::req_url_path_append("Reference", reference_id, "Lifecycle", "Active") |>
    httr2::req_body_json(list()) |>
    httr2::req_method("PUT") |>
    httr2::req_perform()

  .validate_resp(lifecycle_info,
                 nice_msg_500 = "DataStore could not change the reference lifecycle. See below for details.",
                 details = "exceptionMessage")

  lifecycle_info <- get_lifecycle_info(reference_id = reference_id, dev = dev)

  invisible(lifecycle_info)
}

#' Set a reference to draft mode
#'
#' Use with extreme caution! You may not be able to reactivate via the API if you are working with an older reference that is missing multiple required fields.
#'
#' @inheritParams upload_file_to_reference
#'
#' @returns Invisibly returns the current lifecycle information for the reference
#'
#' @examples
#' \dontrun{
#'   lifecycle_info <- set_lifecycle_draft(reference_id = 652358)
#' }
#'
set_lifecycle_draft <- function(reference_id, dev = TRUE, interactive = TRUE, verbose = FALSE) {
  .validate_ref_id(reference_id)
  # Verify that we're modifying the right reference
  if (interactive) {
    .user_validate_ref_title(ref_id = reference_id,
                             is_secure = TRUE,
                             is_dev = dev,
                             verbose = verbose)
  }


  lifecycle_info <- .datastore_request(is_secure = TRUE, is_dev = dev, verbose = verbose) |>
    httr2::req_url_path_append("Reference", reference_id, "Lifecycle", "Draft") |>
    httr2::req_body_json(list()) |>
    httr2::req_method("PUT") |>
    httr2::req_perform()

  .validate_resp(lifecycle_info,
                 nice_msg_500 = "DataStore could not change the reference lifecycle. See below for details.",
                 details = "exceptionMessage")

  lifecycle_info <- get_lifecycle_info(reference_id = reference_id, dev = dev)

  invisible(lifecycle_info)
}
