#' Search NPS DataStore references by their ID
#'
#' @inheritParams upload_file_to_reference
#' @param reference_ids Numeric vector of reference IDs.
#' @param nps_internal Logical. NPS users on the internal network can set to TRUE to authenticate and view non-public data and create or modify references. All other users can ignore this argument and allow it to default to FALSE.
#' @param dev Logical. Set to TRUE to use the development & testing version of the API. If this means nothing to you, ignore and allow it to default to FALSE.
#'
#' @returns A named list containing detailed information about each reference, where the names are the reference IDs.
#' @export
#'
#' @examples
#' \dontrun{
#' ids <- example_ref_ids(n = 2, seed = 2025)
#' ref_profiles <- search_references_by_id(reference_ids = ids,
#'                                         nps_internal = FALSE,
#'                                         dev = FALSE)
#' }
#'
search_references_by_id <- function(reference_ids, nps_internal = FALSE, dev = FALSE, verbose = FALSE) {
  .validate_truefalse(nps_internal)
  .validate_truefalse(dev)

  reference_ids <- unique(reference_ids)  # Make sure there aren't duplicate IDs

  .validate_ref_id(reference_ids, multiple_ok = TRUE)

  # The DataStore API only returns reference profiles for a maximum of 25 IDs,
  # so we have to make multiple requests if there are more than 25
  n_requests <- ceiling(length(reference_ids)/25)

  references <- list()
  for (i in 1:n_requests) {
    start <- (i - 1) * 25 + 1
    end <- min(i * 25, length(reference_ids))
    ref_ids <- reference_ids[start:end]

    references <- c(references,
                    .get_reference_profiles(ref_ids,
                                            is_secure = nps_internal,
                                            is_dev = dev))
  }

  if (length(references) == 0) {
    cli::cli_abort("Could not retrieve information for any of the requested references.")
  } else if (length(references) < length(reference_ids)) {
    ids_returned <- sapply(references, function(refs) {refs$referenceId})
    ids_missing <- reference_ids[!(reference_ids %in% ids_returned)]
    cli::cli_warn("Could not retrieve information for the following reference IDs: {.val {ids_missing}}.")
  }

  return(references)
}

#' Search NPS DataStore references by ID
#'
#' Retrieve only basic information about each reference. To return more detailed information about references, use `search_references_by_id()` instead.
#'
#' @inheritParams search_references_by_id
#'
#' @returns A tibble containing basic information about each reference.
#' @export
#'
#' @examples
#' \dontrun{
#' ids <- example_ref_ids(n = 2, seed = 2025)
#' ref_profiles <- search_references_by_id_basic(reference_ids = ids,
#'                                         nps_internal = FALSE,
#'                                         dev = FALSE)
#' }
#'
search_references_by_id_basic <- function(reference_ids, nps_internal = FALSE, dev = FALSE, verbose = FALSE) {

  reference_ids <- unique(reference_ids)  # Make sure there aren't duplicate IDs

  .validate_ref_id(reference_ids, multiple_ok = TRUE)

  # Perform the request
  request <- .datastore_request(is_secure = nps_internal, is_dev = dev, verbose = verbose) |>
    httr2::req_url_path_append("ReferenceCodeSearch") |>
    httr2::req_url_query(q = reference_ids, .multi = "comma") |>
    httr2::req_perform()

  .validate_resp(request)

  references <- httr2::resp_body_json(request)

  # Convert nested list to single dataframe
  references <- suppressWarnings(data.table::rbindlist(references, use.names = TRUE, fill = TRUE))
  references <- tibble::as_tibble(references)

  if (nrow(references) == 0) {
    cli::cli_abort("Could not retrieve information for any of the requested references.")
  } else if (nrow(references) < length(reference_ids)) {
    ids_missing <- reference_ids[!(reference_ids %in% references$referenceId)]
    cli::cli_warn("Could not retrieve information for the following reference IDs: {.val {ids_missing}}.")
  }

  return(references)
}


#' List the editors of a DataStore reference
#'
#' Only available for NPS users on the internal network.
#'
#' @inheritParams upload_file_to_reference
#' @inheritParams search_references_by_id
#'
#' @returns A tibble with the username, last name, first name, and email of each reference owner.
#' @export
#'
#' @examples
#' \dontrun{
#' editors <- get_reference_editors(reference_id = 652358)
#' }
#'
get_reference_editors <- function(reference_id, dev = FALSE, verbose = FALSE) {

  .validate_ref_id(reference_id)

  editors <- .datastore_request(is_secure = TRUE, is_dev = dev, verbose = verbose) |>
    httr2::req_url_path_append("Reference", reference_id, "Owners") |>
    httr2::req_perform()

  .validate_resp(editors)

  editors <- httr2::resp_body_json(editors)

  editors <- suppressWarnings(data.table::rbindlist(editors, use.names = TRUE, fill = TRUE))
  editors <- tibble::as_tibble(editors)

  return(editors)
}

#' Retrieve the keywords for a DataStore reference
#'
#' @inheritParams upload_file_to_reference
#' @inheritParams search_references_by_id
#'
#' @returns A character vector of keywords.
#' @export
#'
#' @examples
#' keywords <- get_keywords(reference_id = 652358)
#'
get_keywords <- function(reference_id, nps_internal = FALSE, dev = FALSE, verbose = FALSE) {

  .validate_ref_id(reference_id)

  keywords <- .datastore_request(is_secure = nps_internal, is_dev = dev, verbose = verbose) |>
    httr2::req_url_path_append("Reference", reference_id, "Keywords") |>
    httr2::req_perform()

  .validate_resp(keywords)

  keywords <- httr2::resp_body_json(keywords)

  keywords <- unlist(keywords)
  keywords <- trimws(keywords, which = "both")

  return(keywords)
}

#' Retrieve the external links from a DataStore reference
#'
#' @inheritParams upload_file_to_reference
#' @inheritParams search_references_by_id
#'
#' @returns A tibble with columns userSort, resourceId, lastUpdate, description, uri, and lastVerified.
#' @export
#'
#' @examples
#' \dontrun{
#' links <- get_external_links(reference_id = 652358)
#' }
#'
get_external_links <- function(reference_id, nps_internal = FALSE, dev = FALSE, verbose = FALSE) {

  .validate_ref_id(reference_id)

  links <- .datastore_request(is_secure = nps_internal, is_dev = dev, verbose = verbose) |>
    httr2::req_url_path_append("Reference", reference_id, "ExternalLinks") |>
    httr2::req_method("GET") |>
    httr2::req_perform()

  .validate_resp(links)

  links <- httr2::resp_body_json(links)

  links <- suppressWarnings(data.table::rbindlist(links, use.names = TRUE, fill = TRUE))
  links <- tibble::as_tibble(links)

  if (nrow(links) > 0) {
    links <- links |>
      dplyr::mutate(lastUpdate = lubridate::ymd_hms(lastUpdate)) |>
      dplyr::arrange(userSort)
  }

  return(links)
}

#' Retrieve information about files associated with a DataStore reference
#'
#' @inheritParams upload_file_to_reference
#' @inheritParams search_references_by_id
#' @param file_id Optional. Omit to retrieve info for all files in the reference. Unique ID (sometimes referred to as "resource ID" in DataStore) corresponding to the file you would like information about.
#'
#' @returns A tibble with columns userSort, resourceId, lastUpdate, description, fileName, fileSize_kb, extension, mimeType, downloadLink, and is508Compliant. Returns a zero-length tibble if no files exist.
#' @export
#'
#' @examples
#' \dontrun{
#' all_files <- get_file_info(reference_id = 652358)
#' specific_file <- get_file_info(reference_id = 2305163, file_id = 706913)
#' }
#'
get_file_info <- function(reference_id, file_id, nps_internal = FALSE, dev = FALSE, verbose = FALSE) {

  .validate_ref_id(reference_id)

  if (missing(file_id)) {
    files <- .datastore_request(is_secure = nps_internal, is_dev = dev, verbose = verbose) |>
      httr2::req_url_path_append("Reference", reference_id, "DigitalFiles") |>
      httr2::req_method("GET") |>
      httr2::req_perform()
  } else {
    files <- .datastore_request(is_secure = nps_internal, is_dev = dev, verbose = verbose) |>
      httr2::req_url_path_append("Reference", reference_id, "DigitalFiles", file_id) |>
      httr2::req_method("GET") |>
      httr2::req_perform()
  }

  .validate_resp(files)

  files <- httr2::resp_body_json(files)

  if (!missing(file_id)) {
    # when getting file info by file id, need to nest results in a length 1 list to keep structure consistent for rbindlist
    files <- list(files)
  }
  files <- suppressWarnings(data.table::rbindlist(files, use.names = TRUE, fill = TRUE))
  files <- tibble::as_tibble(files)

  if (nrow(files) > 0) {
    files <- files |>
      dplyr::select(userSort,
                    resourceId,
                    lastUpdate,
                    description,
                    fileName,
                    fileSize_kb = fileSize,
                    extension,
                    mimeType,
                    downloadLink,
                    is508Compliant
      ) |>
      dplyr::mutate(fileSize_kb = fileSize_kb/1024,
                    lastUpdate = lubridate::ymd_hms(lastUpdate)) |>
      dplyr::arrange(userSort)
  }

  return(files)
}


#' Returns a reference bibliography
#'
#' `get_bibliography_editable` returns a reference bibliography in the same format as the PUT API endpoint for setting bibliographies. The results of the `get_bibliography_editable` function can be edited and submitted as the body of the API call in set `set_bibliography`. Responses can be formatted as either nested R lists or json.
#'
#' @inheritParams upload_file_to_reference
#' @inheritParams search_references_by_id
#' @param as_json Logical. Defaults to FALSE. If as_json is FALSE, get_bibliography_editable will return a nested R list. If as_json is TRUE, it will return json.
#'
#' @returns nested list (as_json = FALSE) or character string (as_json = TRUE).
#' @export
#'
#' @examples
#' \dontrun{
#' bibliography <- get_bibliography_editable(reference_id = 652358)
#' }
#'
get_bibliography_editable <- function(reference_id,
                                      nps_internal = FALSE,
                                      dev = FALSE,
                                      verbose = FALSE,
                                      as_json = FALSE) {

  .validate_ref_id(reference_id)

  bib <- .datastore_request(is_secure = nps_internal,
                            is_dev = dev,
                            verbose = verbose) |>
    httr2::req_url_path_append("Reference",
                               reference_id,
                               "Bibliography",
                               "Editable") |>
    httr2::req_method("GET") |>
    httr2::req_perform()

  .validate_resp(bib)

  if (!as_json) {
    bib <- .tidy_bibliography(bib)
  } else {
    bib <- httr2::resp_body_string(bib)
    bib <- jsonlite::prettify(bib)

  }
  return(bib)
}


#' Retrieve the bibliographic information from a DataStore reference
#'
#' @inheritParams upload_file_to_reference
#' @inheritParams search_references_by_id
#'
#' @returns A list containing bibliographic information.
#' @export
#'
#' @examples
#' \dontrun{
#'   bib <- get_bibliography(reference_id = 652358)
#' }
#'
get_bibliography <- function(reference_id, nps_internal = FALSE, dev = FALSE, verbose = FALSE) {

  .validate_ref_id(reference_id)

  bib <- .datastore_request(is_secure = nps_internal, is_dev = dev, verbose = verbose) |>
    httr2::req_url_path_append("Reference", reference_id, "Bibliography") |>
    httr2::req_method("GET") |>
    httr2::req_perform()

  .validate_resp(bib)

  bib <- .tidy_bibliography(bib)

  return(bib)
}


#' Retrieve the park units from a DataStore reference
#'
#'@inheritParams upload_file_to_reference
#'@inheritParams search_references_by_id
#'
#' @returns A tibble of park codes and park names.
#' @export
#'
#' @examples
#' \dontrun{
#' park_units <- get_park_units(reference_id = 2305911)
#' }
#'
get_park_units <- function(reference_id, nps_internal = FALSE, dev = FALSE, verbose = FALSE) {

  .validate_ref_id(reference_id)

  park_units <- .datastore_request(is_secure = nps_internal, is_dev = dev, verbose = verbose) |>
    httr2::req_url_path_append("Reference", reference_id, "Units") |>
    httr2::req_perform()

  .validate_resp(park_units)

  park_units <- httr2::resp_body_json(park_units)

  if(length(park_units) == 0) {
    cli::cli_inform("There are no park units associated with this reference.")
  } else {
    park_units <- paste(sapply(park_units, `[[`, "unitCode"), collapse = ";")

    unit_names <- httr2::request("https://irmaservices.nps.gov/Unit/v2/api/") |>
      httr2::req_url_path_append(park_units)|>
      httr2::req_headers(format = "json") |>
      httr2::req_headers(Accept = "application/json") |>
      httr2::req_perform()

    .validate_resp(unit_names)

    unit_names <- httr2::resp_body_json(unit_names)

    unit_names <- tibble::as_tibble(
      do.call(rbind,
              lapply(unit_names, function(x) {
                data.frame(
                  UnitCode = as.character(x[["UnitCode"]])[1],
                  UnitName = as.character(x[["FullName"]])[1],
                  stringsAsFactors = FALSE)
              }))
    )
  }

  return(unit_names)
}

#' Determine if a reference was created by/for the NPS
#'
#' @inheritParams get_bibliography
#'
#' @returns TRUE if the reference was created by or for the NPS, FALSE if not.
#' @export
#'
#' @examples
#' \dontrun{
#'   by_for_nps <- get_by_for_nps(reference_id = 652358)
#' }
#'
get_by_for_nps <- function(reference_id, nps_internal = FALSE, dev = FALSE, verbose = FALSE) {
  bib <- get_bibliography(reference_id, nps_internal, dev)
  by_for_nps <- bib$isAgencyOriginated

  return(by_for_nps)
}

#' Retrieve the current lifecycle status of a reference.
#' Only works for internal NPS users.
#'
#' @inheritParams get_bibliography
#'
#' @returns A list of lifecycle information for the reference
#' @export
#'
#' @examples
#' \dontrun{
#'   lifecycle_info <- get_lifecycle_info(reference_id = 652358)
#'   lifecycle = lifecycle_info$lifecycle
#' }
#'
get_lifecycle_info <- function(reference_id, dev = FALSE, verbose = FALSE) {
  .validate_ref_id(reference_id)

  nps_internal <- TRUE

  lifecycle_info <- .datastore_request(is_secure = nps_internal, is_dev = dev, verbose = verbose) |>
    httr2::req_url_path_append("Reference", reference_id, "LifecycleConstraints") |>
    httr2::req_method("GET") |>
    httr2::req_perform()

  .validate_resp(lifecycle_info)

  lifecycle_info <- httr2::resp_body_json(lifecycle_info)

  return(lifecycle_info)
}
