# NPSdatastore (development version)
## 2026-12-30
  * remove middle names/initials from aut, cre in DESCRIPTION for QCkit `create_datastore_code` compatibility.

## 2026-12-23
  * remove unnecessary QCkit from Remotes in DESCRIPTION

# NPSdatastore 1.0.0 ("AWD is not 4x4")
## 2026-12-17
  * Updated version to 1.0.0
  * Typos and bug fixes associated with review of PR #51
  
## 2026-12-08
  * update `set_bibliography` to take the output from `get_bibliography_editable` as input. 
  * Add new function `get_bibliography_editable` to hit a new endpoint. This endpoint returns bibliographic information for a reference in the same format as it should/can be submitted to `set_bibliography` whereas `get_bibliography` returned information in a format that was not compatible with `set_bibliography`.
## 2026-12-07
  * Breaking API change: the DataStore Legal Authority lookup moved from `FixedList/AccessConstraints/LegalAuthority` to `FixedList/LegalAuthority`. `get_legal_authority()` now uses the new path. The `AccessConstraints` lookups (Distribution, Quality, Sensitivity, SensitivityDetail) return 404 and are not used by this package.
    
## 2026-09-17
  * add two new functions, `get_unit_geography` and `get_all_nps_units` that hit the Units API via a new helper function `.get_base_units_url`

## 2026-09-03
  * move all function for lookup lists to a separate lookup_lists.R file
  * add function `get_legal_authority` for retrieving a list of authorities to use when restricting file downloads on DataStore

## 2026-08-26
  * Add file lifecycle.R
  * Add function `delete_inactive_ref`
  
## 2026-08-07
  * Add function `add_producing_units`

* `.datastore_request()` now includes a `verbose` option that prints the API request info to the console, and this can be enabled for any function in the package. It is, in fact, verbose, so don't use this option unless you are debugging and truly need diagnostic info regarding the API request.
* `.datastore_request()` now adds a user-agent string identifying this package
* add news.md
