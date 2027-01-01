drive_api <- "https://www.googleapis.com/drive/v3/files"
drive_upload_api <- "https://www.googleapis.com/upload/drive/v3/files"

#' Upload a file to Google Drive
#'
#' Uploads a file into a Google Drive folder. If the folder already has a file
#' with the same name, its contents are replaced, so links to it keep
#' working. Text and spreadsheet files can be converted to Google Docs and
#' Google Sheets.
#'
#' @param path Path to the local file.
#' @param folder_id The ID of the Drive folder to upload into: the last part
#'   of the folder's URL, after `/folders/`.
#' @param name The file's name in Drive. Defaults to the local file name.
#' @param convert Whether to convert the file to a Google format: `"auto"`
#'   converts `.txt` files to Google Docs and `.xlsx` and `.csv` files to
#'   Google Sheets; `"none"` uploads the file as it is.
#' @param share If `TRUE`, anyone with the link can view the file. Only
#'   applied when the file is first created.
#' @returns A list with the file's `id`, `name`, and `link`, invisibly.
#' @seealso [rbnb_auth()]; the token needs the `drive` scope.
#' @export
#' @examples
#' \dontrun{
#' schedule <- tempfile(fileext = ".txt")
#' write_schedule(cleaning_schedule(reservations, next_n_days(20)), schedule)
#' drive_upload(schedule, folder_id = "1AbC...", name = "Cleaning schedule")
#' }
drive_upload <- function(path, folder_id, name = basename(path),
                         convert = c("auto", "none"), share = FALSE) {
  convert <- rlang::arg_match(convert)
  if (!file.exists(path)) {
    cli::cli_abort("File {.file {path}} doesn't exist.")
  }
  media_type <- upload_media_type(path)
  google_type <- if (convert == "auto") google_mime_type(path) else NULL

  existing <- drive_find(name, folder_id)
  if (!is.null(existing)) {
    file <- google_request(paste0(drive_upload_api, "/", existing)) |>
      httr2::req_method("PATCH") |>
      httr2::req_url_query(
        uploadType = "media", supportsAllDrives = "true", fields = "id,name,webViewLink"
      ) |>
      httr2::req_body_file(path, type = media_type) |>
      httr2::req_perform() |>
      httr2::resp_body_json()
    cli::cli_inform("Replaced {.file {name}} in Drive.")
  } else {
    metadata <- list(name = name, parents = list(folder_id))
    if (!is.null(google_type)) metadata$mimeType <- google_type
    body <- multipart_related(metadata, path, media_type)
    file <- google_request(drive_upload_api) |>
      httr2::req_url_query(
        uploadType = "multipart", supportsAllDrives = "true", fields = "id,name,webViewLink"
      ) |>
      httr2::req_body_raw(body$body, type = body$type) |>
      httr2::req_perform() |>
      httr2::resp_body_json()
    cli::cli_inform("Uploaded {.file {name}} to Drive.")
    if (share) {
      google_request(paste0(drive_api, "/", file$id, "/permissions")) |>
        httr2::req_url_query(supportsAllDrives = "true") |>
        httr2::req_body_json(list(type = "anyone", role = "reader")) |>
        httr2::req_perform()
    }
  }
  invisible(list(id = file$id, name = file$name, link = file$webViewLink))
}

# Returns the ID of a file called `name` in the folder, or NULL.
drive_find <- function(name, folder_id) {
  quote <- function(x) gsub("'", "\\\\'", gsub("\\\\", "\\\\\\\\", x))
  query <- sprintf(
    "name = '%s' and '%s' in parents and trashed = false", quote(name), quote(folder_id)
  )
  resp <- google_request(drive_api) |>
    httr2::req_url_query(
      q = query, fields = "files(id,name)",
      supportsAllDrives = "true", includeItemsFromAllDrives = "true"
    ) |>
    httr2::req_perform() |>
    httr2::resp_body_json()
  files <- resp$files %||% list()
  if (length(files) == 0) NULL else files[[1]]$id
}

google_mime_type <- function(path) {
  switch(
    tolower(tools::file_ext(path)),
    txt = "application/vnd.google-apps.document",
    xlsx = ,
    csv = "application/vnd.google-apps.spreadsheet",
    NULL
  )
}

upload_media_type <- function(path) {
  switch(
    tolower(tools::file_ext(path)),
    txt = "text/plain",
    csv = "text/csv",
    xlsx = "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet",
    pdf = "application/pdf",
    json = "application/json",
    "application/octet-stream"
  )
}

# Builds a multipart/related body (JSON metadata + file) for Drive uploads.
multipart_related <- function(metadata, path, media_type) {
  boundary <- paste0("rbnb-", paste(sample(c(letters, 0:9), 24, replace = TRUE), collapse = ""))
  head <- paste0(
    "--", boundary, "\r\n",
    "Content-Type: application/json; charset=UTF-8\r\n\r\n",
    jsonlite::toJSON(metadata, auto_unbox = TRUE), "\r\n",
    "--", boundary, "\r\n",
    "Content-Type: ", media_type, "\r\n\r\n"
  )
  tail <- paste0("\r\n--", boundary, "--\r\n")
  list(
    body = c(charToRaw(enc2utf8(head)), readBin(path, "raw", file.size(path)), charToRaw(tail)),
    type = paste0("multipart/related; boundary=", boundary)
  )
}
