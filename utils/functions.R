library(jsonlite)
library(tools)

metadata_file <- "utils/metadata.json"
alphabet <- "0123456789abcdefghijklmnopqrstuvwxyz"

read_metadata <- function() {
  return(jsonlite::fromJSON(metadata_file))
}

write_metadata <- function(metadata) {
  write(jsonlite::toJSON(metadata, pretty=TRUE, auto_unbox=TRUE), file=metadata_file)
}

get_id <- function(length=8) {
  return(paste0(sample(strsplit(alphabet, "")[[1]], 8, replace=TRUE), collapse=""))
}

get_mapped_name <- function(name) {
  metadata <- read_metadata()
  if (name %in% names(metadata[["file_mapping"]]) ) {
    return(metadata[["file_mapping"]][[name]][["mapped_name"]])
  }
  metadata[["file_mapping"]][[name]] <- list()
  mapped_name <- paste(get_id(), ".", file_ext(name), sep="")
  metadata[["file_mapping"]][[name]][["mapped_name"]] <- mapped_name
  write_metadata(metadata)
  return(mapped_name)
}

get_resource_url <- function(name) {
  metadata <- read_metadata()
  if ("resource_url" %in% names(metadata[["file_mapping"]][[name]]) ) {
    return(metadata[["file_mapping"]][[name]][["resource_url"]])
  }
  return("https://www.example.com/resource")
}

