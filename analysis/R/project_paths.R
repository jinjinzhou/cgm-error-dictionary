# Portable path recording for generated configuration and stored state.
#
# Nothing the framework writes should depend on where the project folder
# happens to live: the same files are read after the folder is renamed,
# copied to another computer, or shared with a collaborator. Paths are
# therefore recorded relative to an anchor directory (the file that carries
# them, or the project folder for human-facing records) and resolved back
# against that anchor when they are read. A path outside the anchor's tree
# keeps its absolute form, which stays correct on the computer that wrote it.

if (!exists("is_absolute_path", mode = "function")) {
  # Same semantics as is_absolute_path() in R/cgm_workflow.R; the
  # drive-letter alternative keeps Windows absolute paths absolute.
  is_absolute_path <- function(path) {
    grepl("^/", path) || grepl("^[A-Za-z]:[/\\\\]", path)
  }
}

# Path components with separators normalized, "." dropped, and ".." resolved
# lexically, so an unresolved answer such as
# intakes/cohort_01/../../results/cohort_01 compares equal to
# results/cohort_01. Lexical resolution is deliberate: recorded paths are
# often written before the directory they name exists.
path_components <- function(path) {
  parts <- strsplit(gsub("\\\\", "/", path), "/", fixed = TRUE)[[1]]
  components <- character()
  for (part in parts) {
    if (!nzchar(part) || identical(part, ".")) next
    if (identical(part, "..") && length(components) &&
        !identical(components[[length(components)]], "..")) {
      components <- components[-length(components)]
      next
    }
    components <- c(components, part)
  }
  components
}

# Express an absolute path relative to an absolute anchor directory. Returns
# the path unchanged when the two do not share a root (different Windows
# drives, for example) and "." when they are the same directory.
relative_recorded_path <- function(path, anchor_directory) {
  if (is.null(path) || length(path) != 1L || is.na(path) || !nzchar(path)) {
    return(path)
  }
  path_parts <- path_components(path)
  anchor_parts <- path_components(anchor_directory)
  if (!length(path_parts) || !length(anchor_parts) ||
      !identical(tolower(path_parts[[1]]), tolower(anchor_parts[[1]]))) {
    return(path)
  }
  shared <- 0L
  while (shared < min(length(path_parts), length(anchor_parts)) &&
         identical(path_parts[[shared + 1L]], anchor_parts[[shared + 1L]])) {
    shared <- shared + 1L
  }
  upward <- rep("..", length(anchor_parts) - shared)
  downward <- path_parts[seq_len(length(path_parts) - shared) + shared]
  if (!length(upward) && !length(downward)) return(".")
  paste(c(upward, downward), collapse = "/")
}

# Record a path for a human to read: relative to the project folder when it
# lives inside it, absolute otherwise. Records that would have to climb out
# of the project folder stay absolute rather than becoming a chain of "..".
project_relative_path <- function(path, project_root) {
  if (is.null(path) || length(path) != 1L || is.na(path) || !nzchar(path)) {
    return(path)
  }
  relative <- relative_recorded_path(path, project_root)
  if (identical(relative, path) || grepl("^\\.\\.(/|$)", relative)) {
    return(path)
  }
  relative
}

# Read a recorded path back: absolute paths are returned as they are, and
# relative ones are resolved against the anchor they were recorded against.
resolve_recorded_path <- function(path, anchor_directory) {
  if (is.null(path) || length(path) != 1L || is.na(path) || !nzchar(path)) {
    return(path)
  }
  if (is_absolute_path(path)) return(path)
  file.path(anchor_directory, path)
}
