# Detect current operating system
#
.detect_os <- function(){
	sysinf <- Sys.info()
	if (!is.null(sysinf)){
		os <- sysinf['sysname']
		if (os == 'Darwin')
			os <- "macos"
	} else { ## mystery machine
		os <- .Platform$OS.type
		if (grepl("^darwin", R.version$os))
			os <- "macos"
		if (grepl("linux-gnu", R.version$os))
			os <- "linux"
	}
	tolower(os)
}



# Assert that `x` is an act corpus object.
#
# Aborts with a standardized cli message otherwise. Pass missing = missing(x)
# from the calling function so the dedicated "is missing" message is shown
# without forcing the (possibly missing) argument.
#
.assert_corpus <- function(x, arg = "x", missing = FALSE) {
	if (missing) cli::cli_abort("Corpus object in parameter {.arg {arg}} is missing.")
	if (!methods::is(x, "corpus")) cli::cli_abort("Parameter {.arg {arg}} needs to be a {.cls corpus} object.")
	invisible(TRUE)
}


# Assert that `t` is an act transcript object.
#
.assert_transcript <- function(t, arg = "t", missing = FALSE) {
	if (missing) cli::cli_abort("Transcript object in parameter {.arg {arg}} is missing.")
	if (!methods::is(t, "transcript")) cli::cli_abort("Parameter {.arg {arg}} needs to be a {.cls transcript} object.")
	invisible(TRUE)
}


# Assert that `s` is an act search object.
#
.assert_search <- function(s, arg = "s", missing = FALSE) {
	if (missing) cli::cli_abort("Search object in parameter {.arg {arg}} is missing.")
	if (!methods::is(s, "search")) cli::cli_abort("Parameter {.arg {arg}} needs to be a {.cls search} object.")
	invisible(TRUE)
}


# Make names for search results
#
# @param search.results Data frame; data frame containing search results.
# @param resultidPrefix Character string; prefix for the name of the consecutively numbered search results.
# @param resultidStart Integer; start number of results
# @return Vector of character strings; names created for the search results.
# @export
#
# @examples
# library(act)

# # Search
# myRegEx <- "yo"
# searchresults <- act::search_corpus(examplecorpus, pattern=myRegEx, concordanceMake=FALSE)
#
# # Make custom names
# mynames <- act::search_names(searchresults, resultidPrefix="yo")
#
# # Replace old names in search by new names
# searchresults$resultID <- mynames
# @keywords internal
.make_names_for_search <- function(search.results,
									  resultidPrefix = "result",
									  resultidStart  = 1) {

	myFormat <- paste(resultidPrefix, "%0", nchar(toString(nrow(search.results)-1+resultidStart)), "d", sep="")
	myNames <- sprintf(myFormat, resultidStart:(nrow(search.results)+resultidStart-1))
	return (myNames)
}



# Gets the path of a .TextGrid for a transcript
#
# Returns either the path to the original .TextGrid file or to a temporary TextGrid created on the fly.
#
# @param t transcript object; transcript for which you want to get the TextGrid
#
# @return Character string; path to TextGrid file.
#
#@keywords internal#
#
# @examples
# print("")

.validate_resource <- function(loaded_path, package_path, encoding = "UTF-8") {
	if (!file.exists(package_path)) return(TRUE)
	if (!file.exists(loaded_path)) return(TRUE)

	# read like matrix_load() reads the matrix: without quote / fileEncoding a search pattern with # or an
	# apostrophe cut the header line short here
	helper_read_cols <- function(path) {
		ext <- tolower(tools::file_ext(path))
		if (ext == "xlsx") {
			wb <- openxlsx2::wb_load(path)
			sheets <- wb$sheet_names
			result <- list()
			for (s in sheets) {
				result[[s]] <- colnames(openxlsx2::read_xlsx(path, sheet = s))
			}
			return(result)
		} else if (ext == "csv") {
			cols <- colnames(utils::read.table(path, header = TRUE, sep = ";", nrows = 1, quote = "\"", comment.char = "", fileEncoding = encoding, encoding = encoding))
			return(list("Sheet1" = cols))
		}
		return(NULL)
	}

	pkg_cols <- tryCatch(helper_read_cols(package_path), error = function(e) NULL)
	if (is.null(pkg_cols)) return(TRUE)
	loaded_cols <- tryCatch(helper_read_cols(loaded_path), error = function(e) e)
	if (inherits(loaded_cols, "error")) {
		cli::cli_alert_warning("Resource validation failed: {.path {loaded_path}} could not be read ({conditionMessage(loaded_cols)})")
		cli::cli_alert_info("  Falling back to package version.")
		return(FALSE)
	}
	if (is.null(loaded_cols)) return(TRUE)

	issues <- character()
	for (s in names(pkg_cols)) {
		# a table of one sheet (the csv of the package) is compared with the first sheet, the one matrix_load() reads
		matching_sheet <- if (s %in% names(loaded_cols)) s else if (length(loaded_cols) == 1 || length(pkg_cols) == 1) names(loaded_cols)[1] else NULL
		if (is.null(matching_sheet)) {
			issues <- c(issues, paste0('Sheet "', s, '": missing entirely'))
			next
		}
		missing <- setdiff(pkg_cols[[s]], loaded_cols[[matching_sheet]])
		if (length(missing) > 0) {
			issues <- c(issues, paste0('Sheet "', s, '": missing column(s): ', paste(missing, collapse = ", ")))
		}
	}

	if (length(issues) > 0) {
		cli::cli_alert_warning("Resource validation failed: {.path {loaded_path}}")
		for (issue in issues) {
			cli::cli_text("  {issue}")
		}
		cli::cli_alert_info("  Falling back to package version.")
		return(FALSE)
	}
	return(TRUE)
}

.strip_invalid_xml_chars <- function(x) {
	gsub("[\x01-\x08\x0b\x0c\x0e-\x1f\x7f]", "", x)
}

# "&amp;lt;" in a file is the text "&lt;": the ampersand is decoded last
# (textutils::HTMLdecode() alone decodes it first and then the rest again,
# so a typed "&amp;" came back as "&")
.xml_decode <- function(x) {
	if (length(x) == 0L) {
		return(x)
	}
	mark <- "\x01amp\x01"
	x <- gsub("&amp;", mark, x, fixed = TRUE)
	x <- textutils::HTMLdecode(x)
	gsub(mark, "&", x, fixed = TRUE)
}

# text and attribute values of an XML file: a control character (pasted from a
# text program) or U+FFFE / U+FFFF makes the file no XML, ELAN refuses it
.xml_escape <- function(x) {
	x <- stringr::str_replace_all(.strip_invalid_xml_chars(x), "[\\uFFFE\\uFFFF]", "")
	x <- gsub("&",  "&amp;",  x, fixed = TRUE)
	x <- gsub("<",  "&lt;",   x, fixed = TRUE)
	x <- gsub(">",  "&gt;",   x, fixed = TRUE)
	x <- gsub("\"", "&quot;", x, fixed = TRUE)
	x
}

.replace_newlines <- function(x, replacement = getOption("act.import.replaceNewlinesWith", default = " ")) {
	if (length(x) == 0L) {
		return(x)
	}
	if (is.null(replacement) || length(replacement) == 0L || is.na(replacement[1])) {
		return(x)
	}
	has_newline <- stringr::str_detect(x, "[\r\n]")
	has_newline[is.na(has_newline)] <- FALSE
	if (!any(has_newline)) {
		return(x)
	}
	x[has_newline] <- stringr::str_replace_all(x[has_newline], "[ \t]*[\r\n]+[ \t]*", replacement[1])
	whitespace_only <- has_newline & stringr::str_detect(x, "^\\s*$")
	whitespace_only[is.na(whitespace_only)] <- FALSE
	x[whitespace_only] <- ""
	x
}

.is_empty_content <- function(content) {
	!is.na(content) & !nzchar(stringr::str_trim(content))
}
