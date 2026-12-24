#' Normalize transcriptions
#'
#' Normalizes the contents of transcriptions in a corpus object using a normalization matrix.
#' Function returns a corpus object with normalized transcription.
#'
#' If the normalization matrix is missing or empty (0 rows), a warning is issued
#' and the corpus object is returned unchanged.
#'
#' @param x Corpus object.
#' @param transcriptNames Vector of character strings; Names of the transcripts for which you want to search media files; leave empty if you want to search media for all transcripts in the corpus object.
#' @param forceUpdate Logical; If \code{TRUE} transcripts will be normalized in any case, if \code{FALSE} transcripts will be only normalized if there was a modification to the transcript since the last normalization.
#'
#' @return Corpus object with the normalized transcriptions; assign it, the object passed as \code{x} is not changed.
#'
#' @export
#'
#' @examples
#' library(act)
#'
#' examplecorpus <- act::transcripts_update_normalization(x=examplecorpus)
#'
transcripts_update_normalization <- function(x,
											 transcriptNames           = NULL,
											 forceUpdate               = FALSE){
	#=== check data
	.assert_corpus(x, missing = missing(x))
	if (is.null(x@transcripts))     {
		cli::cli_warn("No transcripts found in corpus object x.")
		return(x)
	}
	if (length(x@transcripts)==0) 	{
		cli::cli_warn("No transcripts found in corpus object x.")
		return(x)
	}

	#=== matrix check: missing or empty -> warn, continue without matrix rows
	# The layout marker characters are stripped option-based further below,
	# so normalization must run even when the matrix is unusable.
	if (is.null(x@normalization.matrix) ||
		!is.data.frame(x@normalization.matrix) ||
		nrow(x@normalization.matrix) == 0) {
		cli::cli_warn(paste0(
			"Normalization matrix is missing or empty; normalizing without matrix rows ",
			"(lowercase, layout marker stripping, trim only). ",
			"Set it via 'x@normalization.matrix <- act::matrix_load(path=...)'."))
		act_replacementMatrix <- data.frame(search = character(0),
											replace = character(0),
											stringsAsFactors = FALSE)
	} else {
		act_replacementMatrix <- x@normalization.matrix
	}

	#=== check matrix
	if ("search" %in% colnames(act_replacementMatrix)==FALSE) {	cli::cli_abort("Column {.arg search} is missing in normalization matrix. The matrix needs to contain colums {.arg search} and {.arg replace}")}
	if ("replace" %in% colnames(act_replacementMatrix)==FALSE){	cli::cli_abort("Column {.arg replace} is missing in normalization matrix. The matrix needs to contain colums {.arg search} and {.arg replace}")	}
	#replace NA by empty strings
	act_replacementMatrix$replace[is.na(act_replacementMatrix$replace)] <- ""

	#=== create named vector for replacement
	mymatrix 		<- as.character(act_replacementMatrix$replace)
	names(mymatrix) <- act_replacementMatrix$search
	matrix_signature <- digest::digest(list(unname(mymatrix), names(mymatrix),
		getOption("act.layout.linebreak.char", "\u23ce"),
		getOption("act.layout.keeptogether.char", "\u203f"),
		getOption("act.layout.rectangle.char", "\u25ad"),
		getOption("act.layout.numberstart.char", "\u2460"),
		getOption("act.layout.table.char", "\u25a6")), algo = "xxhash64")

	#=== check if the matrix works
	if (length(mymatrix) > 0) {
		out <- tryCatch(
			{
				#This is the 'try' part
				stringr::str_replace_all("test string", mymatrix)
			},
			error=function(cond) {
				#this is the error part
				NULL
			}
		)
		if (is.null(out)) 					{	cli::cli_abort("Normalization matrix seems to be containing invalid regular expressions.")		}
	}

	#=== if no filter is set, process all transcripts
	if (is.null(transcriptNames)) {transcriptNames <- names(x@transcripts)}

	#=== compute current signature per transcript and decide which need update
	# Sort ann by startsec + tierName before hashing so the signature is
	# independent of the annotation row order (otherwise sorting that happens
	# inside transcripts_update_fulltexts() would invalidate signatures
	# between sessions).
	current_sigs <- vapply(transcriptNames, function(i) {
		ann <- x@transcripts[[i]]@annotations
		if (is.null(ann) || nrow(ann) == 0) {
			content <- character(0)
		} else {
			content <- as.character(ann$content)[order(ann$startsec, ann$tierName)]
		}
		digest::digest(list(content, matrix_signature), algo = "xxhash64")
	}, character(1))

	needs_update <- vapply(seq_along(transcriptNames), function(k) {
		if (forceUpdate) return(TRUE)
		tr <- x@transcripts[[transcriptNames[k]]]
		stored_sig <- tr@normalization.signature
		if (length(stored_sig) == 0) return(TRUE)
		stored_sig != current_sigs[k]
	}, logical(1))
	transcriptNames.update <- transcriptNames[needs_update]
	current_sigs.update    <- current_sigs[needs_update]

	if (length(transcriptNames.update) == 0) {
		return(x)
	}

	helper_progress_set("Updating normalization", length(transcriptNames.update))
	chunk_starts <- seq(1L, length(transcriptNames.update), by = 50L)
	for (chunk_start in chunk_starts) {
		chunk_idx <- chunk_start:min(chunk_start + 49L, length(transcriptNames.update))

		#=== collect all content vectors across transcripts into one big vector
		contents.list <- lapply(transcriptNames.update[chunk_idx], function(i) {
			ann <- x@transcripts[[i]]@annotations
			if (is.null(ann) || nrow(ann) == 0) return(character(0))
			as.character(ann$content)
		})
		n_per <- lengths(contents.list)

		all.content <- unlist(contents.list, use.names = FALSE)
		if (is.null(all.content)) all.content <- character(0)

		#=== single vectorized normalization pass per chunk
		# Regex patterns are compiled once per chunk instead of once per transcript.
		if (length(all.content) > 0) {
			all.norm <- stringr::str_to_lower(all.content)
			# The layout marker characters (options act.layout.linebreak.char,
			# act.layout.keeptogether.char, act.layout.numberstart.char, act.layout.table.char and
			# act.layout.rectangle.char with its number) are ALWAYS stripped, before and independent of the
			# user matrix: search must find the words even when a matrix does
			# not know the markers.
			linebreak_char <- getOption("act.layout.linebreak.char", "\u23ce")
			keep_char <- getOption("act.layout.keeptogether.char", "\u203f")
			if (nzchar(linebreak_char)) {
				all.norm <- stringr::str_replace_all(all.norm,
					stringr::fixed(linebreak_char), "")
			}
			if (nzchar(keep_char)) {
				all.norm <- stringr::str_replace_all(all.norm,
					stringr::fixed(keep_char), "")
			}
			numberstart_char <- getOption("act.layout.numberstart.char", "\u2460")
			if (nzchar(numberstart_char)) {
				all.norm <- stringr::str_replace_all(all.norm,
					stringr::fixed(numberstart_char), "")
			}
			table_char <- getOption("act.layout.table.char", "\u25a6")
			if (nzchar(table_char)) {
				all.norm <- stringr::str_replace_all(all.norm,
					stringr::fixed(table_char), "")
			}
			rectangle_char <- getOption("act.layout.rectangle.char", "\u25ad")
			if (nzchar(rectangle_char)) {
				all.norm <- stringr::str_replace_all(all.norm,
					paste0("\\Q", rectangle_char, "\\E[0-9]*"), "")
			}
			if (length(mymatrix) > 0) {
				all.norm <- stringr::str_replace_all(all.norm, mymatrix)
			}
			all.norm <- stringr::str_trim(all.norm, side = "both")
		} else {
			all.norm <- character(0)
		}

		#=== split normalized vector back into per-transcript slices
		ends   <- cumsum(n_per)
		starts <- c(1L, utils::head(ends, -1) + 1L)

		for (k in seq_along(chunk_idx)) {
			helper_progress_tick()
			i <- transcriptNames.update[chunk_idx[k]]
			if (n_per[k] > 0) {
				x@transcripts[[i]]@annotations$content.norm <- all.norm[starts[k]:ends[k]]
			}
			x@transcripts[[i]]@normalization.signature <- current_sigs.update[chunk_idx[k]]
		}
	}

	return(x)
}
