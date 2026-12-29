# Style profiles: one JSON file holds the whole output format of a print
# transcript (line structure, acronyms, tier styles, character styles, Word
# appearance). A profile is read, checked and turned into a resolved layout
# (a plain list, see .style_layout) that carries the profile as attribute
# "style"; the alignment engine and the exports read the extra values from there.

.STYLE_ROLES <- c("normal", "default", "header.preface", "header.title",
                  "header.subtitle", "header.info", "space")
.STYLE_ROLES_OBLIGATORY <- c("default", "header.preface", "header.title",
                             "header.subtitle", "header.info")
.STYLE_INDENTS <- c("none", "content", "text", "align")
.STYLE_CASES <- c("", "lower", "upper", "capitalize")
.STYLE_APPEARANCE <- c("font", "size", "color", "background", "italic", "bold")

# The subtitles of a video: the block "video" of the default style holds the
# look of every subtitle row (text and box), the block "video" of a tier style
# changes single values for the tiers it matches. "size" of the default is a
# percentage of the video height, "size" of a tier style a percentage of that.
.STYLE_VIDEO_EFFECTS <- c("none", "outline", "shadow", "glow")
.STYLE_VIDEO_OVERFLOW <- c("wrap", "shrink", "cut", "end")
.STYLE_VIDEO_DEFAULT <- list(
	font = "Courier New", size = 6, color = "#FFFFFF", effect = "none",
	effect.color = "#000000", effect.width = 2,
	box = list(background = "#000000", opacity = 0.72, padding = 0.3,
	           overflow = "wrap", lines = 2))

# What the indent "text" skips at the start of the verbal line: latching,
# overlap bracket, comment opener, breathing, pauses. The multimodal symbols
# are added from the anchor characters at render time.
.STYLE_INDENT_TEXT_SKIP <- c("=", "\\[", "<<[^>]*>\\s*", "\u00b0h+\\s*", "h+\u00b0\\s*",
                             "\\([0-9.\\-]*\\)\\s*")

# ===== EXPORTED =====

#' Helper: Read a style profile
#'
#' A style profile is a .json file that holds the whole format of a print
#' transcript: line structure, acronyms, tier styles, character styles and
#' the appearance in Word. A profile can build on another profile
#' (\code{extends}) and then only states what differs.
#'
#' @param style Character string or list; the name of a profile (a file \code{<name>.json} in one of the profile folders), the path of a profile file, or a profile given as list.
#'
#' @details The profile folders are the folders named in the option \code{act.style.folders} and the folder \code{extdata/styles} of the package. The profile is checked; all problems found are reported together.
#'
#' @return The profile as list of class \code{act_style}, with all values filled in.
#'
#' @export
helper_style_read <- function(style) {
	.style_read(style)
}

#' Helper: Style profiles that can be found
#'
#' @return Named vector of character strings; paths of the profile files, named by the profile names.
#'
#' @export
helper_style_list <- function() {
	.style_list()
}

#' Helper: Acronyms of tiers by a style profile
#'
#' Builds the acronym of each tier name the way the print transcript does:
#' case, search and replace, extract, width, ending - with the values of the
#' tier style, and where it leaves one open, those of the profile.
#'
#' @param style Style profile; see \code{helper_style_read}.
#' @param tierNames Vector of character strings; tier names.
#' @param ending Logical; if \code{TRUE} the ending of the acronym is added.
#'
#' @return Vector of character strings; one acronym per tier name.
#'
#' @export
helper_style_acronym <- function(style, tierNames, ending = TRUE) {
	profile <- .style_read(style)
	vapply(as.character(tierNames), function(tier_name) {
		.style_acronym(profile, tier_name, ending = ending)
	}, character(1), USE.NAMES = FALSE)
}

#' Helper: Word file of a style profile
#'
#' Writes an empty Word file that carries the styles of a style profile:
#' the file the profile names (or \code{templatePath}, or the template of the
#' package) with the paragraph and character styles of the profile written
#' into it. Use it as a template of your own, or to merge transcripts into.
#'
#' @param style Style profile; see \code{helper_style_read}.
#' @param pathOutput Character string; path of the .docx file to write.
#' @param templatePath Character string; path of the Word file to start from. \code{NULL} takes the file named in the profile.
#' @param symbolChars Vector of character strings; the multimodal symbols, needed only to return the character rules.
#'
#' @return Invisibly a list with the path and the names of the styles that were created (not in the Word file before).
#'
#' @export
helper_style_docx <- function(style, pathOutput, templatePath = NULL, symbolChars = character(0)) {
	profile <- .style_read(style)
	l <- .style_layout(profile, templatePath = templatePath)
	template <- .layout_docx_templates_resolve(l)[1]
	doc <- officer::read_docx(path = template)
	written <- .docx_profile_styles(doc, profile, symbolChars)
	print(written$doc, target = pathOutput)
	invisible(list(path = pathOutput, created = written$created))
}

#' Helper: Styles of a style profile with their appearance
#'
#' Lists the styles of a profile with the appearance that finally holds for
#' each: its own values, and for a value it does not set the one of the style
#' it builds on (transcript lines on the default style, the default and the
#' header styles on Normal). Character styles only have their own values.
#'
#' @param style Style profile; see \code{helper_style_read}.
#'
#' @return Data.frame with one row per style: \code{name}, \code{type}, \code{role}, \code{active}, \code{word}, \code{pattern}, \code{applies}, for character styles \code{list}, \code{lines} (the names of the tier styles it is limited to, joined by \code{"|"}; empty = every line) and \code{small.caps}, and \code{font}, \code{size}, \code{color}, \code{background}, \code{italic}, \code{bold} (\code{NA} where nothing is set).
#'
#' @export
helper_style_appearance <- function(style) {
	profile <- .style_read(style)
	rows <- lapply(profile$styles, function(s) {
		a <- .style_appearance(profile, s)
		data.frame(
			name = s$name, type = s$type, role = s$role, active = isTRUE(s$active), word = s$word,
			pattern = .style_chr(s$pattern), tiers = .style_chr(s$tiers), applies = .style_chr(s$applies), from.layer = isTRUE(s$from.layer),
			list = .style_chr(s$list), lines = paste(s$lines, collapse = "|"),
			small.caps = if (is.null(s$small.caps)) NA else isTRUE(s$small.caps),
			font = .style_chr(a$font, NA_character_),
			size = .style_num(a$size, NA_real_),
			color = .style_chr(a$color, NA_character_),
			background = .style_chr(a$background, NA_character_),
			italic = if (is.null(a$italic)) NA else isTRUE(a$italic),
			bold = if (is.null(a$bold)) NA else isTRUE(a$bold),
			stringsAsFactors = FALSE)
	})
	do.call(rbind, rows)
}

#' Helper: Look of the subtitle rows by a style profile
#'
#' The subtitles of a video show the annotations of tiers as rows; the
#' profile holds their look in the block \code{video} of the default style
#' (text and box) and in the block \code{video} of each tier style (the
#' values it changes for its tiers). This helper resolves the look the way
#' the print transcript resolves the appearance: the tier style of a tier,
#' and for every value it leaves open the default.
#'
#' @param style Style profile; see \code{helper_style_read}.
#' @param tierNames Vector of character strings; tier names.
#'
#' @return List with \code{text} (font, size in percent of the video height, color, effect, effect.color, effect.width), \code{box} (background, opacity, padding in font sizes, overflow, lines) and \code{rows}: one entry per tier name with \code{style} (name of the tier style), \code{row} (a subtitle row by default), \code{size} (percent of the text size), \code{color}, \code{effect}, \code{effect.color}, \code{effect.width}, \code{lines}, \code{bold}, \code{italic} and \code{acronym} (the row carries the acronym of the speaker).
#'
#' @export
helper_style_video <- function(style, tierNames) {
	profile <- .style_read(style)
	d <- .style_by_role(profile, "default")$video
	rows <- lapply(as.character(tierNames), function(tier_name) .style_video_row(profile, tier_name))
	names(rows) <- as.character(tierNames)
	list(text = d[setdiff(names(d), "box")], box = d$box, rows = rows)
}

# ===== READ =====

# style: a profile name (file <name>.json in one of the folders), a path to
# a JSON file, or an already parsed list. Returns the resolved profile.
.style_read <- function(style, folders = .style_folders()) {
	if (inherits(style, "act_style")) return(style)
	raw <- .style_read_raw(style, folders)
	chain <- character(0)
	parents <- list()
	current <- raw
	while (nzchar(.style_chr(current[["extends"]]))) {
		parent_name <- .style_chr(current[["extends"]])
		if (parent_name %in% chain) {
			cli::cli_abort("Style profiles build on each other in a circle: {.val {c(chain, parent_name)}}")
		}
		chain <- c(chain, parent_name)
		current <- .style_read_raw(parent_name, folders)
		parents[[length(parents) + 1]] <- current
	}
	profile <- .style_defaults()
	for (parent in rev(parents)) profile <- .style_merge(profile, parent)
	profile <- .style_merge(profile, raw)
	profile$extends <- if (length(chain) > 0) chain[1] else NULL
	profile$id <- attr(raw, "id")
	profile$path <- attr(raw, "path")
	own_label <- .style_chr(raw[["label"]])
	profile$label <- if (nzchar(own_label)) own_label else if (is.null(profile$id)) "style" else profile$id
	profile <- .style_normalize(profile)
	profile$file.override <- .style_file_override(c(rev(parents), list(raw)))
	problems <- .style_problems(profile)
	if (length(problems) > 0) {
		# the problems quote patterns of the user: braces must not be read as cli markup
		problems <- stringr::str_replace_all(problems, "([{}])", "\\1\\1")
		cli::cli_abort(c("The style profile {.val {profile$label}} is not valid.",
		                 stats::setNames(problems, rep("x", length(problems)))))
	}
	class(profile) <- "act_style"
	profile
}

# Look "file" holds for the profile that states it. Profiles that build on
# it and state appearance values of a style want exactly these values, also
# where the Word file has the style: style name -> keys.
.style_file_override <- function(links) {
	declared <- which(vapply(links, function(x) !is.null(x[["word"]][["look"]]), logical(1)))
	if (length(declared) == 0) return(list())
	last <- max(declared)
	if (!identical(.style_chr(links[[last]][["word"]][["look"]]), "file")) return(list())
	out <- list()
	for (link in links[seq_along(links) > last]) {
		for (style in link[["styles"]]) {
			name <- .style_chr(style$name)
			keys <- intersect(names(style), .STYLE_APPEARANCE)
			if (nzchar(name) && length(keys) > 0) out[[name]] <- union(out[[name]], keys)
		}
	}
	out
}

.style_folders <- function() {
	extra <- getOption("act.style.folders", NULL)
	extra <- as.character(extra[!is.na(extra) & nzchar(extra)])
	c(extra, system.file("extdata", "styles", package = "act"))
}

# Names of the profiles found in the folders (first folder wins on a tie).
.style_list <- function(folders = .style_folders()) {
	out <- character(0)
	for (folder in folders) {
		if (!dir.exists(folder)) next
		files <- list.files(folder, pattern = "[.]json$", full.names = TRUE)
		ids <- tools::file_path_sans_ext(basename(files))
		new <- !ids %in% names(out)
		out <- c(out, stats::setNames(files[new], ids[new]))
	}
	out
}

.style_read_raw <- function(style, folders) {
	if (is.list(style)) {
		raw <- style
		.style_check_shape(raw)
		attr(raw, "id") <- NULL
		return(raw)
	}
	if (!is.character(style) || length(style) != 1 || is.na(style) || !nzchar(style)) {
		cli::cli_abort("{.arg style} must be the name of a style profile, the path of a profile file or a list.")
	}
	path <- NULL
	if (file.exists(style) && !dir.exists(style)) {
		path <- style
	} else {
		known <- .style_list(folders)
		if (style %in% names(known)) path <- known[[style]]
	}
	if (is.null(path)) {
		known <- names(.style_list(folders))
		cli::cli_abort(c("Style profile {.val {style}} not found.",
		                 "i" = "Known profiles: {.val {known}}"))
	}
	raw <- tryCatch(jsonlite::fromJSON(path, simplifyVector = FALSE),
	                error = function(e) e)
	if (inherits(raw, "error")) {
		detail <- conditionMessage(raw)
		cli::cli_abort(c("The style profile file cannot be read: {.path {path}}",
		                 "x" = "{detail}"))
	}
	if (!is.list(raw) || is.null(names(raw))) {
		cli::cli_abort("The style profile file does not hold a profile: {.path {path}}")
	}
	# a profile may come wrapped: {"label": ..., "params": {the profile}}
	if (is.list(raw[["params"]])) {
		label <- .style_chr(raw[["label"]])
		raw <- raw[["params"]]
		if (!nzchar(.style_chr(raw[["label"]])) && nzchar(label)) raw[["label"]] <- label
	}
	.style_check_shape(raw, path)
	attr(raw, "id") <- tools::file_path_sans_ext(basename(path))
	attr(raw, "path") <- path
	raw
}

# styles must be a list of styles and the groups must be groups: everything
# after this relies on it.
.style_check_shape <- function(raw, where = "the profile") {
	styles <- raw[["styles"]]
	if (!is.null(styles) && (!is.list(styles) || !is.null(names(styles)) || !all(vapply(styles, is.list, logical(1))))) {
		cli::cli_abort("{.field styles} must be a list of styles in {where}.")
	}
	for (group in c("acronym", "word", "functions", "advanced")) {
		if (!is.null(raw[[group]]) && !is.list(raw[[group]])) {
			cli::cli_abort("{.field {group}} must be a group of settings in {where}.")
		}
	}
	for (style in styles) {
		if (!is.null(style[["acronym"]]) && !is.list(style[["acronym"]])) {
			cli::cli_abort("{.field acronym} of a style must be a group of settings in {where}.")
		}
		if (!is.null(style[["video"]]) && !is.list(style[["video"]])) {
			cli::cli_abort("{.field video} of a style must be a group of settings in {where}.")
		}
		if (!is.null(style[["video"]][["box"]]) && !is.list(style[["video"]][["box"]])) {
			cli::cli_abort("{.field box} of the video settings of a style must be a group of settings in {where}.")
		}
	}
	invisible(TRUE)
}

# The values a profile has when it says nothing: the standard layout of act.
.style_defaults <- function() {
	list(
		label = "",
		mode = "gat",
		header = TRUE,
		width = 65,
		width.limit = TRUE,
		space.lines = TRUE,
		line.numbers = TRUE,
		time.format = "",
		acronym = list(show = TRUE, suppress.repeated = TRUE, case = "",
		               search = "", replace = "", extract = "", width = 3,
		               ending = ":  "),
		word = list(file = "", look = "file"),
		functions = list(tiers.exclude = "", tiers.keep = "", arrow = TRUE,
		                 arrow.shape = "->"),
		advanced = list(spaces.before = 3, brackets.align = TRUE,
		                symbol.merge = TRUE, tolerance.point = 0.2,
		                tolerance.gesture = 0.5, fill = "-", block.height = 2,
		                min.description = 10, max.span.blocks = 3,
		                fig.replace = TRUE, layer.rows = "person",
		                span.reference = TRUE, figure.caption = "",
		                fig.zero = "name", hide.symbols.hidden.tiers = FALSE,
		                mark.symbols.without.partner = TRUE),
		styles = list()
	)
}

# child over parent: single values replace, the named groups are merged key
# by key, styles are merged by their name; new styles of the child stand
# after the styles of the parent (the lower style wins, and the child is the
# more special one), unless the child gives the order itself.
.style_merge <- function(parent, child) {
	out <- parent
	groups <- c("acronym", "word", "functions", "advanced")
	for (key in setdiff(names(child), c("styles", "styles.order", "styles.remove", groups))) {
		out[[key]] <- child[[key]]
	}
	for (group in groups) {
		if (is.list(child[[group]])) {
			for (key in names(child[[group]])) out[[group]][[key]] <- child[[group]][[key]]
		}
	}
	parent_styles <- out$styles
	parent_names <- vapply(parent_styles, function(s) .style_chr(s$name), character(1))
	new_styles <- list()
	# [[ ]]: with $ a profile without styles would hand over its styles.remove
	for (style in child[["styles"]]) {
		name <- .style_chr(style$name)
		hit <- match(name, parent_names)
		if (is.na(hit) || !nzchar(name)) {
			new_styles[[length(new_styles) + 1]] <- style
		} else {
			merged <- parent_styles[[hit]]
			for (key in setdiff(names(style), c("acronym", "video"))) merged[key] <- list(style[[key]])
			# a child that gives its own pattern means it: the tier type it inherits no longer applies
			if ("pattern" %in% names(style) && !"tiers" %in% names(style)) merged["tiers"] <- list(NULL)
			if (is.list(style$acronym)) {
				if (!is.list(merged$acronym)) merged$acronym <- list()
				for (key in names(style$acronym)) merged$acronym[key] <- list(style$acronym[[key]])
			}
			if (is.list(style$video)) {
				if (!is.list(merged$video)) merged$video <- list()
				for (key in setdiff(names(style$video), "box")) merged$video[key] <- list(style$video[[key]])
				if (is.list(style$video$box)) {
					if (!is.list(merged$video$box)) merged$video$box <- list()
					for (key in names(style$video$box)) merged$video$box[key] <- list(style$video$box[[key]])
				}
			}
			parent_styles[[hit]] <- merged
		}
	}
	remove <- unlist(child[["styles.remove"]])
	if (length(remove) > 0) {
		parent_styles <- parent_styles[!parent_names %in% remove]
	}
	styles <- c(parent_styles, new_styles)
	order_wanted <- unlist(child[["styles.order"]])
	if (length(order_wanted) > 0) {
		names_now <- vapply(styles, function(s) .style_chr(s$name), character(1))
		rank <- match(names_now, order_wanted)
		rank[is.na(rank)] <- length(order_wanted) + seq_len(sum(is.na(rank)))
		styles <- styles[order(rank)]
	}
	out$styles <- styles
	out
}

.style_chr <- function(x, default = "") {
	if (is.null(x) || length(x) != 1 || is.na(x)) return(default)
	as.character(x)
}

.style_lgl <- function(x, default) {
	if (is.null(x) || length(x) != 1 || is.na(x)) return(default)
	isTRUE(as.logical(x))
}

.style_num <- function(x, default) {
	if (is.null(x) || length(x) != 1) return(default)
	value <- suppressWarnings(as.numeric(x))
	if (is.na(value)) default else value
}

# Brings every value into its type, so the rest of the code need not test.
.style_normalize <- function(profile) {
	d <- .style_defaults()
	profile$mode <- .style_chr(profile[["mode"]], d$mode)
	profile$header <- .style_lgl(profile[["header"]], d$header)
	profile$width <- .style_num(profile[["width"]], d$width)
	profile$width.limit <- .style_lgl(profile[["width.limit"]], d$width.limit)
	profile$space.lines <- .style_lgl(profile[["space.lines"]], d$space.lines)
	profile$line.numbers <- .style_lgl(profile[["line.numbers"]], d$line.numbers)
	profile$time.format <- .style_chr(profile[["time.format"]])
	a <- profile[["acronym"]]
	profile$acronym <- list(
		show = .style_lgl(a[["show"]], d$acronym$show),
		suppress.repeated = .style_lgl(a[["suppress.repeated"]], d$acronym$suppress.repeated),
		case = .style_chr(a[["case"]]), search = .style_chr(a[["search"]]),
		replace = .style_chr(a[["replace"]]), extract = .style_chr(a[["extract"]]),
		width = .style_num(a[["width"]], 0), ending = .style_chr(a[["ending"]]))
	w <- profile[["word"]]
	profile$word <- list(file = .style_chr(w[["file"]]), look = .style_chr(w[["look"]], d$word$look))
	f <- profile[["functions"]]
	profile$functions <- list(
		tiers.exclude = .style_chr(f[["tiers.exclude"]]), tiers.keep = .style_chr(f[["tiers.keep"]]),
		arrow = .style_lgl(f[["arrow"]], d$functions$arrow),
		arrow.shape = .style_chr(f[["arrow.shape"]], d$functions$arrow.shape))
	v <- profile[["advanced"]]
	profile$advanced <- list(
		spaces.before = .style_num(v[["spaces.before"]], d$advanced$spaces.before),
		brackets.align = .style_lgl(v[["brackets.align"]], d$advanced$brackets.align),
		symbol.merge = .style_lgl(v[["symbol.merge"]], d$advanced$symbol.merge),
		tolerance.point = .style_num(v[["tolerance.point"]], d$advanced$tolerance.point),
		tolerance.gesture = .style_num(v[["tolerance.gesture"]], d$advanced$tolerance.gesture),
		fill = .style_chr(v[["fill"]], d$advanced$fill),
		block.height = .style_num(v[["block.height"]], d$advanced$block.height),
		min.description = .style_num(v[["min.description"]], d$advanced$min.description),
		max.span.blocks = .style_num(v[["max.span.blocks"]], d$advanced$max.span.blocks),
		fig.replace = .style_lgl(v[["fig.replace"]], d$advanced$fig.replace),
		layer.rows = .style_chr(v[["layer.rows"]], d$advanced$layer.rows),
		span.reference = .style_lgl(v[["span.reference"]], d$advanced$span.reference),
		figure.caption = .style_chr(v[["figure.caption"]], d$advanced$figure.caption),
		fig.zero = .style_chr(v[["fig.zero"]], d$advanced$fig.zero),
		# read by the caller that hands over the transcript (it leaves the symbols out); the engine prints what it gets
		hide.symbols.hidden.tiers = .style_lgl(v[["hide.symbols.hidden.tiers"]], d$advanced$hide.symbols.hidden.tiers),
		mark.symbols.without.partner = .style_lgl(v[["mark.symbols.without.partner"]], d$advanced$mark.symbols.without.partner))
	profile$styles <- lapply(profile[["styles"]], .style_normalize_style)
	profile$styles.order <- NULL
	profile$styles.remove <- NULL
	profile
}

.style_normalize_style <- function(s) {
	role <- .style_chr(s[["role"]])
	type <- .style_chr(s[["type"]], "tier")
	out <- list(
		name = .style_chr(s[["name"]]),
		type = if (nzchar(role)) "tier" else type,
		role = role,
		active = .style_lgl(s[["active"]], TRUE),
		word = .style_chr(s[["word"]]))
	for (key in .STYLE_APPEARANCE) {
		value <- s[[key]]
		if (is.null(value) || length(value) != 1 || is.na(value)) value <- NULL
		else if (key == "size") value <- suppressWarnings(as.numeric(value))
		else if (key %in% c("italic", "bold")) value <- as.logical(value)
		else value <- as.character(value)
		out[key] <- list(if (length(value) != 1 || is.na(value)) NULL else value)
	}
	# line and character styles take font and size from Transcript default:
	# a layer line is aligned to its main line character by character, which
	# holds only with one font and one size
	if (!nzchar(role)) out[c("font", "size")] <- list(NULL)
	if (identical(role, "default")) out$video <- .style_normalize_video(s[["video"]], full = TRUE)
	else if (!nzchar(role) && !identical(out$type, "character")) out$video <- .style_normalize_video(s[["video"]], full = FALSE)
	if (identical(out$type, "character")) {
		out$applies <- .style_chr(s[["applies"]], "symbols")
		out$list <- .style_chr(s[["list"]])
		out$pattern <- if (identical(out$applies, "list")) .style_character_list_pattern(out$list) else .style_chr(s[["pattern"]])
		out$from.layer <- .style_lgl(s[["from.layer"]], FALSE)
		out$lines <- .style_chr_vector(s[["lines"]])
		out$small.caps <- if (is.null(s[["small.caps"]]) || length(s[["small.caps"]]) != 1 || is.na(s[["small.caps"]])) NULL else isTRUE(as.logical(s[["small.caps"]]))
		return(out)
	}
	a <- s[["acronym"]]
	out$tiers <- .style_chr(s[["tiers"]])
	out$pattern <- .style_tier_pattern(out$name, out$tiers, .style_chr(s[["pattern"]]))
	out$example <- .style_chr(s[["example"]])
	out$main <- if (is.null(s[["main"]]) || length(s[["main"]]) != 1 || is.na(s[["main"]])) NA else isTRUE(as.logical(s[["main"]]))
	out$line.numbers.suppress <- .style_lgl(s[["line.numbers.suppress"]], FALSE)
	out$acronym <- list(
		suppress = .style_lgl(a[["suppress"]], FALSE),
		case = .style_chr(a[["case"]]), search = .style_chr(a[["search"]]),
		replace = if (length(a[["replace"]]) == 0) NULL else .style_chr(a[["replace"]]),
		extract = .style_chr(a[["extract"]]),
		width = .style_num(a[["width"]], 0),
		ending = if (length(a[["ending"]]) == 0) NULL else .style_chr(a[["ending"]]))
	out$indent <- .style_chr(s[["indent"]], "none")
	out$align.chars <- .style_chr(s[["align.chars"]])
	out$align.mode <- .style_chr(s[["align.mode"]])
	# score mode: a plain layer (translation) joins the parts of a turn
	out$join <- .style_lgl(s[["join"]], FALSE)
	out$join.separator <- .style_chr(s[["join.separator"]])
	out$rectangle <- max(0, round(.style_num(s[["rectangle"]], 0)))
	out
}

# The pattern of a tier style: its own, or - when it names a tier type - the
# one of option act.tier.types (set by the package that defines the types).
# A type without a pattern stops: a style without pattern would match no tier
# or every tier, and the transcript would be wrong without anybody noticing.
# The video block of a style: the default style gets every value (the ones
# it does not state from .STYLE_VIDEO_DEFAULT), a tier style only the values
# it states (NULL when it states none).
.style_normalize_video <- function(v, full) {
	if (!is.list(v)) v <- list()
	num <- function(x) { x <- .style_num(x, NA_real_); if (is.na(x)) NULL else x }
	chr <- function(x) { x <- .style_chr(x); if (nzchar(x)) x else NULL }
	if (full) {
		d <- .STYLE_VIDEO_DEFAULT
		b <- if (is.list(v[["box"]])) v[["box"]] else list()
		return(list(
			font = .style_chr(v[["font"]], d$font),
			size = .style_num(v[["size"]], d$size),
			color = .style_chr(v[["color"]], d$color),
			effect = .style_chr(v[["effect"]], d$effect),
			effect.color = .style_chr(v[["effect.color"]], d$effect.color),
			effect.width = .style_num(v[["effect.width"]], d$effect.width),
			box = list(
				background = .style_chr(b[["background"]], d$box$background),
				opacity = .style_num(b[["opacity"]], d$box$opacity),
				padding = .style_num(b[["padding"]], d$box$padding),
				overflow = .style_chr(b[["overflow"]], d$box$overflow),
				lines = .style_num(b[["lines"]], d$box$lines))))
	}
	out <- list()
	if (!is.null(v[["row"]]) && length(v[["row"]]) == 1 && !is.na(v[["row"]])) out$row <- isTRUE(as.logical(v[["row"]]))
	out$size <- num(v[["size"]])
	out$color <- chr(v[["color"]])
	out$effect <- chr(v[["effect"]])
	out$effect.color <- chr(v[["effect.color"]])
	out$effect.width <- num(v[["effect.width"]])
	out$lines <- num(v[["lines"]])
	if (length(out) == 0) NULL else out
}

# The pattern of a character style that names a list (applies "list"): the
# one of option act.character.lists, set by the package that defines the list
# (the words are known only there, e.g. the abbreviations of a gloss matrix).
# An unknown list marks nothing: a profile stays readable without it.
.style_character_list_pattern <- function(list_name) {
	if (!nzchar(list_name)) return("")
	lists <- getOption("act.character.lists", character(0))
	pattern <- if (list_name %in% names(lists)) unname(lists[[list_name]]) else NA_character_
	if (length(pattern) != 1 || is.na(pattern)) "" else as.character(pattern)
}

.style_chr_vector <- function(x) {
	x <- unlist(x, use.names = FALSE)
	if (is.null(x) || length(x) == 0) return(character(0))
	x <- as.character(x)
	x[!is.na(x) & nzchar(x)]
}

.style_tier_pattern <- function(style_name, tiers, own) {
	if (!nzchar(tiers)) return(own)
	types <- getOption("act.tier.types", character(0))
	pattern <- if (tiers %in% names(types)) unname(types[[tiers]]) else NA_character_
	if (length(pattern) != 1 || is.na(pattern) || !nzchar(pattern)) {
		cli::cli_abort(c(
			"Style {.val {style_name}} refers to the tier type {.val {tiers}}, which is not defined.",
			"i" = "Set the option {.field act.tier.types} (a named vector type = pattern), e.g. with {.code mica::config()}."))
	}
	pattern
}

# ===== CHECK =====

# extract patterns run in stringr (ICU), the others in base R (PCRE): a
# pattern must be valid where it is used.
.style_regex_ok <- function(pattern, icu = FALSE) {
	if (!nzchar(pattern)) return(TRUE)
	isTRUE(tryCatch({
		if (icu) stringr::str_detect("", pattern) else grepl(pattern, "", perl = TRUE)
		TRUE
	}, error = function(e) FALSE, warning = function(w) FALSE))
}

# Returns the problems of a normalized profile as sentences; empty = valid.
.style_problems <- function(profile) {
	p <- character(0)
	if (!profile$mode %in% c("gat", "mondada")) {
		p <- c(p, paste0("mode is '", profile$mode, "'; allowed: gat, mondada."))
	}
	if (isTRUE(profile$width.limit) && (profile$width < 40 || profile$width > 500)) {
		p <- c(p, paste0("width is ", profile$width, "; allowed: 40 to 500."))
	}
	v <- profile$advanced
	if (v$spaces.before < 0 || v$spaces.before > 20) p <- c(p, paste0("spaces before is ", v$spaces.before, "; allowed: 0 to 20."))
	if (v$tolerance.point < 0 || v$tolerance.gesture < 0) p <- c(p, "a time tolerance is negative.")
	if (v$block.height < 0) p <- c(p, paste0("block height is ", v$block.height, "; the minimum is 0."))
	if (v$min.description < 0) p <- c(p, paste0("minimum room is ", v$min.description, "; the minimum is 0."))
	if (v$max.span.blocks < 1) p <- c(p, paste0("span is ", v$max.span.blocks, "; the minimum is 1."))
	if (nchar(v$fill) != 1) p <- c(p, "the fill character must be exactly one character.")
	if (!v$layer.rows %in% c("person", "start")) {
		p <- c(p, paste0("layer rows is '", v$layer.rows, "'; allowed: person, start."))
	}
	if (!v$fig.zero %in% c("name", "two", "none")) {
		p <- c(p, paste0("fig zero is '", v$fig.zero, "'; allowed: name, two, none."))
	}
	aw <- profile$acronym$width
	if (aw < 0 || aw > 25) {
		p <- c(p, paste0("acronym width is ", aw, "; allowed: 1 to 25, or 0 for the full name."))
	}
	if (!profile$acronym$case %in% .STYLE_CASES) {
		p <- c(p, paste0("acronym case is '", profile$acronym$case, "'; allowed: lower, upper, capitalize or empty."))
	}
	if (nzchar(profile$time.format) && !profile$time.format %in% helper_time_formats_list()) {
		p <- c(p, paste0("time format is '", profile$time.format, "'; allowed: ", paste(helper_time_formats_list(), collapse = ", "), " or empty."))
	}
	if (!profile$word$look %in% c("file", "profile")) {
		p <- c(p, paste0("word look is '", profile$word$look, "'; allowed: file, profile."))
	}
	for (key in c("search", "extract")) {
		if (!.style_regex_ok(profile$acronym[[key]], icu = key == "extract")) {
			p <- c(p, paste0("acronym ", key, " is not a valid regular expression: ", profile$acronym[[key]]))
		}
	}
	for (key in c("tiers.exclude", "tiers.keep")) {
		if (!.style_regex_ok(profile$functions[[key]])) {
			p <- c(p, paste0(key, " is not a valid regular expression: ", profile$functions[[key]]))
		}
	}
	names_all <- vapply(profile$styles, function(s) s$name, character(1))
	if (any(!nzchar(names_all))) p <- c(p, "a style has no name.")
	doubled <- unique(names_all[duplicated(names_all) & nzchar(names_all)])
	if (length(doubled) > 0) {
		p <- c(p, paste0("style names occur twice: ", paste(doubled, collapse = ", "), "."))
	}
	roles <- vapply(profile$styles, function(s) s$role, character(1))
	unknown <- setdiff(roles[nzchar(roles)], .STYLE_ROLES)
	if (length(unknown) > 0) {
		p <- c(p, paste0("unknown fixed style: ", paste(unknown, collapse = ", "), "."))
	}
	doubled_roles <- unique(roles[duplicated(roles) & nzchar(roles)])
	if (length(doubled_roles) > 0) {
		p <- c(p, paste0("fixed styles occur twice: ", paste(doubled_roles, collapse = ", "), "."))
	}
	missing_roles <- setdiff(.STYLE_ROLES_OBLIGATORY, roles)
	if (length(missing_roles) > 0) {
		p <- c(p, paste0("fixed styles missing: ", paste(missing_roles, collapse = ", "), "."))
	}
	for (s in profile$styles) {
		label <- paste0("style '", s$name, "': ")
		if (!s$type %in% c("tier", "character")) {
			p <- c(p, paste0(label, "type is '", s$type, "'; allowed: tier, character."))
			next
		}
		if (!nzchar(s$word) && (nzchar(s$role) || identical(s$type, "character"))) {
			p <- c(p, paste0(label, "the Word style name is empty."))
		}
		if (!is.null(s$size) && (!is.numeric(s$size) || s$size < 4 || s$size > 72)) {
			p <- c(p, paste0(label, "size must be a number between 4 and 72."))
		}
		for (key in c("color", "background")) {
			value <- s[[key]]
			if (!is.null(value) && !grepl("^#[0-9A-Fa-f]{6}$", as.character(value))) {
				p <- c(p, paste0(label, key, " must look like #1a2b3c."))
			}
		}
		p <- c(p, .style_problems_video(s$video, label, full = identical(s$role, "default")))
		if (identical(s$type, "character")) {
			if (!s$applies %in% c("symbols", "pattern", "list")) {
				p <- c(p, paste0(label, "applies is '", s$applies, "'; allowed: symbols, pattern, list."))
			}
			if (identical(s$applies, "pattern") && (!nzchar(s$pattern) || !.style_regex_ok(s$pattern, icu = TRUE))) {
				p <- c(p, paste0(label, "the pattern is empty or not a valid regular expression."))
			}
			if (identical(s$applies, "list") && !nzchar(s$list)) {
				p <- c(p, paste0(label, "applies is 'list' but no list is named."))
			}
			if (identical(s$applies, "list") && nzchar(s$pattern) && !.style_regex_ok(s$pattern, icu = TRUE)) {
				p <- c(p, paste0(label, "the pattern of the list '", s$list, "' is not a valid regular expression."))
			}
			next
		}
		if (nzchar(s$role)) next
		if (!nzchar(s$pattern)) {
			p <- c(p, paste0(label, "the tier pattern is empty."))
		} else if (!.style_regex_ok(s$pattern)) {
			p <- c(p, paste0(label, "the tier pattern is not a valid regular expression: ", s$pattern))
		}
		if (!s$indent %in% .STYLE_INDENTS) {
			p <- c(p, paste0(label, "indent is '", s$indent, "'; allowed: ", paste(.STYLE_INDENTS, collapse = ", "), "."))
		}
		if (!s$acronym$case %in% .STYLE_CASES) {
			p <- c(p, paste0(label, "acronym case is '", s$acronym$case, "'; allowed: lower, upper, capitalize or empty."))
		}
		if (s$acronym$width < 0 || s$acronym$width > 25) {
			p <- c(p, paste0(label, "acronym width is ", s$acronym$width, "; allowed: 1 to 25, or 0 for the value of the profile."))
		}
		for (key in c("search", "extract")) {
			if (!.style_regex_ok(s$acronym[[key]], icu = key == "extract")) {
				p <- c(p, paste0(label, "acronym ", key, " is not a valid regular expression: ", s$acronym[[key]]))
			}
		}
		if (nzchar(s$align.mode) && !s$align.mode %in% c("bracket", "point")) {
			p <- c(p, paste0(label, "align mode is '", s$align.mode, "'; allowed: bracket, point."))
		}
	}
	p
}

# The video block of a style; full = the default style, which has every value.
.style_problems_video <- function(v, label, full) {
	p <- character(0)
	if (is.null(v)) return(p)
	label <- paste0(label, "video: ")
	# the default states percent of the video height, a tier style percent of the default
	size_max <- if (full) 100 else 400
	if (!is.null(v$size) && (v$size <= 0 || v$size > size_max)) p <- c(p, paste0(label, "size must be a number between 0 and ", size_max, "."))
	for (key in c("color", "effect.color")) {
		if (!is.null(v[[key]]) && !grepl("^#[0-9A-Fa-f]{6}$", v[[key]])) p <- c(p, paste0(label, key, " must look like #1a2b3c."))
	}
	if (!is.null(v$effect) && !v$effect %in% .STYLE_VIDEO_EFFECTS) {
		p <- c(p, paste0(label, "effect is '", v$effect, "'; allowed: ", paste(.STYLE_VIDEO_EFFECTS, collapse = ", "), "."))
	}
	if (!is.null(v$effect.width) && v$effect.width < 0) p <- c(p, paste0(label, "effect width must be 0 or more."))
	if (!is.null(v$lines) && (v$lines < 1 || v$lines != round(v$lines))) p <- c(p, paste0(label, "lines must be a whole number of 1 or more."))
	if (!full) return(p)
	b <- v$box
	if (!grepl("^#[0-9A-Fa-f]{6}$", b$background)) p <- c(p, paste0(label, "box background must look like #1a2b3c."))
	if (b$opacity < 0 || b$opacity > 1) p <- c(p, paste0(label, "box opacity must be between 0 and 1."))
	if (b$padding < 0) p <- c(p, paste0(label, "box padding must be 0 or more."))
	if (!b$overflow %in% .STYLE_VIDEO_OVERFLOW) {
		p <- c(p, paste0(label, "box overflow is '", b$overflow, "'; allowed: ", paste(.STYLE_VIDEO_OVERFLOW, collapse = ", "), "."))
	}
	if (b$lines < 1 || b$lines != round(b$lines)) p <- c(p, paste0(label, "box lines must be a whole number of 1 or more."))
	p
}

# ===== LOOK UP =====

.style_by_role <- function(profile, role) {
	for (s in profile$styles) if (identical(s$role, role)) return(s)
	NULL
}

# The tier style of a tier: the LAST active tier style whose pattern
# matches (general styles stand above, the special ones below them win);
# without a match the fixed style "default".
.style_tier <- function(profile, tierName) {
	for (s in rev(profile$styles)) {
		if (!identical(s$type, "tier") || nzchar(s$role) || !isTRUE(s$active)) next
		if (grepl(s$pattern, tierName, perl = TRUE)) return(s)
	}
	.style_by_role(profile, "default")
}

# The appearance that finally holds for a style: its own values, else those
# of the style it builds on (header styles and the default on Normal, the
# other lines on the default).
.style_appearance <- function(profile, style) {
	chain <- list(style)
	if (identical(style$type, "tier")) {
		if (!identical(style$role, "normal")) {
			if (!nzchar(style$role) || identical(style$role, "space")) {
				chain[[length(chain) + 1]] <- .style_by_role(profile, "default")
			}
			chain[[length(chain) + 1]] <- .style_by_role(profile, "normal")
		}
	}
	out <- stats::setNames(vector("list", length(.STYLE_APPEARANCE)), .STYLE_APPEARANCE)
	for (key in .STYLE_APPEARANCE) {
		for (s in chain) {
			if (!is.null(s) && !is.null(s[[key]])) {
				out[key] <- list(s[[key]])
				break
			}
		}
	}
	out
}

# The look of one subtitle row: the values the tier style states in its
# video block, else those of the default style; bold and italic come from
# the appearance chain, the acronym from the tier style.
.style_video_row <- function(profile, tierName) {
	style <- .style_tier(profile, tierName)
	d <- .style_by_role(profile, "default")$video
	# a tier without a tier style gets the default style, whose video block is
	# the look itself, not a set of changes
	v <- if (!nzchar(style$role) && is.list(style$video)) style$video else list()
	a <- .style_appearance(profile, style)
	pick <- function(key, default) if (is.null(v[[key]])) default else v[[key]]
	list(style = style$name,
	     row = isTRUE(v$row),
	     size = pick("size", 100),
	     color = pick("color", d$color),
	     effect = pick("effect", d$effect),
	     effect.color = pick("effect.color", d$effect.color),
	     effect.width = pick("effect.width", d$effect.width),
	     lines = pick("lines", d$box$lines),
	     bold = isTRUE(a$bold), italic = isTRUE(a$italic),
	     acronym = !isTRUE(style$acronym$suppress))
}

# ===== ACRONYMS =====

# The one place an acronym is built. The steps run in this order: case,
# search and replace, extract, width, ending.
.style_acronym_text <- function(text, case = "", search = "", replace = "",
                                extract = "", width = 0, ending = "") {
	if (identical(case, "lower")) {
		text <- tolower(text)
	} else if (identical(case, "upper")) {
		text <- toupper(text)
	} else if (identical(case, "capitalize")) {
		text <- paste0(toupper(substr(text, 1, 1)), tolower(substr(text, 2, nchar(text))))
	}
	if (nzchar(search)) text <- sub(search, replace, text, perl = TRUE)
	if (nzchar(extract)) {
		found <- stringr::str_extract(text, extract)
		if (!is.na(found)) text <- found
	}
	if (width > 0) text <- substr(text, 1, width)
	paste0(text, ending)
}

# The acronym settings that hold for a tier: the style of the tier first,
# what it leaves open comes from the profile.
.style_acronym_settings <- function(profile, style = NULL) {
	a <- profile$acronym
	s <- if (is.null(style)) list() else style$acronym
	pick <- function(key) if (!is.null(s[[key]]) && nzchar(s[[key]])) s[[key]] else a[[key]]
	own_search <- !is.null(s$search) && nzchar(s$search)
	list(
		case = pick("case"),
		search = pick("search"),
		replace = if (own_search) .style_chr(s$replace) else a$replace,
		extract = pick("extract"),
		width = if (!is.null(s$width) && s$width > 0) s$width else a$width,
		ending = if (!is.null(s$ending)) s$ending else a$ending)
}

.style_acronym <- function(profile, tierName, ending = TRUE) {
	settings <- .style_acronym_settings(profile, .style_tier(profile, tierName))
	.style_acronym_text(tierName, case = settings$case, search = settings$search,
	                    replace = settings$replace, extract = settings$extract,
	                    width = settings$width,
	                    ending = if (isTRUE(ending)) settings$ending else "")
}

# ===== PROFILE -> LAYOUT OBJECT =====

.style_case_to_table <- function(case) {
	switch(case, lower = "tolower", upper = "toupper", capitalize = "capitalize", NA_character_)
}

.style_na <- function(x) if (is.null(x) || !nzchar(x)) NA_character_ else x

# The resolved layout the engine works with: a plain list whose fields are
# the former slots of the layout class, built from a profile (default: the
# act base profile). The profile rides along as attribute "style".
.style_layout <- function(profile = NULL, templatePath = NULL) {
	profile <- .style_read(if (is.null(profile)) "act" else profile)
	l <- list()
	l[["name"]] <- profile$label
	l[["filter.tier.includeRegEx"]] <- profile$functions$tiers.keep
	l[["filter.tier.excludeRegEx"]] <- profile$functions$tiers.exclude
	l[["transcript.width"]] <- if (isTRUE(profile$width.limit)) profile$width else -1
	l[["speaker.regex"]] <- .style_na(profile$acronym$extract)
	l[["speaker.width"]] <- if (profile$acronym$width > 0) profile$acronym$width else -1
	l[["speaker.ending"]] <- profile$acronym$ending
	l[["speaker.repeat"]] <- !isTRUE(profile$acronym$suppress.repeated)
	l[["line.nr.show"]] <- isTRUE(profile$line.numbers)
	l[["spacesbefore"]] <- profile$advanced$spaces.before
	l[["layout.mode"]] <- profile$mode
	l[["symbol.merge"]] <- isTRUE(profile$advanced$symbol.merge)
	l[["brackets.align"]] <- isTRUE(profile$advanced$brackets.align)
	l[["header.insert"]] <- isTRUE(profile$header)
	l[["arrow.insert"]] <- isTRUE(profile$functions$arrow)
	l[["arrow.shape"]] <- profile$functions$arrow.shape
	l[["docx.template.path"]] <- if (is.null(templatePath)) profile$word$file else templatePath

	base_roles <- c("header.preface", "header.title", "header.subtitle", "header.info", "default")
	base <- data.frame(
		act.style.name = c("header.preface", "header.title", "header.subtitle", "header.info", "transcript.default"),
		docx.template.name = vapply(base_roles, function(r) .style_by_role(profile, r)$word, character(1)),
		stringsAsFactors = FALSE, row.names = NULL)
	for (s in rev(profile$styles)) {
		if (identical(s$type, "character") && isTRUE(s$active) && identical(s$applies, "symbols")) {
			base <- rbind(base, data.frame(act.style.name = "transcript.symbols",
			                               docx.template.name = s$word, stringsAsFactors = FALSE))
			break
		}
	}
	l[["docx.styles.base"]] <- base

	rows <- list()
	for (s in profile$styles) {
		if (!identical(s$type, "tier") || !isTRUE(s$active)) next
		if (nzchar(s$role) && !identical(s$role, "space")) next
		is_space <- identical(s$role, "space")
		align <- identical(s$indent, "align")
		rows[[length(rows) + 1]] <- data.frame(
			name = s$name,
			is.main.tier = if (is_space) FALSE else s$main,
			show = TRUE,
			match.regex = if (is_space) "^space$" else s$pattern,
			docx.template.name = .style_na(s$word),
			line.nr.show = if (is_space || isTRUE(s$line.numbers.suppress)) FALSE else NA,
			acronym.show = !(is_space || isTRUE(s$acronym$suppress)),
			acronym.case = if (is_space) NA_character_ else .style_case_to_table(s$acronym$case),
			acronym.search = if (is_space) NA_character_ else .style_na(s$acronym$search),
			acronym.replace = if (is_space || is.null(s$acronym$replace)) NA_character_ else s$acronym$replace,
			acronym.extract = if (is_space) NA_character_ else .style_na(s$acronym$extract),
			acronym.width = if (is_space) 0 else s$acronym$width,
			acronym.ending = if (is_space || is.null(s$acronym$ending)) NA_character_ else s$acronym$ending,
			content.indent = if (is_space) "content" else s$indent,
			content.indent.text.skip = NA_character_,
			content.indent.align.char = if (is_space) NA_character_ else .style_na(s$align.chars),
			content.indent.align.filler.inside = if (align && !identical(s$align.mode, "point")) substr(profile$advanced$fill, 1, 1) else " ",
			content.indent.align.mode = if (is_space) NA_character_ else .style_na(s$align.mode),
			content.indent.align.arrow = NA_character_,
			content.join = if (is_space) FALSE else isTRUE(s$join),
			content.join.separator = if (is_space) NA_character_ else .style_na(s$join.separator),
			content.rectangle = if (is_space || is.null(s$rectangle)) 0 else s$rectangle,
			content.wrap = !is_space,
			space.after = NA_character_,
			comment = NA_character_,
			stringsAsFactors = FALSE)
	}
	# the space row last: the exports ask for the row that matches "space",
	# the last matching row wins, and no tier pattern may answer in its place
	if (length(rows) > 0) {
		is_space_row <- vapply(rows, function(r) identical(r$match.regex, "^space$"), logical(1))
		rows <- c(rows[!is_space_row], rows[is_space_row])
	}
	user <- if (length(rows) > 0) do.call(rbind, rows) else .style_user_table_empty()
	l[["docx.styles.user"]] <- user
	attr(l, "style") <- profile
	l
}

# The profile a resolved layout was built from.
.layout_style <- function(l) {
	style <- attr(l, "style")
	if (inherits(style, "act_style")) style else NULL
}

# Time format of the transcript header: the profile's, else the act option.
.layout_time_format <- function(l) {
	profile <- .layout_style(l)
	if (!is.null(profile) && nzchar(profile$time.format)) return(profile$time.format)
	getOption("act.time.format.transcript", "h:mm:ss.s")
}

# The tier rule table without rows, with the columns the engine reads.
.style_user_table_empty <- function() {
	data.frame(name = character(0), is.main.tier = logical(0), show = logical(0),
	           match.regex = character(0), docx.template.name = character(0),
	           line.nr.show = logical(0), acronym.show = logical(0), acronym.case = character(0),
	           acronym.search = character(0), acronym.replace = character(0), acronym.extract = character(0),
	           acronym.width = numeric(0), acronym.ending = character(0), content.indent = character(0),
	           content.indent.text.skip = character(0), content.indent.align.char = character(0),
	           content.indent.align.filler.inside = character(0), content.indent.align.mode = character(0),
	           content.indent.align.arrow = character(0), content.join = logical(0),
	           content.join.separator = character(0), content.rectangle = numeric(0), content.wrap = logical(0),
	           space.after = character(0), comment = character(0), stringsAsFactors = FALSE)
}
