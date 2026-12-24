# Word styles from a style profile. The styles are written straight into
# word/styles.xml of the document: only the six appearance values of a style
# are touched, so spacing, tabs and everything else a Word file defines for
# a style stays as it is (officer's own style setters replace the whole
# paragraph definition).

.DOCX_RPR_ORDER <- c("rStyle", "rFonts", "b", "bCs", "i", "iCs", "caps", "smallCaps", "strike",
                     "dstrike", "outline", "shadow", "emboss", "imprint", "noProof", "snapToGrid",
                     "vanish", "webHidden", "color", "spacing", "w", "kern", "position", "sz",
                     "szCs", "highlight", "u", "effect", "bdr", "shd", "fitText", "vertAlign",
                     "rtl", "cs", "em", "lang", "eastAsianLayout", "specVanish", "oMath")
.DOCX_PPR_ORDER <- c("pStyle", "keepNext", "keepLines", "pageBreakBefore", "framePr", "widowControl",
                     "numPr", "suppressLineNumbers", "pBdr", "shd", "tabs", "suppressAutoHyphens",
                     "kinsoku", "wordWrap", "overflowPunct", "topLinePunct", "autoSpaceDE",
                     "autoSpaceDN", "bidi", "adjustRightInd", "snapToGrid", "spacing", "ind",
                     "contextualSpacing", "mirrorIndents", "suppressOverlap", "jc", "textDirection",
                     "textAlignment", "textboxTightWrap", "outlineLvl", "divId", "cnfStyle", "rPr",
                     "sectPr", "pPrChange")
.DOCX_W_NS <- "http://schemas.openxmlformats.org/wordprocessingml/2006/main"

# Brings the styles of a profile into the document.
# look "profile": every style of the profile is written (created or its
# appearance replaced). look "file": the Word file rules; only styles it
# does not have are created from the profile, and the values that profiles
# building on the look-"file" profile state (file.override) replace those
# of the Word file.
# Returns the document, the names of the created styles and the character
# rules (pattern + style id) for the lines.
# lines: the printed lines (columns text, style = name of their tier style);
# a character style limited to some lines (key lines) comes into the Word
# file only when one of them holds a match, so a transcript without such
# lines stays as it was. NULL (a file with the styles only): every style.
.docx_profile_styles <- function(doc, profile, symbol_chars = character(0), lines = NULL) {
	styles_file <- file.path(doc$package_dir, "word", "styles.xml")
	xml <- xml2::read_xml(styles_file)
	from_profile <- identical(profile$word$look, "profile")
	default_word <- .style_by_role(profile, "default")$word
	created <- character(0)
	rules <- list()
	caps <- list()
	# two styles of one Word name: the lower one sets the look, as in the viewer
	used <- vapply(profile$styles, function(s) !identical(s$role, "normal") && nzchar(s$word) && (nzchar(s$role) || isTRUE(s$active)), logical(1))
	keys_all <- vapply(profile$styles, function(s) paste(if (identical(s$type, "character")) "character" else "paragraph", s$word), character(1))
	look_last <- used & !duplicated(ifelse(used, keys_all, paste0("\001", seq_along(keys_all))), fromLast = TRUE)
	for (i in seq_along(profile$styles)) {
		s <- profile$styles[[i]]
		if (identical(s$role, "normal") || !nzchar(s$word)) next
		if (!nzchar(s$role) && !isTRUE(s$active)) next
		type <- if (identical(s$type, "character")) "character" else "paragraph"
		if (type == "character" && !.docx_character_style_used(s, lines)) next
		node <- .docx_style_node(xml, s$word, type)
		exists <- !inherits(node, "xml_missing")
		if (!exists) {
			based_on <- if (type == "character") NA_character_ else if (!nzchar(s$role) || identical(s$role, "space")) default_word else "Normal"
			# the subtitle stands apart from the transcript below it: 6 pt (120 twips)
			# after, as in the Word templates of the old system
			node <- .docx_style_create(xml, s$word, type, based_on, keep_next = !identical(s$role, "space"),
			                           space_after = if (identical(s$role, "header.subtitle")) 120 else 0)
			created <- c(created, s$word)
		}
		override <- profile$file.override[[s$name]]
		if (look_last[i]) {
			if (from_profile || !exists || s$word %in% created) {
				.docx_style_appearance(node, s, type)
				# the size of small capitals follows the lines, whose styles may come later in the profile
				if (type == "character" && !is.null(s$small.caps)) caps[[length(caps) + 1]] <- list(node = node, s = s)
			}
			else if (length(override) > 0) .docx_style_appearance(node, s, type, keys = override)
		}
		if (type == "character") {
			pattern <- if (identical(s$applies, "symbols")) .docx_symbol_class(symbol_chars) else s$pattern
			if (!is.na(pattern) && nzchar(pattern)) {
				rules[[length(rules) + 1]] <- list(pattern = pattern, style_id = xml2::xml_attr(node, "styleId"),
				                                   symbols = identical(s$applies, "symbols"),
				                                   bold = s$bold, italic = s$italic, lines = s$lines)
			}
		}
	}
	fits <- list()
	for (x in caps) {
		fit <- if (isTRUE(x$s$small.caps)) .docx_caps_fit(xml, profile, x$s, lines) else NULL
		.docx_style_small_caps(x$node, x$s$small.caps, fit)
		fits[[x$s$word]] <- fit
	}
	xml2::write_xml(xml, file = styles_file)
	# officer keeps a table of the styles and looks names up there
	read_styles <- utils::getFromNamespace("read_docx_styles", "officer")
	doc$styles <- read_styles(doc$package_dir)
	list(doc = doc, created = unique(created), rules = rules, caps = fits)
}

# Whether a character style goes into the Word file: always, unless it is
# limited to some lines; then only when such a line holds a match.
.docx_character_style_used <- function(s, lines) {
	if (length(s$lines) == 0 || is.null(lines)) return(TRUE)
	if (identical(s$applies, "symbols") || is.na(s$pattern) || !nzchar(s$pattern)) return(FALSE)
	mine <- lines$style %in% s$lines & !is.na(lines$text)
	any(tryCatch(stringr::str_detect(lines$text[mine], s$pattern), error = function(e) FALSE) %in% TRUE)
}

# Small capitals of a character style. With a fit (.docx_caps_fit) Word writes
# upper case in a smaller size with a character spacing, so each character is
# as wide as one of its line; without one Word's own small capitals. Both turn
# only lower-case letters: the text keeps its case.
.docx_style_small_caps <- function(node, value, fit = NULL) {
	rpr <- .docx_child_ensure(node, "rPr")
	xml2::xml_remove(xml2::xml_find_all(rpr, "w:smallCaps"))
	if (isTRUE(value) && !is.null(fit)) {
		xml2::xml_remove(xml2::xml_find_all(rpr, "w:caps|w:spacing|w:sz|w:szCs"))
		.docx_xml_add(rpr, "caps", list(val = "1"), .DOCX_RPR_ORDER)
		.docx_xml_add(rpr, "spacing", list(val = as.character(fit$spacing)), .DOCX_RPR_ORDER)
		.docx_xml_add(rpr, "sz", list(val = as.character(fit$sz)), .DOCX_RPR_ORDER)
		.docx_xml_add(rpr, "szCs", list(val = as.character(fit$sz)), .DOCX_RPR_ORDER)
	} else {
		.docx_xml_add(rpr, "smallCaps", list(val = if (isTRUE(value)) "1" else "0"), .DOCX_RPR_ORDER)
	}
	invisible(node)
}

# Word's small capitals are narrower than the letters of their line (Courier
# New 10 pt: 4.8 pt for 6 pt, measured 23.12.2026), so a gloss moves away from
# its word. Upper case at about 80 % plus a character spacing of the difference
# keeps every character, digits and dots too, exactly one cell wide; only a
# monospaced font has such a cell. The font and size come from the paragraph
# styles of the lines the style holds a match in; they must be one font and
# one size. Returns list(sz = half-points, spacing = twentieths of a point,
# font, size = points of the line, advance = width of a character in em,
# residual = points per character the spacing misses by), or NULL (Word's own
# small capitals): a font that is not monospaced, not installed or not named,
# lines of different fonts or sizes, or no size that makes the width exact.
.docx_caps_fit <- function(xml, profile, s, lines) {
	tiers <- s$lines
	if (length(tiers) == 0) tiers <- unique(c(.style_by_role(profile, "default")$name, if (!is.null(lines)) lines$style))
	if (!is.null(lines) && !is.na(s$pattern) && nzchar(s$pattern)) {
		mine <- lines$style %in% tiers & !is.na(lines$text)
		hit <- tryCatch(stringr::str_detect(lines$text[mine], s$pattern), error = function(e) rep(FALSE, sum(mine))) %in% TRUE
		if (any(hit)) tiers <- unique(lines$style[mine][hit])
	}
	words <- unique(unlist(lapply(profile$styles, function(t) if (.style_chr(t$name) %in% tiers && nzchar(.style_chr(t$word))) t$word)))
	if (length(words) == 0) return(NULL)
	fonts <- vapply(words, function(w) .docx_style_run_value(xml, w, "font"), character(1))
	sizes <- vapply(words, function(w) .docx_style_run_value(xml, w, "size"), character(1))
	if (anyNA(fonts) || length(unique(fonts)) != 1 || length(unique(sizes)) != 1) return(NULL)
	sz <- suppressWarnings(as.numeric(sizes[[1]]))
	advance <- .docx_font_advance(fonts[[1]])
	if (is.na(sz) || sz <= 0 || is.na(advance)) return(NULL)
	target <- 0.8 * sz
	small <- unique(c(round(target), floor(target), ceiling(target), round(target) - 1, round(target) + 1))
	small <- small[small > 0 & small >= 0.75 * sz & small <= 0.85 * sz]
	# twentieths of a point: advance (em) x size difference (points = half-points / 2) x 20
	need <- advance * (sz - small) * 10
	spacing <- round(need)
	residual <- abs(need - spacing) / 20
	# exact: a character misses by less than a thousandth of a cell, so 100 abbreviation letters stay within a tenth
	ok <- residual < advance * sz / 2 / 1000
	if (!any(ok)) return(NULL)
	pick <- which(ok)[order(abs(small[ok] - target), residual[ok])][1]
	list(sz = small[pick], spacing = spacing[pick], font = fonts[[1]], size = sz / 2, advance = advance, residual = residual[pick])
}

# The font (w:rFonts ascii) or size (w:sz, half-points) a paragraph style
# prints its text in: its own, else that of the styles it is based on, else
# the document defaults; the size of Word without any is 10 pt. A theme font
# gives NA.
.docx_style_run_value <- function(xml, word, what) {
	node <- .docx_style_node(xml, word, "paragraph")
	seen <- character(0)
	value_of <- function(rpr) {
		if (inherits(rpr, "xml_missing")) return(NA_character_)
		if (what == "size") return(xml2::xml_attr(xml2::xml_find_first(rpr, "w:sz"), "val"))
		fonts <- xml2::xml_find_first(rpr, "w:rFonts")
		if (inherits(fonts, "xml_missing")) return(NA_character_)
		v <- xml2::xml_attr(fonts, "ascii")
		if (is.na(v) && !is.na(xml2::xml_attr(fonts, "asciiTheme"))) return("")
		v
	}
	while (!inherits(node, "xml_missing")) {
		v <- value_of(xml2::xml_find_first(node, "w:rPr"))
		if (!is.na(v)) return(if (nzchar(v)) v else NA_character_)
		id <- xml2::xml_attr(xml2::xml_find_first(node, "w:basedOn"), "val")
		if (is.na(id) || id %in% seen) break
		seen <- c(seen, id)
		node <- xml2::xml_find_first(xml, sprintf("/w:styles/w:style[@w:styleId='%s']", id))
	}
	v <- value_of(xml2::xml_find_first(xml, "/w:styles/w:docDefaults/w:rPrDefault/w:rPr"))
	if (!is.na(v)) return(if (nzchar(v)) v else NA_character_)
	if (what == "size") "20" else NA_character_
}

# The width of a character of a monospaced font in em, from the font installed
# here (systemfonts); NA when the font is not installed (systemfonts would
# measure a stand-in) or its characters differ in width.
.docx_font_advance <- function(font) {
	if (is.na(font) || !nzchar(font) || !requireNamespace("systemfonts", quietly = TRUE)) return(NA_real_)
	info <- tryCatch(systemfonts::font_info(font), error = function(e) NULL)
	if (is.null(info) || nrow(info) == 0 || !identical(tolower(info$family[1]), tolower(font))) return(NA_real_)
	glyphs <- tryCatch(systemfonts::glyph_info(c("a", "M", "i", "1", ".", "(", "="), family = font, size = 10000, res = 72),
	                   error = function(e) NULL)
	if (is.null(glyphs) || nrow(glyphs) == 0) return(NA_real_)
	advance <- glyphs$x_advance / 10000
	if (diff(range(advance)) > 1e-3 * max(advance)) return(NA_real_)
	mean(advance)
}

.docx_symbol_class <- function(symbol_chars) {
	if (length(symbol_chars) == 0) return(NA_character_)
	paste0("[", paste(stringr::str_escape(symbol_chars), collapse = ""), "]+")
}

.docx_style_node <- function(xml, name, type) {
	nodes <- xml2::xml_find_all(xml, sprintf("/w:styles/w:style[@w:type='%s']", type))
	names_found <- xml2::xml_attr(xml2::xml_find_first(nodes, "w:name"), "val")
	hit <- which(names_found == name)
	if (length(hit) == 0) return(xml2::xml_missing())
	nodes[[hit[1]]]
}

.docx_style_create <- function(xml, name, type, based_on, keep_next = TRUE, space_after = 0, based_type = "paragraph") {
	ids <- xml2::xml_attr(xml2::xml_find_all(xml, "/w:styles/w:style"), "styleId")
	id <- stringr::str_replace_all(name, "[^A-Za-z0-9]", "")
	if (!nzchar(id)) id <- "style"
	base_id <- id
	n <- 1
	while (id %in% ids) {
		n <- n + 1
		id <- paste0(base_id, n)
	}
	based <- ""
	if (!is.na(based_on)) {
		base_node <- .docx_style_node(xml, based_on, based_type)
		if (!inherits(base_node, "xml_missing")) {
			based <- sprintf("<w:basedOn w:val=\"%s\"/>", xml2::xml_attr(base_node, "styleId"))
		}
	}
	# A new line style must not take spacing and justification of Normal:
	# the lines of a transcript stand directly under each other, flush left,
	# and stay together on a page (a space line is where a page may break).
	# No spell check on transcript text.
	spacing <- if (type == "paragraph") {
		paste0("<w:pPr><w:keepNext w:val=\"", if (isTRUE(keep_next)) "1" else "0", "\"/>",
		       "<w:spacing w:before=\"0\" w:after=\"", space_after, "\" w:line=\"240\" w:lineRule=\"auto\"/><w:jc w:val=\"left\"/></w:pPr>",
		       "<w:rPr><w:noProof/></w:rPr>")
	} else {
		""
	}
	code <- paste0(sprintf("<w:style xmlns:w=\"%s\" w:type=\"%s\" w:customStyle=\"1\" w:styleId=\"%s\">", .DOCX_W_NS, type, id),
	               sprintf("<w:name w:val=\"%s\"/>", .docx_xml_escape(name)), based, "<w:qFormat/>", spacing, "</w:style>")
	root <- xml2::xml_find_first(xml, "/w:styles")
	xml2::xml_add_child(root, xml2::read_xml(code))
	.docx_style_node(xml, name, type)
}

.docx_xml_escape <- function(x) {
	x <- stringr::str_replace_all(x, "&", "&amp;")
	x <- stringr::str_replace_all(x, "<", "&lt;")
	x <- stringr::str_replace_all(x, ">", "&gt;")
	stringr::str_replace_all(x, "\"", "&quot;")
}

# Sets font, size, color, background, italic and bold of a style node to
# what the style itself states. A value the style does not state is taken
# out, so Word takes it from the style this one is based on. With keys only
# these values are touched; the others stay as the Word file has them.
.docx_style_appearance <- function(node, s, type, keys = .STYLE_APPEARANCE) {
	s <- s[!names(s) %in% setdiff(.STYLE_APPEARANCE, keys)]
	tags <- c(font = "w:rFonts", bold = "w:b|w:bCs", italic = "w:i|w:iCs", color = "w:color", size = "w:sz|w:szCs", background = "w:shd")
	rpr <- .docx_child_ensure(node, "rPr")
	xml2::xml_remove(xml2::xml_find_all(rpr, paste(tags[keys], collapse = "|")))
	add <- function(parent, name, attrs) .docx_xml_add(parent, name, attrs, if (identical(xml2::xml_name(parent), "pPr")) .DOCX_PPR_ORDER else .DOCX_RPR_ORDER)
	if (!is.null(s$font)) {
		add(rpr, "rFonts", list(ascii = s$font, hAnsi = s$font, cs = s$font, eastAsia = s$font))
	}
	for (key in c("bold", "italic")) {
		if (is.null(s[[key]])) next
		tag <- if (key == "bold") "b" else "i"
		value <- if (isTRUE(s[[key]])) "1" else "0"
		add(rpr, tag, list(val = value))
		add(rpr, paste0(tag, "Cs"), list(val = value))
	}
	if (!is.null(s$color)) add(rpr, "color", list(val = toupper(sub("^#", "", s$color))))
	if (!is.null(s$size)) {
		half_points <- as.character(round(as.numeric(s$size) * 2))
		add(rpr, "sz", list(val = half_points))
		add(rpr, "szCs", list(val = half_points))
	}
	shade <- if (is.null(s$background)) NULL else list(val = "clear", color = "auto", fill = toupper(sub("^#", "", s$background)))
	if (type == "character") {
		if (!is.null(shade)) add(rpr, "shd", shade)
	} else {
		ppr <- .docx_child_ensure(node, "pPr")
		if ("background" %in% keys) xml2::xml_remove(xml2::xml_find_all(ppr, "w:shd"))
		if (!is.null(shade)) add(ppr, "shd", shade)
		if (length(xml2::xml_children(ppr)) == 0) xml2::xml_remove(ppr)
	}
	if (length(xml2::xml_children(rpr)) == 0) xml2::xml_remove(rpr)
	invisible(node)
}

# Adds a property element at its place: Word rejects a file whose property
# elements stand in another order than the schema names them.
.docx_xml_add <- function(parent, name, attrs, order_names) {
	children <- xml2::xml_children(parent)
	rank <- match(xml2::xml_name(children), order_names)
	later <- which(!is.na(rank) & rank > match(name, order_names))
	child <- if (length(later) == 0) {
		xml2::xml_add_child(parent, paste0("w:", name))
	} else {
		xml2::xml_add_sibling(children[[later[1]]], paste0("w:", name), .where = "before")
	}
	for (key in names(attrs)) xml2::xml_set_attr(child, paste0("w:", key), attrs[[key]])
	invisible(child)
}

# pPr must stand before rPr inside a style
.docx_child_ensure <- function(node, name) {
	child <- xml2::xml_find_first(node, paste0("w:", name))
	if (!inherits(child, "xml_missing")) return(child)
	if (name == "pPr") {
		rpr <- xml2::xml_find_first(node, "w:rPr")
		if (!inherits(rpr, "xml_missing")) {
			xml2::xml_add_sibling(rpr, "w:pPr", .where = "before")
			return(xml2::xml_find_first(node, "w:pPr"))
		}
	}
	xml2::xml_add_child(node, paste0("w:", name))
	xml2::xml_find_first(node, paste0("w:", name))
}

# One paragraph per line; where a character rule matches, the text is
# written as a run with that character style. The text is the same
# character for character, so the alignment holds. A later rule wins.
# marks: positions of symbols without partner (.docx_symbol_marks) with the id
# of their character style; NULL = none.
.docx_add_line_rules <- function(paragraphs, line, style, rules, owners = NULL, marks = NULL) {
	if (!is.null(marks) && nrow(marks) == 0) marks <- NULL
	if ((length(rules) == 0 && is.null(owners) && is.null(marks)) || is.na(line) || !nzchar(line)) {
		return(.docx_par_add(paragraphs, line, style))
	}
	chars <- helper_text_graphemes_split(line)
	owner <- rep(NA_character_, length(chars))
	ends <- cumsum(nchar(chars))
	starts <- ends - nchar(chars) + 1
	for (rule in rules) {
		found <- tryCatch(stringr::str_locate_all(line, rule$pattern)[[1]], error = function(e) NULL)
		if (is.null(found) || nrow(found) == 0) next
		for (k in seq_len(nrow(found))) {
			if (found[k, "end"] < found[k, "start"]) next
			owner[starts >= found[k, "start"] & ends <= found[k, "end"]] <- rule$style_id
		}
	}
	# the layer line a symbol belongs to (positions count graphemes)
	layer <- rep(NA_character_, length(chars))
	if (!is.null(owners)) {
		ok <- owners$pos >= 1 & owners$pos <= length(chars)
		layer[owners$pos[ok]] <- owners$tier[ok]
	}
	marked <- rep(NA_character_, length(chars))
	if (!is.null(marks)) {
		ok <- marks$pos >= 1 & marks$pos <= length(chars)
		marked[marks$pos[ok]] <- marks$style_id[ok]
	}
	if (all(is.na(owner)) && all(is.na(layer)) && all(is.na(marked))) {
		return(.docx_par_add(paragraphs, line, style))
	}
	key <- paste(ifelse(is.na(owner), "", owner), ifelse(is.na(layer), "", layer), ifelse(is.na(marked), "", marked))
	group <- cumsum(c(TRUE, key[-1] != key[-length(key)]))
	style_of_layer <- attr(owners, "styles")
	runs <- lapply(split(seq_along(chars), group), function(idx) {
		piece <- paste(chars[idx], collapse = "")
		i <- idx[1]
		own_style <- if (!is.na(layer[i])) style_of_layer[[layer[i]]] else owner[i]
		if (!is.na(marked[i])) return(.docx_run_marked(paragraphs, piece, marked[i], own_style))
		if (is.na(own_style)) return(officer::ftext(piece))
		.docx_run_styled(paragraphs, piece, own_style)
	})
	.docx_fpar_add(paragraphs, do.call(officer::fpar, unname(runs)), style)
}

# ===== SYMBOLS IN THE LOOK OF THEIR LAYER LINE =====
# A profile whose character style for the multimodal symbols says "from the
# layer line" gives each symbol, in the verbal line and in its layer line, the
# look of that layer. The look lives in a character style of its own, based on
# the style for the symbols, so that changing it in Word changes every symbol of
# the layer; layers of the same look share one. Returns the document and, per
# layer tier with symbols, the id of its character style (NULL = not asked for),
# and per style what bold and italic must be on the symbols themselves.
.docx_layer_symbol_styles <- function(doc, profile, result, plan, anchors, rules) {
	base <- Filter(function(r) isTRUE(r$symbols), rules)
	stated <- function(bold, italic) Filter(Negate(is.null), list(bold = bold, italic = italic))
	direct <- list()
	colors <- list()
	if (length(base) > 0) direct[[base[[length(base)]]$style_id]] <- stated(base[[length(base)]]$bold, base[[length(base)]]$italic)
	none <- list(doc = doc, styles = NULL, direct = direct, colors = colors)
	if (is.null(result) || length(base) == 0) return(none)
	symbol_style <- Filter(function(s) identical(s$type, "character") && isTRUE(s$active) && identical(s$applies, "symbols") && isTRUE(s$from.layer), profile$styles)
	if (length(symbol_style) == 0) return(none)
	in_lines <- stringr::str_detect(plan$line, base[[length(base)]]$pattern) %in% TRUE & !result$is_main[plan$row]
	placed <- if (is.null(anchors) || nrow(anchors) == 0) character(0) else as.character(anchors$tierName[anchors$status == "placed"])
	tiers <- intersect(unique(as.character(result$tierName[!result$is_main])), c(as.character(result$tierName[plan$row[in_lines]]), placed))
	if (length(tiers) == 0) return(none)

	styles_file <- file.path(doc$package_dir, "word", "styles.xml")
	xml <- xml2::read_xml(styles_file)
	base_word <- symbol_style[[length(symbol_style)]]$word
	from_profile <- identical(profile$word$look, "profile")
	style_ids <- character(0)
	made <- list()
	for (tier in tiers) {
		layer <- .style_tier(profile, tier)
		a <- .style_appearance(profile, layer)
		look <- list(color = a$color, bold = a$bold, italic = a$italic)
		look <- look[!vapply(look, is.null, logical(1))]
		if (length(look) == 0) {
			style_ids[tier] <- base[[length(base)]]$style_id
			next
		}
		key <- paste(names(look), unlist(look), collapse = "|")
		if (is.null(made[[key]])) {
			name <- paste0(base_word, "_", stringr::str_remove(if (nzchar(layer$word)) layer$word else layer$name, "^transcript_"))
			node <- .docx_style_node(xml, name, "character")
			exists <- !inherits(node, "xml_missing")
			if (!exists) node <- .docx_style_create(xml, name, "character", base_word, based_type = "character")
			if (from_profile || !exists) .docx_style_appearance(node, look, "character", keys = names(look))
			made[[key]] <- xml2::xml_attr(node, "styleId")
			own <- base[[length(base)]]
			direct[[made[[key]]]] <- stated(if (!is.null(look$bold)) look$bold else own$bold,
			                                if (!is.null(look$italic)) look$italic else own$italic)
			if (!is.null(look$color)) colors[[made[[key]]]] <- look$color
		}
		style_ids[tier] <- made[[key]]
	}
	xml2::write_xml(xml, file = styles_file)
	read_styles <- utils::getFromNamespace("read_docx_styles", "officer")
	doc$styles <- read_styles(doc$package_dir)
	list(doc = doc, styles = style_ids, direct = direct, colors = colors)
}

# Bold and italic of a symbol stand on the run itself: in a Word style they are
# toggles, "not bold" in a character style does not take the bold of a bold
# paragraph away (and "bold" would take it off). Only direct format is absolute,
# so a symbol stays as the profile says whatever its line is. The colour has no
# such rule and stays in the style.
.docx_run_styled <- function(paragraphs, text, style_id) {
	look <- paragraphs$direct[[style_id]]
	if (length(look) == 0) return(officer::run_wordtext(text, style_id = style_id))
	structure(list(text = text, style_id = style_id, look = look), class = c("act_run_symbol", "run"))
}

# A symbol without partner carries the style of the marking (a run has one
# style); the look it would have had otherwise (bold, italic and the colour of
# its layer line) stands on the run itself.
.docx_run_marked <- function(paragraphs, text, style_id, own_style = NA_character_) {
	look <- list()
	if (!is.na(own_style)) {
		look <- paragraphs$direct[[own_style]]
		if (is.null(look)) look <- list()
		look$color <- paragraphs$colors[[own_style]]
	}
	structure(list(text = text, style_id = style_id, look = look), class = c("act_run_symbol", "run"))
}

#' @exportS3Method officer::to_wml
to_wml.act_run_symbol <- function(x, add_ns = FALSE, ...) {
	props <- sprintf("<w:rStyle w:val=\"%s\"/>", x$style_id)
	if (!is.null(x$look$bold))   props <- c(props, sprintf("<w:b w:val=\"%s\"/>", if (isTRUE(x$look$bold)) "1" else "0"))
	if (!is.null(x$look$italic)) props <- c(props, sprintf("<w:i w:val=\"%s\"/>", if (isTRUE(x$look$italic)) "1" else "0"))
	if (!is.null(x$look$color))  props <- c(props, sprintf("<w:color w:val=\"%s\"/>", toupper(sub("^#", "", x$look$color))))
	paste0("<w:r><w:rPr>", paste(props, collapse = ""), "</w:rPr><w:t xml:space=\"preserve\">", .docx_xml_escape(x$text), "</w:t></w:r>")
}

# The rules of one line: in a layer line the symbols take the style of that layer.
# All layers in one style: also a symbol of a verbal line no anchor names takes it.
# line_style: the name of the tier style of the line; a rule limited to other
# lines (key lines of its character style) does not hold there.
.docx_rules_of_row <- function(rules, layer_styles, tier, line_style = NULL) {
	if (!is.null(line_style)) rules <- Filter(function(r) length(r$lines) == 0 || line_style %in% r$lines, rules)
	if (is.null(layer_styles)) return(rules)
	style <- if (!is.na(layer_styles[tier])) layer_styles[[tier]] else if (length(unique(layer_styles)) == 1L) layer_styles[[1]] else NA_character_
	if (is.na(style)) return(rules)
	lapply(rules, function(r) {
		if (isTRUE(r$symbols)) r$style_id <- style
		r
	})
}

# For printed line k of row row_p: the symbols a layer line anchors there,
# as character positions (1-based in the line) with the style of that layer.
# The column of an anchor can lie a few places before its symbol (a line that was
# indented after the anchors were placed: "04        |S::EIS- (0.5)|#" named the
# blank and "5)"), so each takes the nearest free place that holds its symbol.
.docx_symbol_owners <- function(layer_styles, anchors, row_p, k, line) {
	if (is.null(layer_styles) || is.null(anchors) || nrow(anchors) == 0 || is.na(line)) return(NULL)
	hit <- which(anchors$source_row == row_p & anchors$target_line == k & anchors$status == "placed" &
	             anchors$tierName %in% names(layer_styles))
	if (length(hit) == 0) return(NULL)
	chars <- helper_text_graphemes_split(line)
	wanted <- anchors$prefix_width[hit] + anchors$target_col[hit]
	places <- rep(NA_integer_, length(hit))
	free <- rep(TRUE, length(chars))
	distance <- function(i) { candidates <- which(chars == anchors$char[hit[i]] & free); if (length(candidates)) min(abs(candidates - wanted[i])) else Inf }
	for (round in seq_along(hit)) {
		open <- which(is.na(places))
		gaps <- vapply(open, distance, numeric(1))
		if (!length(open) || !any(is.finite(gaps))) break
		i <- open[which.min(gaps)]
		candidates <- which(chars == anchors$char[hit[i]] & free)
		places[i] <- candidates[which.min(abs(candidates - wanted[i]))]
		free[places[i]] <- FALSE
	}
	keep <- !is.na(places)
	if (!any(keep)) return(NULL)
	out <- data.frame(pos = places[keep], tier = as.character(anchors$tierName[hit[keep]]), stringsAsFactors = FALSE)
	attr(out, "styles") <- layer_styles
	out
}

# ===== SYMBOLS WITHOUT PARTNER =====
# The places of the print where a multimodal mark stands without its partner
# (a mark of a layer line the engine paired with nothing, a mark of a verbal
# line no layer mark aims at) or with a partner it does not stand under. The
# source is the print itself: the printed lines of the plan, the status of the
# anchors and their columns. Positions count graphemes of plan$line.
# Returns data.frame(p = line of the plan, pos, kind = "without_partner" |
# "not_in_column"). Marks of image lines are never without partner: an image
# stands at its time when no mark of the verbal line names it (rule 7.3).
.docx_symbol_marks <- function(plan, result, anchors, symbol_chars) {
	none <- data.frame(p = integer(0), pos = integer(0), kind = character(0), stringsAsFactors = FALSE)
	if (is.null(result) || is.null(plan) || nrow(plan) == 0 || length(symbol_chars) == 0) return(none)
	x <- .docx_marks_frame(plan, result, symbol_chars)
	if (!is.null(anchors) && nrow(anchors) > 0) {
		x <- .docx_marks_verbal(x, anchors)
		# columns first (in the lines under the partner, own lines first), then the marks
		# that stand elsewhere; one printed mark serves two anchors only at a seam
		x <- .docx_marks_exact(x, where = "under_own", free = TRUE)
		x <- .docx_marks_exact(x, where = "under", free = TRUE)
		x <- .docx_marks_nearest(x, where = "own")
		x <- .docx_marks_exact(x, where = "under", free = FALSE)
		x <- .docx_marks_nearest(x, where = "under_own")
		x <- .docx_marks_nearest(x, where = "under")
		x <- .docx_marks_nearest(x, where = "block_own")
	}
	x <- .docx_marks_rest(x, anchors, result)
	if (length(x$found) == 0) return(none)
	out <- do.call(rbind, x$found)
	out <- out[!duplicated(out[, c("p", "pos")]), , drop = FALSE]
	out[order(out$p, out$pos), , drop = FALSE]
}

# The two character styles of the marking; the background as in the mockup of
# the decision (F2, PLAN_symbols_without_partner_docx.md), red as the errors of
# the Transcript, yellow for a partner that stands elsewhere.
.DOCX_SYMBOL_MARK_STYLES <- list(
	without_partner = list(name = "transcript_symbols_without_partner", background = "#F1A79D"),
	not_in_column = list(name = "transcript_symbols_not_in_column", background = "#F8D98F"))

# Brings the marking styles the print needs into the document (only those:
# a print without such symbols keeps its styles.xml). They are based on the
# character style of the symbols, so font and colour follow it. Returns the
# document and the style id per kind.
.docx_mark_styles <- function(doc, profile, kinds) {
	kinds <- intersect(names(.DOCX_SYMBOL_MARK_STYLES), unique(kinds))
	if (length(kinds) == 0) return(list(doc = doc, ids = character(0)))
	styles_file <- file.path(doc$package_dir, "word", "styles.xml")
	xml <- xml2::read_xml(styles_file)
	symbol_style <- Filter(function(s) identical(s$type, "character") && isTRUE(s$active) && identical(s$applies, "symbols") && nzchar(s$word), profile$styles)
	based_on <- if (length(symbol_style) > 0) symbol_style[[length(symbol_style)]]$word else NA_character_
	from_profile <- identical(profile$word$look, "profile")
	ids <- character(0)
	for (kind in kinds) {
		look <- .DOCX_SYMBOL_MARK_STYLES[[kind]]
		node <- .docx_style_node(xml, look$name, "character")
		exists <- !inherits(node, "xml_missing")
		if (!exists) node <- .docx_style_create(xml, look$name, "character", based_on, based_type = "character")
		if (from_profile || !exists) .docx_style_appearance(node, list(background = look$background), "character", keys = "background")
		ids[kind] <- xml2::xml_attr(node, "styleId")
	}
	xml2::write_xml(xml, file = styles_file)
	read_styles <- utils::getFromNamespace("read_docx_styles", "officer")
	doc$styles <- read_styles(doc$package_dir)
	list(doc = doc, ids = ids)
}

# The marks of plan line p with the id of their style; NULL = none.
.docx_marks_of_line <- function(marks, p, ids) {
	if (is.null(marks) || length(ids) == 0) return(NULL)
	mine <- marks[marks$p == p & marks$kind %in% names(ids), , drop = FALSE]
	if (nrow(mine) == 0) return(NULL)
	data.frame(pos = mine$pos, style_id = unname(ids[mine$kind]), stringsAsFactors = FALSE)
}

# The printed lines as graphemes, the marks of every line and whom they are taken by.
.docx_marks_frame <- function(plan, result, symbol_chars) {
	n <- nrow(plan)
	shown <- result$show[plan$row] %in% TRUE
	is_main <- result$is_main[plan$row] %in% TRUE & shown
	chars <- lapply(plan$line, function(line) if (is.na(line)) character(0) else helper_text_graphemes_split(line))
	body_from <- nchar(result$prefix_first[plan$row]) + 1L
	body_from[is.na(body_from)] <- 1L
	align <- result$align_chars[plan$row]
	layer <- rep(list(integer(0)), n)
	verbal <- rep(list(integer(0)), n)
	for (p in seq_len(n)) {
		set <- if (is_main[p]) symbol_chars else if (shown[p] && !is.na(align[p]) && nzchar(align[p])) helper_text_graphemes_split(align[p]) else character(0)
		at <- which(chars[[p]] %in% set)
		at <- at[at >= body_from[p]]
		if (is_main[p]) verbal[[p]] <- at else layer[[p]] <- at
	}
	next_main <- rep(n + 1L, n)
	following <- n + 1L
	for (p in rev(seq_len(n))) {
		next_main[p] <- following
		if (is_main[p]) following <- p
	}
	tier <- as.character(result$tierName[plan$row])
	layer_lines <- which(shown & !is_main)
	list(plan = plan, chars = chars, shown = shown, is_main = is_main, tier = tier,
	     point = result$align_mode[plan$row] %in% "point", next_main = next_main,
	     lines_of_row = split(seq_len(n), plan$row),
	     lines_of_tier = split(layer_lines, tier[layer_lines]),
	     layer = layer, verbal = verbal,
	     taken_layer = lapply(layer, function(at) rep("", length(at))),
	     taken_verbal = lapply(verbal, function(at) rep(FALSE, length(at))),
	     set = NULL, found = list())
}

# The verbal place of every anchor of a layer line that has a column: a typed
# partner (placed) takes the nearest free mark of its character (a line can be
# indented after the anchors were placed, as in .docx_symbol_owners); anchors
# that name the same place share one mark. A mark set by its time (E5) keeps
# its column and takes no verbal mark.
.docx_marks_verbal <- function(x, anchors) {
	set <- anchors[!is.na(anchors$target_col) & !is.na(anchors$target_line) & !is.na(anchors$source_row) &
	               anchors$status %in% c("placed", "flush_leading", "no_match") &
	               !(anchors$tierName %in% x$tier[x$is_main]), , drop = FALSE]
	set$index <- match(rownames(set), rownames(anchors))
	set$of_char <- as.integer(table(paste(anchors$row, anchors$char))[paste(set$row, set$char)])
	set$pv <- rep(NA_integer_, nrow(set))
	set$v <- rep(NA_integer_, nrow(set))
	key <- paste(set$source_row, set$target_line, set$target_col, set$char)
	for (k in unique(key)) {
		same <- which(key == k)
		j <- same[1]
		lines <- x$lines_of_row[[as.character(set$source_row[j])]]
		if (is.null(lines) || set$target_line[j] > length(lines)) next
		pv <- lines[set$target_line[j]]
		if (!x$is_main[pv]) next
		want <- set$prefix_width[j] + set$target_col[j]
		set$pv[same] <- pv
		if (!identical(set$status[j], "placed")) {
			set$v[same] <- want
			next
		}
		free <- which(x$chars[[pv]][x$verbal[[pv]]] == set$char[j] & !x$taken_verbal[[pv]])
		if (length(free) == 0) next
		i <- free[which.min(abs(x$verbal[[pv]][free] - want))]
		set$v[same] <- x$verbal[[pv]][i]
		x$taken_verbal[[pv]][i] <- TRUE
	}
	set <- set[!is.na(set$pv) & !is.na(set$v), , drop = FALSE]
	set$side <- ifelse(set$type == "open", "o", ifelse(set$type == "close", "c", "oc"))
	set$at_p <- rep(NA_integer_, nrow(set))
	set$at_pos <- rep(NA_integer_, nrow(set))
	set$open <- rep(TRUE, nrow(set))
	x$set <- set
	x
}

# The layer lines anchor j may stand in: "under" = the lines of its tier
# between its verbal line and the next one, "own" = the lines of its row (a row
# whose first line docked onto the line above has fewer), nearest first.
.docx_marks_lines <- function(x, j, where) {
	set <- x$set
	pv <- set$pv[j]
	tier_lines <- x$lines_of_tier[[set$tierName[j]]]
	if (is.null(tier_lines)) return(integer(0))
	own <- x$lines_of_row[[as.character(set$row[j])]]
	if (is.null(own)) own <- integer(0)
	under <- tier_lines[tier_lines > pv & tier_lines < x$next_main[pv]]
	switch(where,
		under = under,
		under_own = intersect(under, own),
		own = sort(own),
		block_own = {
			o <- own[x$plan$group[own] %in% x$plan$group[pv]]
			o[order(abs(o - pv))]
		})
}

.docx_marks_exact <- function(x, where, free) {
	for (j in which(x$set$open)) {
		for (p in .docx_marks_lines(x, j, where)) {
			taken <- x$taken_layer[[p]]
			usable <- if (free) taken == "" else nzchar(taken) & !stringr::str_detect(taken, paste0("[", x$set$side[j], "]")) & nchar(taken) < 2
			i <- which(x$layer[[p]] == x$set$v[j] & x$chars[[p]][x$layer[[p]]] == x$set$char[j] & usable)
			if (length(i) > 0) {
				x <- .docx_marks_claim(x, j, p, i[1], moved = FALSE)
				break
			}
		}
	}
	x
}

# A mark that does not stand in the column of its partner: when its row prints
# all its marks of that character itself, the one of its occurrence, else the
# nearest free one that keeps the order of the row.
.docx_marks_nearest <- function(x, where) {
	for (j in which(x$set$open)) {
		lines <- .docx_marks_lines(x, j, where)
		if (where == "own") {
			hits <- do.call(rbind, lapply(lines, function(p) {
				k <- which(x$chars[[p]][x$layer[[p]]] == x$set$char[j])
				if (length(k)) cbind(p, k)
			}))
			if (!is.null(hits) && nrow(hits) == x$set$of_char[j] && x$set$occurrence[j] <= nrow(hits)) {
				h <- hits[x$set$occurrence[j], ]
				if (x$taken_layer[[h[1]]][h[2]] == "") {
					x <- .docx_marks_claim(x, j, h[1], h[2], moved = TRUE)
					next
				}
			}
			lines <- lines[order(abs(lines - x$set$pv[j]))]
		}
		for (p in lines) {
			i <- which(x$chars[[p]][x$layer[[p]]] == x$set$char[j] & x$taken_layer[[p]] == "")
			i <- i[vapply(i, function(k) .docx_marks_in_order(x, j, p, x$layer[[p]][k]), logical(1))]
			if (length(i) == 0) next
			i <- i[which.min(abs(x$layer[[p]][i] - x$set$v[j]))]
			x <- .docx_marks_claim(x, j, p, i, moved = TRUE)
			break
		}
	}
	x
}

.docx_marks_in_order <- function(x, j, p, pos) {
	set <- x$set
	mine <- which(set$row == set$row[j] & !is.na(set$at_p))
	before <- mine[set$index[mine] < set$index[j]]
	after <- mine[set$index[mine] > set$index[j]]
	here <- p * 1e5 + pos
	all(set$at_p[before] * 1e5 + set$at_pos[before] < here) && all(set$at_p[after] * 1e5 + set$at_pos[after] > here)
}

.docx_marks_claim <- function(x, j, p, i, moved) {
	x$taken_layer[[p]][i] <- paste0(x$taken_layer[[p]][i], x$set$side[j])
	x$set$at_p[j] <- p
	x$set$at_pos[j] <- x$layer[[p]][i]
	x$set$open[j] <- FALSE
	kind <- if (identical(x$set$status[j], "no_match") && !x$point[p]) "without_partner" else if (moved && identical(x$set$status[j], "placed")) "not_in_column" else NA_character_
	if (!is.na(kind)) x$found[[length(x$found) + 1]] <- data.frame(p = p, pos = x$layer[[p]][i], kind = kind, stringsAsFactors = FALSE)
	x
}

# What no anchor took: a verbal mark is without partner; a layer mark has no
# place of its own (no time, no typed partner), the anchors of its kind without
# a column decide - a leading mark that needs no partner (flush_leading) is none.
.docx_marks_rest <- function(x, anchors, result) {
	pool <- if (is.null(anchors) || nrow(anchors) == 0) NULL else
		anchors[is.na(anchors$target_col) & anchors$status %in% c("no_match", "flush_leading") &
		        !(result$align_mode[anchors$row] %in% "point"), , drop = FALSE]
	for (p in seq_along(x$chars)) {
		left <- x$verbal[[p]][!x$taken_verbal[[p]]]
		if (length(left) > 0) x$found[[length(x$found) + 1]] <- data.frame(p = p, pos = left, kind = "without_partner", stringsAsFactors = FALSE)
		if (x$point[p]) next
		for (pos in x$layer[[p]][x$taken_layer[[p]] == ""]) {
			k <- if (is.null(pool)) integer(0) else which(pool$tierName == x$tier[p] & pool$char == x$chars[[p]][pos])
			if (length(k) > 0) {
				mine <- k[pool$row[k] == x$plan$row[p]]
				pick <- if (length(mine)) mine[1] else k[which.min(abs(pool$row[k] - x$plan$row[p]))]
				status <- pool$status[pick]
				pool <- pool[-pick, , drop = FALSE]
				if (identical(status, "flush_leading")) next
			}
			x$found[[length(x$found) + 1]] <- data.frame(p = p, pos = pos, kind = "without_partner", stringsAsFactors = FALSE)
		}
	}
	x
}
