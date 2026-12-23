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
.docx_add_line_rules <- function(paragraphs, line, style, rules, owners = NULL) {
	if ((length(rules) == 0 && is.null(owners)) || is.na(line) || !nzchar(line)) {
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
	if (all(is.na(owner)) && all(is.na(layer))) {
		return(.docx_par_add(paragraphs, line, style))
	}
	key <- paste(ifelse(is.na(owner), "", owner), ifelse(is.na(layer), "", layer))
	group <- cumsum(c(TRUE, key[-1] != key[-length(key)]))
	style_of_layer <- attr(owners, "styles")
	runs <- lapply(split(seq_along(chars), group), function(idx) {
		piece <- paste(chars[idx], collapse = "")
		i <- idx[1]
		if (is.na(owner[i]) && is.na(layer[i])) return(officer::ftext(piece))
		.docx_run_styled(paragraphs, piece, if (is.na(layer[i])) owner[i] else style_of_layer[[layer[i]]])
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
	if (length(base) > 0) direct[[base[[length(base)]]$style_id]] <- stated(base[[length(base)]]$bold, base[[length(base)]]$italic)
	none <- list(doc = doc, styles = NULL, direct = direct)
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
		}
		style_ids[tier] <- made[[key]]
	}
	xml2::write_xml(xml, file = styles_file)
	read_styles <- utils::getFromNamespace("read_docx_styles", "officer")
	doc$styles <- read_styles(doc$package_dir)
	list(doc = doc, styles = style_ids, direct = direct)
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

#' @exportS3Method officer::to_wml
to_wml.act_run_symbol <- function(x, add_ns = FALSE, ...) {
	props <- sprintf("<w:rStyle w:val=\"%s\"/>", x$style_id)
	if (!is.null(x$look$bold))   props <- c(props, sprintf("<w:b w:val=\"%s\"/>", if (isTRUE(x$look$bold)) "1" else "0"))
	if (!is.null(x$look$italic)) props <- c(props, sprintf("<w:i w:val=\"%s\"/>", if (isTRUE(x$look$italic)) "1" else "0"))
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
