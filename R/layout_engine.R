# ===== WRAP-AWARE ALIGNMENT ENGINE =====
# Token-based renderer for aligned print transcripts (GAT / Mondada score).
# The wrap decision is made BEFORE each token is written, so every written
# column is final. Developed and reviewed in _dev/new_docx_export/ (see the
# git history there for all design decisions and user rules).
#
# Public API (exported): helper_layout_render(), helper_layout_anchors(),
# helper_layout_bracket_pairs(), helper_layout_symbol_matches().
# Everything else in this file is internal.

# ======================================================================
# ==== source module: render_aligned.R ====

HARD_BREAK_CHAR <- "\u23ce"
# Internal stand-in for a GLUED SPACE: a keep-together character next to a
# space collapses with that space into this WORD character (no break, no
# fill insertion at its spot), printed as a plain space in the final lines.
# A keep-together character without adjacent space is dropped in prepare -
# the parts it joins simply become one word. Both happen BEFORE alignment,
# so no column ever shifts at render time.
KEEP_TOGETHER_CHAR <- "\ue000"
# Stands behind a part of a joined plain row while its rows are set: the
# separator of the style where another part follows in the row, nothing at
# the end of a row.
PART_BORDER_CHAR <- "\ue001"
# Keeps the first column of a line free whose line above ends with a latch
# sign: the second "=" comes there once the row is rendered.
LATCH_RESERVE_CHAR <- "\ue002"
# A description up to this many columns too long for the room between its two
# marks gets blanks instead of a second row (user 14.12.2026: three; with ten
# the talk of 402_009 line 03 was torn apart to spare one layer row).
SMALL_SHORTAGE_MAX <- 3L
# Mark identity: every matched boundary stands in the working text as a character of its own (.mark_places_enter).
# The first place character: U+E000 to U+E002 are control characters of the engine (KEEP_TOGETHER_CHAR ...).
MARK_PLACE_FIRST <- 0xE100L
# Rows of the rectangle a sign without a number asks for in a gloss or a
# translation (user 14.12.2026).
RECTANGLE_SIGN_LINES <- 3L

# ===== TOP LEVEL =====

# The layout of a table. With the option act.layout.parts.enabled it is set per part (SETTING PER PART, below).
align_and_render <- function(ann, text_body_width, arrow_mode = "stem",
                             verbal_align = TRUE, layout_mode = "gat",
                             symbol_merge = FALSE, time_tolerance = 0.5,
                             time_tolerance_point = 0.2,
                             min_description = 10L, lone_symbol_fill = 2L,
                             symbol_order = NULL, layer_order = NULL,
                             layer_rows = "person") {
	set <- if (isTRUE(getOption("act.layout.parts.enabled", TRUE))) .align_and_render_parts else .align_and_render_runs
	set(ann, text_body_width, arrow_mode = arrow_mode, verbal_align = verbal_align, layout_mode = layout_mode,
		symbol_merge = symbol_merge, time_tolerance = time_tolerance, time_tolerance_point = time_tolerance_point,
		min_description = min_description, lone_symbol_fill = lone_symbol_fill, symbol_order = symbol_order,
		layer_order = layer_order, layer_rows = layer_rows)
}

# The layout, set once with the rectangles of the joined plain rows and, where
# they tear a layer description, once without (the rule of today). A turn that
# is worse with the rectangles is set with the rule of today (user 08.12.2026;
# 212_001: the rectangles put "(2.3)" at the end of line 01 and tore
# "+accomodates blanket+" over two blocks).
.align_and_render_runs <- function(ann, text_body_width, arrow_mode = "stem",
                             verbal_align = TRUE, layout_mode = "gat",
                             symbol_merge = FALSE, time_tolerance = 0.5,
                             time_tolerance_point = 0.2,
                             min_description = 10L, lone_symbol_fill = 2L,
                             symbol_order = NULL, layer_order = NULL,
                             layer_rows = "person") {
	runs <- list()
	rect_off <- character(0)
	repeat {
		span <- if (identical(layout_mode, "mondada")) list(c(0, 47), c(47, 76), c(76, 95))[[length(runs) + 1L]] else c(0, 95)
		.layout_progress_span(span[1], span[2])
		runs[[length(runs) + 1L]] <- .align_and_render_once(
			ann, text_body_width, arrow_mode = arrow_mode, verbal_align = verbal_align,
			layout_mode = layout_mode, symbol_merge = symbol_merge,
			time_tolerance = time_tolerance, time_tolerance_point = time_tolerance_point,
			min_description = min_description, lone_symbol_fill = lone_symbol_fill,
			symbol_order = symbol_order, layer_order = layer_order, layer_rows = layer_rows,
			rect_off_start = rect_off)
		turns <- attr(runs[[1]], "rect_turns")
		if (length(turns) == 0L || length(runs) == 3L) return(runs[[length(runs)]])
		if (length(runs) == 1L) {
			# Without a torn description the second run is skipped for speed; a
			# lost partner without a tear stays unseen (PLAN_layer_fold_role.md).
			if (length(attr(runs[[1]], "rect_torn")) == 0L) return(runs[[1]])
			rect_off <- paste0(turns, ":*")
			next
		}
		# Worse means more torn descriptions than the rule of today: first those
		# whose text breaks, on a tie those torn at the fill only (706_002 turn 17:
		# 10 against 13, 22 lines less; user 08.12.2026).
		counts <- lapply(list(attr(runs[[1]], "rect_torn"), attr(runs[[2]], "rect_torn")), function(torn) {
			turn <- match(as.integer(stringr::str_extract(torn, "^[0-9]+")), turns)
			text <- stringr::str_detect(torn, "[|]text$")
			list(text = tabulate(turn[text], length(turns)), fill = tabulate(turn[!text], length(turns)))
		})
		# More marks without a partner is worse in any case: in 706_002 12-08b a
		# layer seam folded where the verbal row keeps two marks, the closing "+"
		# behind "E::So." read as opening, "+%" slid to the next line and five
		# marks lost their partner (PLAN_layer_fold_role.md). Counted are the marks
		# without a partner, not the paired ones: with the rectangle fewer marks
		# are doubled at line ends, and the paired count fell by two although no
		# mark lost its partner (706_002, measured 14.12.2026).
		unpaired <- lapply(runs[1:2], function(run) {
			specs <- do.call(rbind, lapply(run$anchor_specs, function(spec) {
				if (is.data.frame(spec) && nrow(spec) > 0L) spec[, c("source_row", "status"), drop = FALSE] else NULL
			}))
			if (is.null(specs)) return(integer(length(turns)))
			tabulate(match(specs$source_row[!specs$status %in% "placed"], turns), length(turns))
		})
		worse <- turns[unpaired[[1]] > unpaired[[2]] | counts[[1]]$text > counts[[2]]$text |
		               (counts[[1]]$text == counts[[2]]$text & counts[[1]]$fill > counts[[2]]$fill)]
		if (length(worse) == 0L) return(runs[[1]])
		if (all(turns %in% worse)) return(runs[[2]])
		rect_off <- c(attr(runs[[1]], "rect_off"), paste0(worse, ":*"))
	}
}

# Progress of one print for the display of a caller (.progress_callback_call):
# "Layout", 0 to 100, never backwards. The runs of a print share the bar: gat
# takes one run, Mondada up to three, and whether a further run follows is known
# only after the one before, so a run that is skipped lets the bar jump ahead
# (measured 14.12.2026: 15 / 7 / 3 of 25 Mondada prints took 1 / 2 / 3 runs).
# The console bars and the state of a bar that a caller runs around the print
# (helper_progress_set) are left alone. Without a callback nothing is counted.
.layout_progress_start <- function() {
	if (!exists("act.environment", mode = "environment")) return(invisible(NULL))
	act.environment$layout_progress <- if (is.function(act.environment$progress_callback)) list(from = 0, to = 0, at = -1L, sweeps = 0L) else NULL
	.layout_progress_at(0)
}

.layout_progress_span <- function(from, to) {
	if (!exists("act.environment", mode = "environment") || !is.list(act.environment$layout_progress)) return(invisible(NULL))
	if (!is.null(.PASS$part)) {
		from <- 95 * .PASS$part$span[1] + from * diff(.PASS$part$span)
		to <- 95 * .PASS$part$span[1] + to * diff(.PASS$part$span)
	}
	act.environment$layout_progress$from <- from
	act.environment$layout_progress$to <- to
	act.environment$layout_progress$sweeps <- 0L
	invisible(NULL)
}

# `share`: how much of the current span is done (0 to 1)
.layout_progress_at <- function(share) {
	if (!exists("act.environment", mode = "environment")) return(invisible(NULL))
	state <- act.environment$layout_progress
	if (!is.list(state)) return(invisible(NULL))
	at <- as.integer(floor(state$from + min(1, max(0, share)) * (state$to - state$from)))
	if (at <= state$at) return(invisible(NULL))
	act.environment$layout_progress$at <- at
	.progress_callback_call("Layout", at, 100L)
}

# One sweep over the turns (.render_main_positions). A run takes between 1 and
# some 300 sweeps (measured 14.12.2026: 1, 14, 67, 325) and nobody knows how
# many before it ends. So the sweeps fill 80 % of the run along n / (n + 20):
# the bar moves with every turn, slows down and never has to go back.
.layout_progress_sweep <- function(done) {
	if (!exists("act.environment", mode = "environment")) return(invisible(NULL))
	state <- act.environment$layout_progress
	if (!is.list(state)) return(invisible(NULL))
	if (done <= 0) {
		act.environment$layout_progress$sweeps <- state$sweeps + 1L
		return(invisible(NULL))
	}
	sweeps <- state$sweeps - 1L + min(1, done)
	.layout_progress_at(0.80 * sweeps / (sweeps + 20))
}

.layout_progress_end <- function() {
	.layout_progress_span(0, 100)
	.layout_progress_at(1)
}

.layout_progress_clear <- function() {
	if (exists("act.environment", mode = "environment")) act.environment$layout_progress <- NULL
	invisible(NULL)
}

# The time between two marks that are one moment: the seam of two annotations that follow each other, and two
# actions that begin or end together (the ONE value for the print and for the validation, user 29.12.2026).
.MARK_SEAM <- 0.02

# The text of an annotation with the mark `g` in the group of marks at its end, in front of the marks that stand there:
# the last mark of an annotation is its end, and a mark behind it took that place in time ('+(0.4) +' with the mark
# at the very end: the '+' lost the action that ends there to the '+' of the next annotation).
.mark_to_line_end <- function(text, g, marks) {
	graphemes <- helper_text_graphemes_split(stringr::str_trim(text, side = "right"))
	at <- length(graphemes)
	while (at > 0L && graphemes[at] %in% marks) at <- at - 1L
	paste(append(graphemes, g, after = at), collapse = "")
}

# The marks at the edge of an annotation are one group with the marks at the edge of the annotation that follows
# directly: what closes stands in front of the seam, what opens behind it (user 29.12.2026). A mark typed at the
# very start of an annotation (in front of its first word or pause) that only closes actions is printed at the end
# of the line before, so the new line begins with opening marks only (706_002: '+(0.4) +' / '+\u25a1%tOdas' prints
# '+(0.4) +\u25a1' and the action closes there with '->\u25a1'). Whether a mark closes comes from the pairing, so
# the pass is read once, the marks are moved in the text and the pass is read again. NULL: nothing to move.
# `skip`: rows whose marks stay (see .align_pass_head). The result names every moved pair, so that the caller can
# see whether the action still closes at the moved mark.
.closing_marks_before_seam <- function(ann, head, skip = integer(0)) {
	rows <- head$ann
	matches <- head$mm_matches
	if (is.null(matches) || nrow(matches) == 0L || is.null(rows)) return(NULL)
	marks <- head$mm_anchor_chars
	main_rows <- which(rows$is_main %in% TRUE)
	moves <- NULL
	for (x in setdiff(main_rows, skip)) {
		graphemes <- helper_text_graphemes_split(rows$content[x])
		run <- integer(0)
		for (k in seq_along(graphemes)) {
			if (graphemes[k] %in% marks) run <- c(run, k) else if (!stringr::str_detect(graphemes[k], "^\\s$")) break
		}
		if (length(run) == 0L || length(run) == sum(!stringr::str_detect(graphemes, "^\\s$"))) next
		before <- main_rows[main_rows != x & abs(rows$endsec[main_rows] - rows$startsec[x]) <= .MARK_SEAM &
		                    rows$startsec[main_rows] < rows$startsec[x]]
		before <- before[rows$tierName[before] == rows$tierName[x] |
		                 vapply(rows$content[before], .is_pause_only_content, logical(1), anchor_char_set = marks)]
		if (length(before) == 0L) next
		y <- before[order(rows$tierName[before] != rows$tierName[x])][1]
		raw_x <- which(ann$is_main %in% TRUE & ann$tierName == rows$tierName[x] & abs(ann$startsec - rows$startsec[x]) < 1e-6)
		raw_y <- which(ann$is_main %in% TRUE & ann$tierName == rows$tierName[y] & abs(ann$endsec - rows$endsec[y]) < 1e-6)
		if (length(raw_x) != 1L || length(raw_y) != 1L) next
		for (k in run) {
			g <- graphemes[k]
			if (g %in% head$point_chars) next
			number <- sum(graphemes[seq_len(k)] == g)
			pairs <- matches[matches$main_row == x & matches$char == g & matches$main_occurrence == number, , drop = FALSE]
			if (nrow(pairs) == 0L) next
			closes <- vapply(seq_len(nrow(pairs)), function(p) {
				layer <- .symbol_times_of(rows, pairs$layer_row[p], g)
				hit <- which(layer$occurrence == pairs$layer_occurrence[p])
				length(hit) == 1L && isTRUE(layer$trailing[hit]) && !isTRUE(layer$leading[hit]) &&
					!identical(rows$align_mode[pairs$layer_row[p]], "point")
			}, logical(1))
			if (!all(closes)) next
			typed <- helper_text_graphemes_split(ann$content[raw_x])
			at <- which(typed == g)
			words <- which(!(typed %in% marks) & !stringr::str_detect(typed, "^\\s$"))
			if (length(at) < number || length(words) == 0L || at[number] > words[1]) next
			ann$content[raw_x] <- paste(typed[-at[number]], collapse = "")
			ann$content[raw_y] <- .mark_to_line_end(ann$content[raw_y], g, marks)
			graphemes[k] <- " "
			moves <- rbind(moves, data.frame(from = x, to = y, layer_row = pairs$layer_row, layer_occurrence = pairs$layer_occurrence, char = g))
		}
	}
	if (is.null(moves)) NULL else list(ann = ann, moves = moves)
}

.align_pass_head <- function(ann, text_body_width, verbal_align, layout_mode, time_tolerance, rect_off_start) {
	head <- .align_pass_head_once(ann, text_body_width, verbal_align, layout_mode, time_tolerance, rect_off_start)
	moved <- .closing_marks_before_seam(ann, head)
	if (is.null(moved)) return(head)
	again <- .align_pass_head_once(moved$ann, text_body_width, verbal_align, layout_mode, time_tolerance, rect_off_start)
	# the time of a mark inside an annotation is read from its place in the text: a moved mark can lose its action to
	# another mark of the line ('(2.2)+%(0.4)%' with a second '+' at its end). Such a row keeps its marks as typed.
	kept <- paste(again$mm_matches$layer_row, again$mm_matches$layer_occurrence, again$mm_matches$char, again$mm_matches$main_row)
	lost <- !(paste(moved$moves$layer_row, moved$moves$layer_occurrence, moved$moves$char, moved$moves$to) %in% kept)
	if (!any(lost)) return(again)
	moved <- .closing_marks_before_seam(ann, head, skip = unique(moved$moves$from[lost]))
	if (is.null(moved)) return(head)
	.align_pass_head_once(moved$ann, text_body_width, verbal_align, layout_mode, time_tolerance, rect_off_start)
}

# The beginning of a pass: rows joined, bracket pairs, rectangles, the matching of the marks. It reads nothing but
# its arguments, so the passes of one call share it.
.align_pass_head_once <- function(ann, text_body_width, verbal_align, layout_mode, time_tolerance, rect_off_start) {
	mm_anchor_chars <- unique(unlist(
		lapply(ann$align_chars[!is.na(ann$align_chars)],
		       function(x) strsplit(x, "")[[1]])))
	# Picture marks fold under a stricter tolerance than gesture marks
	# (user decision 2026-08-17: stills 0.2 s, others 0.5 s).
	point_rows <- !is.na(ann$align_mode) & ann$align_mode == "point"
	point_chars <- unique(unlist(lapply(
		ann$align_chars[!is.na(ann$align_chars) & point_rows],
		function(x) strsplit(x, "")[[1]])))

	ann <- .typed_blanks_set(ann, mm_anchor_chars)

	if (identical(layout_mode, "mondada")) {
		ann <- concatenate_mondada_rows(ann, mm_anchor_chars,
		                                layer_seam = time_tolerance)
		main_fragment_starts <- attr(ann, "main_fragment_starts")
	} else {
		# every annotation begins a line of its own: a break typed at its edge is
		# done already, and it would hide a mark there from its partner
		# a layer that begins inside a verbal annotation keeps its break: the description starts its line there
		main_rows <- ann$is_main %in% TRUE
		with_verbal <- vapply(ann$startsec, function(s) any(abs(ann$startsec[main_rows] - s) < 0.001), logical(1))
		done <- main_rows | with_verbal
		ann$content[done] <- .edge_breaks_dropped(ann$content[done], mm_anchor_chars)
		# GAT exception (user decision 2026-08-17): consecutive verbal
		# annotations made of nothing but pauses and symbols share a line.
		ann <- concatenate_mondada_rows(ann, mm_anchor_chars,
		                                layer_seam = time_tolerance,
		                                pause_only = TRUE,
		                                pause_line_limit = text_body_width)
		main_fragment_starts <- attr(ann, "main_fragment_starts")
		# A joined pause run stays ONE line (user comment 205_005 GAT K1,
		# 2026-08-17): no wrapping, and - via the wrap flag - no break
		# hints and no unfold breaks either.
		pause_rows <- ann$is_main & vapply(ann$content,
			.is_pause_only_content, logical(1),
			anchor_char_set = mm_anchor_chars)
		ann$wrap[pause_rows] <- FALSE
	}

	pairs <- if (verbal_align) compute_bracket_pairs(ann) else
		data.frame(i_row = integer(0), i_occurrence = integer(0),
		           j_row = integer(0), j_occurrence = integer(0))
	flattened <- apply_double_bracket_flattening(ann, pairs)
	ann <- flattened$ann
	pairs <- flattened$pairs
	if (verbal_align) pairs <- rbind(pairs, .comment_bracket_pairs(ann, pairs))
	if (verbal_align) pairs <- .pairs_from_below_turned(ann, pairs, resolve_reference_main(ann))
	if (verbal_align && identical(layout_mode, "gat")) ann <- .third_speaker_behind_partner(ann, pairs)
	closing <- if (verbal_align) .closing_pairs(ann, pairs) else .closing_pairs_none()
	ann$room_waits <- seq_len(nrow(ann)) %in% attr(pairs, "room_waits")
	attr(pairs, "room_waits") <- NULL

	ref_main <- resolve_reference_main(ann)
	ann <- .rect_sign_to_utterances(ann, ref_main)
	rect_forced <- .rect_sign_keys(ann, forced = TRUE)
	ann <- .rect_sign_rows(ann, ref_main, rect_forced)
	rect_off_start <- c(.rect_off_but_forced(rect_off_start, rect_forced, ann), .rect_sign_keys(ann, forced = FALSE))
	mm_matches <- compute_mm_symbol_matches(ann, ref_main,
		tier_wide = TRUE, seam_tolerance = time_tolerance, time_guard = identical(layout_mode, "mondada"))
	ann_updated <- attr(mm_matches, "ann_updated")
	if (!is.null(ann_updated)) ann <- ann_updated
	mm_matches <- .overlap_open_to_turn(ann, mm_matches)
	ann$lead_first <- .leads_transcript(ann)
	list(ann = ann, mm_anchor_chars = mm_anchor_chars, point_chars = point_chars, main_fragment_starts = main_fragment_starts,
	     pairs = pairs, ref_main = ref_main, rect_forced = rect_forced, rect_off_start = rect_off_start, mm_matches = mm_matches, closing = closing)
}
.render_pass <- function(ann, text_body_width, arrow_mode = "stem",
                                   verbal_align = TRUE, layout_mode = "gat",
                                   symbol_merge = FALSE, time_tolerance = 0.5,
                                   time_tolerance_point = 0.2,
                                   min_description = 10L, lone_symbol_fill = 2L,
                                   symbol_order = NULL, layer_order = NULL,
                                   layer_rows = "person", rect_off_start = character(0),
                         asks = NULL) {
	if (!identical(arrow_mode, "space")) arrow_mode <- "stem"
	mondada <- identical(layout_mode, "mondada")
	.MARK$early_log <- NULL

	pass_head <- if (!is.null(.PASS$part)) .pass_part_pass_head(rect_off_start) else .pass_memo("head", list(ann, text_body_width, verbal_align, layout_mode, time_tolerance, rect_off_start),
		function() .align_pass_head(ann, text_body_width, verbal_align, layout_mode, time_tolerance, rect_off_start))
	ann <- pass_head$ann
	mm_anchor_chars <- pass_head$mm_anchor_chars
	point_chars <- pass_head$point_chars
	main_fragment_starts <- pass_head$main_fragment_starts
	pairs <- pass_head$pairs
	.PASS$pairs <- pairs
	on.exit(.PASS$pairs <- NULL, add = TRUE)
	closing <- if (is.null(pass_head$closing)) .closing_pairs_none() else pass_head$closing
	.PASS$closing <- closing
	on.exit(.PASS$closing <- NULL, add = TRUE)
	ref_main <- pass_head$ref_main
	rect_forced <- pass_head$rect_forced
	rect_off_start <- pass_head$rect_off_start
	mm_matches <- pass_head$mm_matches

	all_anchor_chars <- unique(c("[", mm_anchor_chars))
	# A line break the user typed at a mark holds for its partner too, and a mark
	# shared by two descriptions stands on both lines (user 16.12.2026).
	ann <- .search_overlap_edge_apply(ann, asks$bracket_breaks)
	typed_breaks <- .typed_breaks_at_marks(ann, mm_matches, all_anchor_chars)
	ann <- typed_breaks$ann
	mm_matches <- typed_breaks$mm
	# mark identity: every place the matching found gets its own character in the working text
	align_chars_typed <- ann$align_chars
	.MARK$kind <- NULL
	on.exit(rm(list = ls(.MARK), envir = .MARK), add = TRUE)
	anchor_chars_typed <- mm_anchor_chars
	placed <- .mark_places_enter(ann, mm_matches, mm_anchor_chars,
		tables = list(no_fold = typed_breaks$no_fold, done = typed_breaks$done))
	ann <- placed$ann
	mm_matches <- placed$mm
	typed_breaks$no_fold <- placed$tables$no_fold
	typed_breaks$done <- placed$tables$done
	.MARK$kind <- placed$kind
	mm_anchor_chars <- .mark_set_with_places(mm_anchor_chars)
	all_anchor_chars <- .mark_set_with_places(all_anchor_chars)
	point_chars <- .mark_set_with_places(point_chars)
	ann_base <- ann
	mm_matches_base <- mm_matches
	no_fold <- typed_breaks$no_fold
	unfold_rounds <- 0L
	merge_events <- NULL
	# A seam mark typed once that the layout puts at a line edge is split into
	# two marks and the layout made again (user GO 08.12.2026); a split whose
	# halves do not stay at the break is taken back on the frame without splits.
	seam_rounds <- 0L
	seam_done <- NULL
	seam_rejected <- character(0)
	ann_base_seamless <- ann_base
	mm_matches_seamless <- mm_matches_base
	# Marks typed twice that stay folded: unfolded, their closing half stood on
	# a line of nothing but pauses and its cluster (user rule R2, 09.12.2026).
	fold_kept <- NULL
	fold_rounds <- 0L
	late_rounds <- 0L
	# An utterance whose rectangle leaves marks alone on the line below is set
	# again with the rule of today ("main row:utterance", "main row:*" = the whole
	# turn; user 08.12.2026).
	rect_off <- rect_off_start
	rect_rounds <- 0L
	repeat {
	repeat {
	# the frame of the round: the marks as typed, each half of an unfolded mark with its own layer mark
	roles <- .unfold_roles(mm_matches_base, no_fold, ann_base)
	ann <- roles$ann
	mm_matches <- roles$mm
	ann_frame <- ann
	mm_frame <- mm_matches
	# the engine names every mark as it is printed; `fold` leads from the frame to the print
	fold <- NULL
	merge_events <- NULL
	if (isTRUE(symbol_merge) && length(mm_anchor_chars) > 0) {
		ann <- collapse_equivalent_layer_gaps(ann, mm_matches, mm_anchor_chars,
		                                      time_tolerance, point_chars,
		                                      time_tolerance_point)
		merged <- apply_symbol_merge(ann, mm_anchor_chars, mm_matches,
		                             time_tolerance, point_chars,
		                             time_tolerance_point, no_fold = roles$no_fold)
		ann <- merged$ann
		mm_matches <- merged$mm
		fold <- merged$fold
		merge_events <- merged$events
	}
	no_fold_now <- .no_fold_printed(roles$no_fold, fold)
	.MARK$folded <- .marks_folded(fold, which(ann$is_main %in% TRUE))

	ann <- apply_bracket_interna_padding(ann, pairs)
	ann <- apply_bracket_gap_padding(ann, pairs, text_body_width)
	ann <- apply_bracket_lead_padding(ann, pairs, text_body_width)
	if (!is.null(symbol_order) && length(mm_anchor_chars) > 0) {
		ann <- apply_cluster_symbol_order(ann, mm_matches, mm_anchor_chars, symbol_order,
		                                  point_chars, no_fold = no_fold_now,
		                                  layer_order = layer_order,
		                                  layer_rows = layer_rows)
	}
	if (length(mm_anchor_chars) > 0 && nrow(mm_matches) > 0) {
		ann <- apply_latch_mark_sides(ann, mm_matches, mm_anchor_chars, point_chars)
	}
	# Two passes over the MAIN rows: the first one only measures where the
	# symbols end up, the second one renders for real. Only with the
	# measured line/column of every symbol can we decide (a) where the
	# verbal line has to break early so a layer description keeps its
	# alignment, and (b) which spans really need widening - both depend on
	# the rendered layout, not on the raw text (user rules 2026-08-14).
	# The word carrying a symbol moves WITH its description: when a layer
	# annotation has to start in the next block, the verbal line breaks
	# before that word, so symbol and description stay together and keep
	# their alignment (user rule 2026-08-14). Iterative, because each break
	# shifts everything behind it.
	# A mark that would sit at the very end of a verbal line travels to the
	# start of the next line, so its description starts there with it. Then
	# the span widening runs on the new layout. Iterative, because moving a
	# mark shifts what follows.
	# Deliberately a SINGLE pass: moving a mark shifts everything behind it,
	# and chasing the follow-up cases would keep breaking lines until the
	# verbal text is shredded. Cases that only appear after this pass are
	# reported instead.
	# Order matters: widen FIRST, because that changes where the lines
	# break, and only then decide which mark really ends up at the very
	# edge and has to travel to the next line. Deciding it the other way
	# round moves marks that are nowhere near the edge in the final layout.
	preliminary <- NULL
	if (nrow(mm_matches) > 0) {
		preliminary <- .render_main_positions(ann, pairs, text_body_width,
		                                      ref_main, mm_matches, main_fragment_starts, arrow_mode,
		                                      all_anchor_chars, mondada = mondada)
		if (is.null(symbol_order)) {
			ann <- apply_cluster_close_open_reorder(ann, mm_matches, preliminary,
			                                        all_anchor_chars, time_tolerance,
			                                        point_chars, time_tolerance_point)
		}
		ann <- .apply_unfold_breaks(ann, no_fold_now, mm_matches,
		                            all_anchor_chars)
		ann$hanging_marks <- .main_hanging_marks(ann, setdiff(all_anchor_chars, "["))
		ann <- apply_mm_span_stretch(ann, mm_matches, all_anchor_chars, preliminary, text_body_width, early_off = asks$early_off)
		preliminary <- .render_main_positions(ann, pairs, text_body_width,
		                                      ref_main, mm_matches, main_fragment_starts, arrow_mode,
		                                      all_anchor_chars, mondada = mondada)
		ann <- apply_main_break_hints(ann, mm_matches, preliminary,
		                              text_body_width, min_description,
		                              anchor_chars = all_anchor_chars,
		                              closing_first = !is.null(symbol_order),
		                              mark_breaks = asks$mark_breaks, early_off = asks$early_off)
		# Moving a mark to the next line changes the spans around it, so the
		# widening has to run again on the new layout - otherwise the
		# description that just moved down has no room to reach its closing
		# symbol (user mock-up 2026-08-14). Widening itself shifts the line
		# breaks again, so this repeats until nothing changes: a span that got
		# too little room in one round is completed in the next.
		for (pass in seq_len(4L)) {
			preliminary <- .render_main_positions(ann, pairs, text_body_width,
			                                      ref_main, mm_matches, main_fragment_starts, arrow_mode,
			                                      all_anchor_chars, mondada = mondada)
			text_before <- ann$text
			ann <- apply_mm_span_stretch(ann, mm_matches, all_anchor_chars,
			                             preliminary, text_body_width, early_off = asks$early_off)
			if (identical(ann$text, text_before)) break
		}
	}
	ann <- .pass_part_hanging(ann, mm_matches, setdiff(all_anchor_chars, "["))
	# Room for the translations (user decision 2026-12-06): a part of a
	# joined plain row begins under the first text character of its
	# utterance. Where it would run into the next part the verbal line is
	# widened, and an utterance whose part does not fit behind its start
	# begins a new line. One change per pass, measured again each time.
	# Then the breaks inside runs of marks and pauses (P20, 08.12.2026), each
	# only on a layout the room for the translations has settled.
	plain_rows <- !is.null(ann$fragments) && !is.null(ann$text) &&
		any(ann$join %in% TRUE)
	run_rows <- nrow(mm_matches) > 0 && is.finite(text_body_width)
	if (plain_rows || run_rows) {
		# a long merged turn needs passes in proportion to its utterances: with
		# a fixed 12 the parts after the twelfth change were never placed (the
		# turn of TeaF in 406_002, glosses of 203_047, measured 2026-12-07)
		utterance_counts <- if (is.null(ann$fragments)) 0L else {
			vapply(ann$fragments, function(x) if (is.data.frame(x)) nrow(x) else 0L, integer(1))
		}
		passes <- 12L + 3L * max(c(0L, utterance_counts[ann$is_main %in% TRUE]))
		# two steps can undo each other for ever (203_047: a run break set, then
		# dropped as a break behind a lone word, 73 of 99 passes, 27 of 44 s,
		# measured 2026-12-15): a change back to a version already seen is not
		# made, so the print does not depend on the cap being odd or even
		seen_versions <- paste(ann$text, collapse = "\r")
		for (pass in seq_len(passes)) {
			measured <- .render_main_positions(ann, pairs, text_body_width,
			                                   ref_main, mm_matches, main_fragment_starts, arrow_mode,
			                                   all_anchor_chars, mondada = mondada)
			text_before <- ann$text
			ann_before <- ann
			if (plain_rows) {
				ann <- apply_plain_room(ann, measured, ref_main, text_body_width,
				                        mm_matches = mm_matches, anchor_chars = all_anchor_chars,
				                        closing_first = !is.null(symbol_order), rect_off = rect_off, mondada = mondada, pairs = pairs)
			}
			if (identical(ann$text, text_before)) {
				ann <- .drop_lone_word_breaks(ann, all_anchor_chars)
			}
			if (run_rows && identical(ann$text, text_before)) {
				ann <- .apply_run_breaks(ann, measured, mm_matches, all_anchor_chars, text_body_width,
					measure_row = function(tried, i) {
						.render_main_row(tried, i, measured, pairs, text_body_width,
						                 ref_main, mm_matches, main_fragment_starts, arrow_mode,
						                 all_anchor_chars, mondada = mondada)
					})
			}
			if (identical(ann$text, text_before)) break
			version <- paste(ann$text, collapse = "\r")
			if (version %in% seen_versions) {
				ann <- ann_before
				break
			}
			seen_versions <- c(seen_versions, version)
			preliminary <- NULL
		}
		if (is.null(preliminary) && nrow(mm_matches) > 0) {
			preliminary <- .render_main_positions(ann, pairs, text_body_width,
			                                      ref_main, mm_matches, main_fragment_starts, arrow_mode,
			                                      all_anchor_chars, mondada = mondada)
		}
	}
	# Unfold at break (user rule 2026-08-17): folded marks whose closing
	# description runs across a line break are split again - one repeat
	# with those folds vetoed, then the reorder pass distributes closing
	# and opening halves onto their lines.
	unfold_rounds <- unfold_rounds + 1L
	if (unfold_rounds >= 4L) break
	found <- .folds_across_break(ann, merge_events, mm_matches, fold,
	                             preliminary, all_anchor_chars)
	# named in the frame of the round; the table of the unfolded marks names them as the base frame does
	found <- .no_fold_rename(found, lapply(ann_frame$content, function(x) if (is.na(x)) character(0) else helper_text_graphemes_split(x)),
	                         lapply(ann_base$content, function(x) if (is.na(x)) character(0) else helper_text_graphemes_split(x)))
	if (!is.null(no_fold) && nrow(found) > 0) {
		seen <- paste(no_fold$row, no_fold$char, no_fold$occurrence)
		found <- found[!(paste(found$row, found$char, found$occurrence) %in%
		                 seen), , drop = FALSE]
	}
	if (!is.null(fold_kept) && nrow(found) > 0) {
		found <- found[!(paste(found$row, found$char, found$occurrence) %in%
		                 paste(fold_kept$row, fold_kept$char, fold_kept$occurrence)), , drop = FALSE]
	}
	if (nrow(found) == 0) break
	no_fold <- .no_fold_bind(no_fold, found)
	}
	# Only on the layout that stays: in an earlier round a closing half may
	# stand alone for a while and come back (206_003, "++(0.4)", 08.12.2026).
	if (nrow(mm_matches) > 0 && is.finite(text_body_width)) {
		for (pass in seq_len(4L)) {
			measured <- .render_main_positions(ann, pairs, text_body_width,
			                                   ref_main, mm_matches, main_fragment_starts, arrow_mode,
			                                   all_anchor_chars, mondada = mondada)
			text_before <- ann$text
			ann <- .drop_mark_only_breaks(ann, measured, all_anchor_chars,
			                              no_fold = no_fold_now)
			if (identical(ann$text, text_before)) break
		}
		for (pass in seq_len(8L)) {
			measured <- .render_main_positions(ann, pairs, text_body_width,
			                                   ref_main, mm_matches, main_fragment_starts, arrow_mode,
			                                   all_anchor_chars, mondada = mondada)
			text_before <- ann$text
			ann <- .drop_fill_before_closing(ann, measured, mm_matches, all_anchor_chars,
				measure_row = function(tried, i) {
					.render_main_row(tried, i, measured, pairs, text_body_width,
					                 ref_main, mm_matches, main_fragment_starts, arrow_mode,
					                 all_anchor_chars, mondada = mondada)
				})
			if (identical(ann$text, text_before)) break
		}
		for (pass in seq_len(4L)) {
			measured <- .render_main_positions(ann, pairs, text_body_width, ref_main, mm_matches,
			                                   main_fragment_starts, arrow_mode, all_anchor_chars, mondada = mondada)
			text_before <- ann$text
			ann <- .drop_stale_hint_breaks(ann, measured, all_anchor_chars, text_body_width, min_description)
			if (identical(ann$text, text_before)) break
		}
		# Rule 2.3 is asked once more on the layout that stays: the steps above
		# take back fill and breaks, and a description that then no longer fits
		# behind its mark was never asked again (12 of 48 test prints, measured
		# 13.12.2026). Each round: the early break, the widening, the room for the
		# translations (the widening takes their blanks away), then the nets that
		# keep a word or a mark from standing alone.
		for (again in seq_len(6L)) {
			text_start <- ann$text
			measured <- .render_main_positions(ann, pairs, text_body_width, ref_main, mm_matches, main_fragment_starts, arrow_mode, all_anchor_chars, mondada = mondada)
			ann <- apply_main_break_hints(ann, mm_matches, measured, text_body_width, min_description,
			                              anchor_chars = all_anchor_chars, closing_first = !is.null(symbol_order),
			                              mark_breaks = asks$mark_breaks, early_off = asks$early_off)
			for (pass in seq_len(4L)) {
				before <- ann$text
				measured <- .render_main_positions(ann, pairs, text_body_width, ref_main, mm_matches, main_fragment_starts, arrow_mode, all_anchor_chars, mondada = mondada)
				ann <- apply_mm_span_stretch(ann, mm_matches, all_anchor_chars, measured, text_body_width, early_off = asks$early_off)
				if (identical(ann$text, before)) break
			}
			# the widening is asked on this layout also when no early break came: the room for a translation began a line
			# further left, and two marks that were on two lines before now share one (203_047 '(.) el giRAR.')
			if (identical(ann$text, text_start)) break
			if (plain_rows) {
				for (pass in seq_len(12L)) {
					before <- ann$text
					measured <- .render_main_positions(ann, pairs, text_body_width, ref_main, mm_matches, main_fragment_starts,
						arrow_mode, all_anchor_chars, mondada = mondada)
					ann <- apply_plain_room(ann, measured, ref_main, text_body_width,
					                        mm_matches = mm_matches, anchor_chars = all_anchor_chars,
					                        closing_first = !is.null(symbol_order), rect_off = rect_off, mondada = mondada, pairs = pairs)
					if (identical(ann$text, before)) break
				}
			}
			ann <- .drop_lone_word_breaks(ann, all_anchor_chars)
			for (pass in seq_len(4L)) {
				before <- ann$text
				measured <- .render_main_positions(ann, pairs, text_body_width, ref_main, mm_matches, main_fragment_starts, arrow_mode, all_anchor_chars, mondada = mondada)
				ann <- .drop_mark_only_breaks(ann, measured, all_anchor_chars, no_fold = no_fold_now)
				if (identical(ann$text, before)) break
			}
		}
		# The fill in front of a closing mark (rule 3.6) is looked at after the
		# re-ask too: it left 22 blanks and a line of "|]" alone in 206_003.
		for (pass in seq_len(8L)) {
			measured <- .render_main_positions(ann, pairs, text_body_width,
			                                   ref_main, mm_matches, main_fragment_starts, arrow_mode,
			                                   all_anchor_chars, mondada = mondada)
			text_before <- ann$text
			ann <- .drop_fill_before_closing(ann, measured, mm_matches, all_anchor_chars,
				measure_row = function(tried, i) {
					.render_main_row(tried, i, measured, pairs, text_body_width,
					                 ref_main, mm_matches, main_fragment_starts, arrow_mode,
					                 all_anchor_chars, mondada = mondada)
				})
			if (identical(ann$text, text_before)) break
		}
		measured <- .render_main_positions(ann, pairs, text_body_width, ref_main, mm_matches, main_fragment_starts, arrow_mode, all_anchor_chars, mondada = mondada)
		ann <- .widen_small_shortage(ann, measured, mm_matches, all_anchor_chars, text_body_width,
			measure_row = function(tried, i) {
				.render_main_row(tried, i, measured, pairs, text_body_width, ref_main, mm_matches, main_fragment_starts, arrow_mode, all_anchor_chars, mondada = mondada)
			}, max_blanks = SMALL_SHORTAGE_MAX)
	}
	ann <- .search_shrink_apply(ann, all_anchor_chars, asks$fill_back)
	# the closing brackets of a pair stand in one column (user 30.12.2026): what widened the inside of one bracket since
	# the fill (room for a description or a translation) is given to its partner too
	if (verbal_align && nrow(pairs) > 0L) {
		measured <- .render_main_positions(ann, pairs, text_body_width, ref_main, mm_matches, main_fragment_starts, arrow_mode, all_anchor_chars, mondada = mondada)
		measure_row <- function(tried, i) {
			.render_main_row(tried, i, measured, pairs, text_body_width, ref_main, mm_matches, main_fragment_starts, arrow_mode, all_anchor_chars, mondada = mondada)
		}
		measure_all <- function(tried) .render_main_positions(tried, pairs, text_body_width, ref_main, mm_matches, main_fragment_starts, arrow_mode, all_anchor_chars, mondada = mondada)
		ann <- .bracket_keep_whole(ann, pairs, measured, measure_all)
		measured <- measure_all(ann)
		ann <- .follower_overwide_break(ann, pairs, measured, measure_all, text_body_width)
		measured <- measure_all(ann)
		ann <- .bracket_fill_again(ann, pairs, measured, measure_row)
	}
	# ... and a closing bracket whose opening one was not typed stands under the closing bracket of its partner
	if (verbal_align && nrow(closing) > 0L) {
		measure_all <- function(tried) .render_main_positions(tried, pairs, text_body_width, ref_main, mm_matches, main_fragment_starts, arrow_mode, all_anchor_chars, mondada = mondada)
		ann <- .closing_fill(ann, closing, measure_all(ann), measure_all, text_body_width)
	}
	# The early break is asked once more on the layout that stays (above), after the rounds that undo folds: a mark
	# folded from two typed ones that such a break brought to the start of a line stood once, and the description
	# that ends there ran on with an arrow (208_032 'aHI+? (-)' / '+cuando abren'). Asked again on this layout.
	if (late_rounds < 2L && nrow(mm_matches) > 0 && is.finite(text_body_width)) {
		measured <- .render_main_positions(ann, pairs, text_body_width, ref_main, mm_matches, main_fragment_starts, arrow_mode, all_anchor_chars, mondada = mondada)
		late <- .folds_across_break(ann, merge_events, mm_matches, fold, measured, all_anchor_chars)
		late <- .no_fold_rename(late, lapply(ann_frame$content, function(x) if (is.na(x)) character(0) else helper_text_graphemes_split(x)),
		                        lapply(ann_base$content, function(x) if (is.na(x)) character(0) else helper_text_graphemes_split(x)))
		known <- c(if (!is.null(no_fold)) paste(no_fold$row, no_fold$char, no_fold$occurrence),
		           if (!is.null(fold_kept)) paste(fold_kept$row, fold_kept$char, fold_kept$occurrence))
		late <- late[!(paste(late$row, late$char, late$occurrence) %in% known), , drop = FALSE]
		if (nrow(late) > 0L) {
			no_fold <- .no_fold_bind(no_fold, late)
			late_rounds <- late_rounds + 1L
			unfold_rounds <- 0L
			next
		}
	}
	seam_rerun <- FALSE
	if (nrow(mm_matches) > 0 && is.finite(text_body_width)) {
		measured <- .render_main_positions(ann, pairs, text_body_width,
		                                   ref_main, mm_matches, main_fragment_starts, arrow_mode,
		                                   all_anchor_chars, mondada = mondada)
		if (!is.null(seam_done) && nrow(seam_done) > 0) {
			bad <- .seam_splits_misplaced(seam_done, mm_matches_base, fold, measured,
			                              ann, all_anchor_chars)
			if (any(bad)) {
				seam_rejected <- c(seam_rejected, paste(seam_done$layer_row[bad], seam_done$char[bad],
				                                        seam_done$layer_close[bad]))
				seam_done <- seam_done[!bad, , drop = FALSE]
				rebuilt <- .seam_splits_rebuild(ann_base_seamless, mm_matches_seamless, seam_done,
				                                typed_breaks$no_fold)
				ann_base <- rebuilt$ann
				mm_matches_base <- rebuilt$mm
				no_fold <- rebuilt$no_fold
				fold_kept <- NULL
				seam_rerun <- TRUE
			}
		}
		if (!seam_rerun && seam_rounds < 3L) {
			single <- .seam_marks_twice(ann, ann_base, mm_matches_base, fold, measured, all_anchor_chars)
			for (s in seq_len(if (is.null(single)) 0L else nrow(single))) {
				d <- .seam_mark_twice(ann_base, mm_matches_base, single$layer_row[s], single$char[s], single$k[s])
				ann_base <- d$ann; mm_matches_base <- d$mm
				d <- .seam_mark_twice(ann_base_seamless, mm_matches_seamless, single$layer_row[s], single$char[s], single$k[s])
				ann_base_seamless <- d$ann; mm_matches_seamless <- d$mm
			}
			seams <- .seams_at_line_edge(ann, ann_base, mm_matches_base, fold, measured,
			                             all_anchor_chars)
			seams <- seams[!(paste(seams$layer_row, seams$char, seams$layer_close) %in% seam_rejected), ,
			               drop = FALSE]
			if (nrow(seams) > 0) {
				seam_done <- rbind(seam_done, seams[, c("row", "char", "layer_row", "layer_close"), drop = FALSE])
				# from the back, so that the occurrences still to split keep their numbers
				seams <- seams[order(seams$row, .mark_kind(seams$char),
				                     -.mark_places(lapply(ann_base$content, function(x) if (is.na(x)) character(0) else helper_text_graphemes_split(x)),
				                                   seams$row, seams$char, seams$occurrence)), , drop = FALSE]
				for (s in seq_len(nrow(seams))) {
					res <- .seam_split_apply(ann_base, mm_matches_base, no_fold, seams[s, , drop = FALSE])
					if (is.null(res)) next
					ann_base <- res$ann
					mm_matches_base <- res$mm
					no_fold <- res$no_fold
					fold_kept <- .no_fold_shift(fold_kept, seams$row[s], seams$char[s], seams$occurrence[s])
					seam_rerun <- TRUE
				}
			}
		}
	}
	if (seam_rerun) {
		seam_rounds <- seam_rounds + 1L
		unfold_rounds <- 0L
		next
	}
	if (!is.null(no_fold) && nrow(mm_matches) > 0 && is.finite(text_body_width) &&
	    fold_rounds < 3L) {
		seam_keys <- c(.seam_no_fold_keys(seam_done, mm_matches_base),
		               .seam_no_fold_keys(typed_breaks$done, mm_matches_base))
		alone <- .unfold_halves_alone(no_fold, measured, ann, fold,
		                              setdiff(all_anchor_chars, "["), skip = seam_keys)
		if (nrow(alone) > 0L) {
			fold_kept <- .no_fold_bind(fold_kept, alone)
			# the other unfolds were decided on a layout that goes: they are
			# found again on the new one ("(0.5)|+" alone, 402_009)
			no_fold <- no_fold[paste(no_fold$row, no_fold$char, no_fold$occurrence) %in% seam_keys, ,
			                   drop = FALSE]
			if (nrow(no_fold) == 0) no_fold <- NULL
			fold_rounds <- fold_rounds + 1L
			unfold_rounds <- 0L
			next
		}
	}
	# Checked on the layout that stays, after the lines of marks only are
	# dropped: on an earlier layout it took the rectangles of 12-08b too. The
	# whole layout is made again from the start, with those utterances off.
	if (nrow(mm_matches) > 0 && is.finite(text_body_width) && rect_rounds < 3L) {
		# a rectangle the sign asks for is not taken back
		lonely <- setdiff(.plain_rect_lonely_parts(ann, measured, ref_main, rect_off, text_body_width), rect_forced)
		if (length(lonely) > 0L) {
			rect_off <- c(rect_off, lonely)
			rect_rounds <- rect_rounds + 1L
			ann_base <- ann_base_seamless
			mm_matches_base <- mm_matches_seamless
			no_fold <- typed_breaks$no_fold
			fold_kept <- NULL
			fold_rounds <- 0L
			seam_done <- NULL
			seam_rejected <- character(0)
			seam_rounds <- 0L
			unfold_rounds <- 0L
			next
		}
	}
	break
	}

	ann <- .edge_blanks_back(ann)
	rendered_cache <- vector("list", nrow(ann))
	rendered_lines <- vector("list", nrow(ann))
	plain_targets  <- vector("list", nrow(ann))
	anchor_specs   <- vector("list", nrow(ann))
	lead_lines     <- vector("list", nrow(ann))
	hang_lines     <- vector("list", nrow(ann))
	wrap_lines     <- vector("list", nrow(ann))
	report_rows    <- vector("list", nrow(ann))
	warning_list   <- list()

	row_index <- seq_len(nrow(ann))
	process_key <- pmax(row_index, ifelse(is.na(ref_main), row_index, ref_main))
	if (nrow(mm_matches) > 0) {
		for (layer_row in unique(mm_matches$layer_row)) {
			latest_source <- max(mm_matches$main_row[mm_matches$layer_row == layer_row])
			process_key[layer_row] <- max(process_key[layer_row], latest_source)
		}
	}
	process_order <- order(process_key, !ann$is_main, row_index)

	rows_done <- 0L
	render_row <- function(i) {
		rows_done <<- rows_done + 1L
		.layout_progress_at(0.80 + 0.20 * rows_done / nrow(ann))
		text_indent <- 0L
		if (!is.null(ann$indent_mode) && !is.na(ann$indent_mode[i]) &&
		    identical(ann$indent_mode[i], "text")) {
			# (a blank typed in front of the text is no indent: ' Betina' stood one column right of 'beTIna;', 203_049)
			ann$text[i] <<- stringr::str_remove(ann$text[i], "^\\s+")
			unindented <- nchar(ann$text[i])
			ann$text[i] <<- apply_text_indent(ann, i, rendered_cache, ref_main)
			text_indent <- nchar(ann$text[i]) - unindented
		}
		# a wrapped rest of such a row stays in its column (P18b, 08.12.2026;
		# until then it went back to the left text edge)
		prefix_cont_i <- paste0(ann$prefix_cont[i], strrep(" ", max(0L, text_indent)))
		anchor_info <- compute_anchors(ann, i, rendered_cache, pairs,
		                               text_body_width, ref_main, mm_matches,
		                               main_fragment_starts)
		anchor_specs[[i]] <<- anchor_info$anchors
		if (length(anchor_info$warnings) > 0) {
			warning_list <<- c(warning_list, anchor_info$warnings)
		}
		has_anchor_target <- nrow(anchor_info$anchors) > 0 &&
			any(!is.na(anchor_info$anchors$target_col))
		if (!has_anchor_target && isTRUE(ann$is_main[i])) {
			ann$text[i] <<- apply_speaker_continuation(ann, i, rendered_lines, if (isTRUE(ann$wrap[i])) text_body_width else Inf)
		}
		if (has_anchor_target && isTRUE(ann$is_main[i]) && is.finite(text_body_width)) {
			ann$text[i] <<- .bracket_break_with_partner(ann$text[i], anchor_info$anchors, rendered_lines)
		}
		width_i <- if (isTRUE(ann$wrap[i])) text_body_width else Inf
		# A gesture counts as "started earlier" either by its time stamp or
		# by the Mondada marker ">>" (annotation cut off at the excerpt
		# boundary, so the times cannot show it).
		lead_allowed <- !isTRUE(ann$is_main[i]) && !is.na(ref_main[i]) &&
			(ann$startsec[i] < ann$startsec[ref_main[i]] - 0.02 ||
			 stringr::str_detect(stringr::str_trim(ann$content[i]), "^>>"))
		# A row that leads the transcript starts UNDER the first verbal line
		# (user decision E6, 2026-12-06). With its first mark on that line
		# there is no line above: the verbal line makes the room
		# (apply_mm_span_stretch). With the mark further down the line above
		# stays and the interleaver sorts it under the first verbal line -
		# also when the description would fit in front of its mark: the
		# action runs from the first line on (`lead_force`).
		lead_force <- lead_allowed && isTRUE(ann$lead_first[i])
		if (lead_force) {
			targeted <- anchor_info$anchors[
				!is.na(anchor_info$anchors$target_col), , drop = FALSE]
			if (nrow(targeted) > 0 &&
			    isTRUE(targeted$source_row[1] == .pass_part_first_main(ann)) &&
			    isTRUE(targeted$target_line[1] == 1L)) {
				lead_allowed <- FALSE
			}
		}
		started <- .plain_start_lines(ann, i, ref_main, rendered_cache, width_i,
		                              single = identical(layout_mode, "mondada"), rect_off = rect_off)
		if (!is.null(started)) {
			# the frame of a rendered row (placements, lead lines), the lines
			# come from the parts
			result <- render_annotation_tokens(
				text          = "",
				anchors       = anchor_info$anchors,
				width         = Inf,
				prefix_first  = ann$prefix_cont[i],
				prefix_cont   = ann$prefix_cont[i],
				arrow_mode    = arrow_mode,
				pair_mode     = FALSE,
				lead_allowed  = FALSE,
				min_description = min_description, mondada = mondada)
			result$lines <- started$lines
			plain_targets[[i]] <<- started$targets
		} else {
			anchors_i <- anchor_info$anchors
			if (!isTRUE(ann$is_main[i])) {
				anchors_i$line_start <- .anchors_line_start(anchors_i, rendered_cache, ann)
			}
			set <- function(start_col = NULL) {
				for (latch_try in c(TRUE, FALSE)) {
					result <- render_annotation_tokens(
						text          = ann$text[i],
						anchors       = anchors_i,
						width         = width_i,
						prefix_first  = ann$prefix_first[i],
						prefix_cont   = prefix_cont_i,
						arrow_mode    = arrow_mode,
						pair_mode     = identical(ann$align_mode[i], "bracket"),
						lead_allowed  = lead_allowed,
						lead_force    = lead_force && lead_allowed,
						min_description = min_description,
						latch_reserve = latch_try && isTRUE(ann$is_main[i]),
						rect_directives = if (is.null(ann$rect_directives)) NULL else ann$rect_directives[[i]]
					, mondada = mondada, start_col = start_col)
					if (!latch_try || !isTRUE(ann$is_main[i]) ||
					    !.latch_reserve_harms(result$lines, nchar(prefix_cont_i), all_anchor_chars)) break
				}
				if (isTRUE(ann$is_main[i])) {
					result$lines <- .latch_reserve_resolve(result$lines, nchar(ann$prefix_cont[i]))
					result$lines <- .collapse_latch_in_lines(result$lines,
					                                         all_anchor_chars)
					result$lines <- .keep_marks_on_words(
						result$lines, setdiff(all_anchor_chars, "["),
						nchar(ann$prefix_cont[i]),
						if (is.null(ann$hanging_marks)) NULL else ann$hanging_marks[[i]])
					result$lines <- .drop_space_after_leading_mark(
						result$lines, all_anchor_chars, nchar(ann$prefix_cont[i]), width = width_i)
					result$lines <- .duplicate_latch_at_break(
						result$lines, nchar(ann$prefix_cont[i]), width_i)
				}
				result
			}
			result <- set()
			# (as in .render_main_row_work(): the row with a closing bracket alone begins further right)
			shift <- if (isTRUE(ann$is_main[i])) .closing_shift(ann, i, rendered_cache, result$lines) else NA_integer_
			if (!is.na(shift) && shift > 0L) {
				tried <- set(nchar(ann$prefix_first[i]) + 1L + shift)
				if (identical(.closing_shift(ann, i, rendered_cache, tried$lines, given = shift), 0L) && length(tried$lines) <= length(result$lines) + 1L && !any(nchar(tried$lines, type = "width") > width_i)) result <- tried
			}
		}
		result$lines <- gsub(KEEP_TOGETHER_CHAR, " ", result$lines,
		                     fixed = TRUE)
		rendered_lines[[i]] <<- result$lines
		lead_lines[[i]] <<- result$lead_lines
		hang_lines[[i]] <<- if (is.null(result$hang_lines)) integer(0) else result$hang_lines
		wrap_lines[[i]] <<- if (is.null(result$wrap_lines)) integer(0) else result$wrap_lines
		if (!is.null(result$moved_anchors) && nrow(anchor_specs[[i]]) > 0) {
			for (m in seq_len(nrow(result$moved_anchors))) {
				hit <- anchor_specs[[i]]$char == result$moved_anchors$char[m] &
					anchor_specs[[i]]$occurrence == result$moved_anchors$occurrence[m]
				anchor_specs[[i]]$target_line[hit] <<-
					anchor_specs[[i]]$target_line[hit] + 1L
			}
		}
		# (the report of a row is the one of its latest setting)
		report_rows[i] <<- list(NULL)
		if (nrow(result$placements) > 0) {
			result$placements$row <- i
			report_rows[[i]] <<- result$placements
		}
		rendered_cache[[i]] <<- list(
			lines     = result$lines,
			positions = extract_anchor_positions(result$lines, all_anchor_chars)
		)
	}

	# MAIN rows first, then the close-bracket alignment that may still
	# shift whole main lines, and only THEN the layer rows: their anchors
	# have to measure the FINAL main layout, otherwise every mark under a
	# bracket-shifted line is off by the shift (user comment 207_024 K0,
	# 2026-08-17).
	# A row set under its counterpart that runs beyond the edge on the finished main layout: the row above
	# breaks in front of the word with the bracket (also behind a latch sign) and the main rows are set again.
	# A break that does not bring the row inside the edge is taken back (user 23.12.2026, 1206_010 line 34).
	main_order <- process_order[ann$is_main[process_order]]
	text_given <- ann$text
	room_tried <- character(0)
	room_closed <- integer(0)
	room_pending <- NULL
	layer_order <- process_order[!ann$is_main[process_order]]
	edge_tried <- character(0)
	edge_pending <- NULL
	# after a break for a bracket that stood alone the rows above the broken row stay as they are set: set again,
	# they met the old positions of the rows below them and a row far above changed (nccsp25_001 line 15)
	main_from <- 1L
	forward_set <- integer(0)
	# (rule 10, below: the pass is set again from here with breaks more in the texts it began with)
	torn_tried <- .PASS$memo$torn_in_vain
	torn_first <- FALSE
	torn_tries <- 0L
	torn_pending <- NULL
	torn_text <- text_given
	pass_start <- .pass_state_keep(environment(), leave = c("pass_start", "kept"))
	repeat {
		for (p in seq_along(main_order)) {
			if (p < main_from) next
			render_row(main_order[p])
		}
		main_from <- 1L
		# A bracket whose only counterpart stands in a row further down is set before that row: where the counterpart
		# came to stand further right (it answers a third row there), the row is set once more on the finished rows
		# and its bracket goes under it ("[[AH;]]" stood twelve columns left of "ami[go ]", BOL SoniaYJanette).
		if (nrow(pairs) > 0 && is.finite(text_body_width)) {
			col_of <- function(row, occurrence) {
				at <- rendered_cache[[row]]$positions
				if (is.null(at)) return(NA_integer_)
				c(at$col[at$char == "[" & at$occurrence == occurrence], NA_integer_)[1]
			}
			for (p in seq_along(main_order)) {
				i <- main_order[p]
				if (i %in% forward_set) next
				mine <- rbind(data.frame(own = pairs$i_occurrence[pairs$i_row == i], row = pairs$j_row[pairs$i_row == i], occurrence = pairs$j_occurrence[pairs$i_row == i]),
					data.frame(own = pairs$j_occurrence[pairs$j_row == i], row = pairs$i_row[pairs$j_row == i], occurrence = pairs$i_occurrence[pairs$j_row == i]))
				if (nrow(mine) == 0L) next
				above <- mine$row %in% main_order[seq_len(p - 1L)]
				for (own in setdiff(mine$own[!above], mine$own[above])) {
					partner <- mine[mine$own == own & mine$row %in% main_order, , drop = FALSE]
					far <- vapply(seq_len(nrow(partner)), function(q) col_of(partner$row[q], partner$occurrence[q]), integer(1))
					if (any(far > col_of(i, own), na.rm = TRUE)) {
						forward_set <- c(forward_set, i)
						render_row(i)
						break
					}
					# The same where the row follows the bracket of the row further down (the pair runs from below), that bracket
					# stands further left and the row goes on behind the line of its own bracket: the partner cannot stand under
					# the bracket there. The row had no anchor at its first setting; set again, it breaks in front of its bracket
					# (203_049 '[no impor]ta en qu\u00e9' / 'PIE.' above 'es [LIbre.]'). Kept only where the bracket then stands on
					# the last line of the row, in the column of its partner.
					line_of <- function(row, occurrence) {
						at <- rendered_cache[[row]]$positions
						c(at$line[at$char == "[" & at$occurrence == occurrence], NA_integer_)[1]
					}
					if (any(far < col_of(i, own), na.rm = TRUE) && any(pairs$j_row == i & pairs$j_occurrence == own & pairs$i_row %in% partner$row) &&
					    isTRUE(line_of(i, own) < length(rendered_lines[[i]]))) {
						before <- list(text = ann$text[i], lines = rendered_lines[[i]], cache = rendered_cache[[i]], specs = anchor_specs[[i]],
						               plain = plain_targets[[i]], lead = lead_lines[[i]], hang = hang_lines[[i]], wrap = wrap_lines[[i]],
						               reports = report_rows[[i]], warnings = warning_list)
						render_row(i)
						if (!isTRUE(line_of(i, own) == length(rendered_lines[[i]])) || !isTRUE(col_of(i, own) %in% far)) {
							ann$text[i] <- before$text
							rendered_lines[i] <- list(before$lines); rendered_cache[i] <- list(before$cache); anchor_specs[i] <- list(before$specs)
							plain_targets[i] <- list(before$plain); lead_lines[i] <- list(before$lead); hang_lines[i] <- list(before$hang)
							wrap_lines[i] <- list(before$wrap); report_rows[i] <- list(before$reports); warning_list <- before$warnings
						} else {
							forward_set <- c(forward_set, i)
							break
						}
					}
				}
			}
		}
		if (nrow(pairs) > 0) {
			rendered_lines <- align_close_bracket_lines(ann, rendered_lines, pairs,
			                                            text_body_width)
			for (i in which(ann$is_main)) {
				if (is.null(rendered_cache[[i]])) next
				rendered_cache[[i]] <- list(
					lines     = rendered_lines[[i]],
					positions = extract_anchor_positions(rendered_lines[[i]],
					                                     all_anchor_chars))
			}
		}
		if (!is.finite(text_body_width)) {
			# no edge, no net: the layer rows are set once (left out, a print without width limit lost them)
			for (i in layer_order) render_row(i)
			break
		}
		# a row whose opening bracket stands alone at the end of a line asks like a row beyond the edge: its
		# bracket was set under a counterpart so far right that the word in it went down (nccsp25_001 line 48)
		wide <- function(i) any(nchar(rendered_lines[[i]]) > text_body_width) || .bracket_torn(rendered_lines[[i]])
		change <- NULL
		torn_change <- FALSE
		if (!is.null(room_pending)) {
			if (wide(room_pending$i)) {
				torn_change <- isTRUE(room_pending$torn)
				change <- list(row = room_pending$row, text = room_pending$text)
				# the row may ask again with its next bracket; a place tried is not tried twice
			}
			room_pending <- NULL
		}
		if (is.null(change) && length(room_tried) < 12L) {
			for (i in setdiff(main_order, room_closed)) {
				if (!wide(i)) next
				back <- .partner_room_break(ann, i, anchor_specs, rendered_lines, text_given, text_body_width, room_tried,
				                            marks = setdiff(all_anchor_chars, "["), mondada = mondada)
				if (is.null(back)) { room_closed <- c(room_closed, i); next }
				room_tried <- c(room_tried, back$key)
				torn_change <- !any(nchar(rendered_lines[[i]]) > text_body_width)
				room_pending <- list(i = i, row = back$row, text = text_given[back$row], torn = torn_change)
				change <- back
				break
			}
		}
		if (!is.null(change)) {
			text_given[change$row] <- change$text
			# The rows above the broken row stay as they are set, the rows from it on are set as at their first setting:
			# what they left behind is taken away. Set again on it, a row met the old places of the rows below it and
			# took another form, though nothing had changed for it (203_049: a break in row 47 moved '[YA;]' of row 34
			# to a line of its own).
			main_from <- match(change$row, main_order)
			again <- main_order[main_from:length(main_order)]
			# (their working text as well: the rows above keep the text their lines were set from)
			ann$text[again] <- text_given[again]
			rendered_cache[again] <- list(NULL)
			forward_set <- setdiff(forward_set, again)
			report_rows[again] <- list(NULL)
			next
		}
		# The layer rows are set on the finished main layout. A description that still runs beyond the edge there
		# (its mark moved after the break rule was asked: room for glosses, a mark the verbal line lacks) makes the
		# verbal line break in front of its mark, and everything is set again; a break without gain is taken back.
		for (i in layer_order) render_row(i)
		wide_lines <- sum(vapply(rendered_lines, function(l) sum(nchar(l) > text_body_width), integer(1)))
		if (!is.null(edge_pending)) {
			if (wide_lines >= edge_pending$wide) change <- list(row = edge_pending$row, text = edge_pending$text)
			edge_pending <- NULL
		}
		if (is.null(change) && wide_lines > 0L && length(edge_tried) < 12L) {
			back <- .description_edge_break(ann, layer_order, rendered_lines, rendered_cache, anchor_specs, text_given,
			                                text_body_width, edge_tried, all_anchor_chars)
			if (!is.null(back)) {
				edge_tried <- c(edge_tried, back$key)
				edge_pending <- list(row = back$row, text = text_given[back$row], wide = wide_lines)
				change <- back
			}
		}
		# Rule 10: the row of another speaker stands under the line that holds its bracket. An annotation that begins on
		# that line and ends on a later one is torn around that row ("al" / ROB / "PAvo;"): the line breaks in front of
		# the annotation instead - a break in front of an annotation is always allowed. Asked on the finished print:
		# the breaks are written into the texts the pass began with and the pass is set anew, as for breaks that were
		# typed - first all of them at once, and one at a time where that does not hold. Breaks are taken back - the
		# print is then the one from before, kept whole - where an annotation they were set for is torn all the same,
		# where another one is torn now, where they tear an annotation of the other speaker over two lines of this
		# row, and where a description comes to stand on more rows than before. A break taken back is not tried again
		# in the later passes of the print (each try sets the whole pass: 208_005 took four times as long).
		if (is.null(change)) {
			torn_now <- .annotations_torn(ann, main_order, anchor_specs, rendered_lines)
			if (!is.null(torn_pending)) {
				places <- paste(torn_now$row, torn_now$fragment)
				still <- torn_pending$places %in% places
				in_vain <- any(still) || !all(places %in% torn_pending$before) ||
					.annotations_over_lines(ann, main_order, anchor_specs) > torn_pending$over ||
					.layer_text_rows(ann, layer_order, rendered_lines) > torn_pending$rows ||
					(torn_pending$strict && sum(lengths(rendered_lines[main_order])) > torn_pending$lines)
				if (in_vain) {
					# (`kept` is no part of what it holds: what is read after going back stands in it)
					kept <- c(torn_pending$kept, list(keys = torn_pending$keys, still = still, tries = torn_tries))
					.pass_state_restore(environment(), kept)
					torn_tries <- kept$tries
					# of several breaks those are in vain whose annotations are torn all the same; with none of these, one of
					# them does harm elsewhere and they are tried one at a time
					failed <- if (length(kept$keys) == 1L) kept$keys else kept$keys[kept$still]
					if (length(failed) > 0L) {
						torn_tried <- c(torn_tried, failed)
						if (!is.null(.PASS$memo)) assign("torn_in_vain", torn_tried, envir = .PASS$memo)
					} else {
						torn_first <- TRUE
					}
					torn_now <- .annotations_torn(ann, main_order, anchor_specs, rendered_lines)
				}
				torn_pending <- NULL
			}
			torn <- if (torn_tries < 16L) {
				.annotation_torn_breaks(ann, torn_now, torn_text, torn_tried, text_body_width, first = torn_first)
			}
			if (!is.null(torn)) {
				kept <- .pass_state_keep(environment(), leave = c("pass_start", "kept"))
				measures <- list(before = paste(torn_now$row, torn_now$fragment),
					over = .annotations_over_lines(ann, main_order, anchor_specs),
					rows = .layer_text_rows(ann, layer_order, rendered_lines), lines = sum(lengths(rendered_lines[main_order])),
					strict = isTRUE(torn$strict))
				.pass_state_restore(environment(), pass_start)
				torn_tried <- kept$values$torn_tried
				torn_first <- kept$values$torn_first
				torn_tries <- kept$values$torn_tries + 1L
				torn_text <- torn$text
				torn_pending <- c(list(keys = torn$keys, places = torn$places, kept = kept), measures)
				text_given <- torn_text
				ann$text[main_order] <- text_given[main_order]
				next
			}
		}
		if (is.null(change)) break
		text_given[change$row] <- change$text
		ann$text <- text_given
	}

	early_found <- .search_early_break_find(.MARK$early_log, rendered_cache, ann, all_anchor_chars, text_body_width)
	ann$rendered_lines <- rendered_lines
	ann$plain_line_targets <- plain_targets
	ann$anchor_specs <- anchor_specs
	ann$lead_lines <- lead_lines
	ann$hang_lines <- hang_lines
	ann$wrap_lines <- wrap_lines
	report_so_far <- do.call(rbind, report_rows[process_order[order(!ann$is_main[process_order])]])
	indented <- apply_indent_alignment(ann, report_so_far, all_anchor_chars,
	                                   text_body_width)
	ann <- indented$ann
	if (!is.null(report_so_far)) report_so_far <- indented$report
	ann <- .pad_lone_symbol_lines(ann, all_anchor_chars, lone_symbol_fill, text_body_width)
	ann <- .last_word_down_after_shift(ann, text_body_width)
	# Both steps above can shift a verbal line to the right; the rows with
	# anchors move with it, the joined plain rows (translation, gloss) have
	# none and were set on the line before the shift: they are set again on
	# the final line (212_001 line 02: 7 columns too early, measured
	# 2026-12-07).
	for (i in which(!ann$is_main & !is.na(ref_main))) {
		main_row <- ref_main[i]
		if (identical(ann$rendered_lines[[main_row]], rendered_lines[[main_row]])) next
		final_cache <- list()
		final_cache[[main_row]] <- list(lines = ann$rendered_lines[[main_row]])
		length(final_cache) <- nrow(ann)
		started <- .plain_start_lines(ann, i, ref_main, final_cache,
		                              if (isTRUE(ann$wrap[i])) text_body_width else Inf,
		                              single = identical(layout_mode, "mondada"), rect_off = rect_off)
		if (is.null(started)) next
		ann$rendered_lines[[i]] <- gsub(KEEP_TOGETHER_CHAR, " ", started$lines, fixed = TRUE)
		ann$plain_line_targets[[i]] <- started$targets
	}
	attr(ann, "anchor_report") <- if (!is.null(report_so_far)) {
		report_so_far
	} else {
		data.frame(char = character(0), occurrence = integer(0),
		           target_col = integer(0), placed_col = integer(0),
		           degraded = logical(0), note = character(0),
		           row = integer(0))
	}
	# Final truth: an anchor sitting on its target column is not degraded,
	# no matter what happened on the way there (indent, widening, moves).
	report_final <- attr(ann, "anchor_report")
	if (!is.null(report_final) && nrow(report_final) > 0) {
		on_target <- !is.na(report_final$target_col) &
			!is.na(report_final$placed_col) &
			report_final$placed_col == report_final$target_col &
			report_final$note != "moved_to_next_line"
		report_final$degraded[on_target] <- FALSE
		report_final$note[on_target & report_final$note == "not_at_target"] <- ""
		attr(ann, "anchor_report") <- report_final
	}
	# (the room a row made for a closing bracket below is a value of the pass, no column of the result)
	ann$close_lead <- NULL
	attr(ann, "render_warnings") <- warning_list
	attr(ann, "bracket_pairs") <- pairs
	attr(ann, "mm_matches") <- mm_matches
	attr(ann, "merge_events") <- merge_events
	attr(ann, "ref_main") <- ref_main
	attr(ann, "cluster_splits") <- attr(mm_matches, "cluster_splits")
	rect_turns <- .plain_rect_turns(ann, ref_main, text_body_width)
	attr(ann, "rect_turns") <- rect_turns[!paste0(rect_turns, ":*") %in% rect_off]
	attr(ann, "rect_off") <- rect_off
	attr(ann, "rect_torn") <- .plain_rect_torn(ann_frame, rendered_cache, mm_frame, fold, rect_turns, text_body_width)
	left <- .mark_places_leave(ann, ann_frame, mm_frame, fold, .MARK$kind, align_chars_typed, anchor_chars_typed)
	attr(left, "early_found") <- early_found
	left
}

# ===== SETTING PER PART =====
# A print falls into parts: sets of rows that no rule of the pass ties to a row outside (.pass_part_edges()). With
# the option act.layout.parts.enabled the beginning of the pass (.align_pass_head(): rows joined, bracket pairs,
# matching of the marks) runs once over the whole table; the runs, the searches and the passes run per part, on the
# rows of the part alone, and the results are put together (.pass_part_join()). Without the option none of this
# runs. How to read it:
#   .align_and_render_parts()   the whole way: head, parts, one .align_and_render_runs() per part, join, check
#   .pass_part_edges()          the ONE place that says which rows belong together
#   .pass_part_rows()           the parts from the edges
#   .pass_part_head()           the head cut to one part, with the row numbers of the part
#   .pass_part_whole()          what a part reads of the whole print (first verbal row, layer rows of a mark)
#   .pass_part_join()           one result table from the results of the parts, in the order of the whole print
#   .pass_part_memo()           option act.layout.parts.memo: the result of a part kept for the next print
#   .pass_part_check()          option act.layout.parts.check: the whole print set as well, differences reported
# State: `.PASS$part` (head = the cut head, whole, rows = the rows of the part in the whole table, span = its share
# of the progress), set by .align_and_render_parts() only and gone when it returns. The pass reads it at six
# places: .render_pass() (the head; .pass_part_hanging()), .pass_part_first_main(), apply_cluster_symbol_order()
# (.pass_part_mark_rows(), .pass_part_frame(), .pass_part_whole_rows()), .layout_progress_span().

.align_and_render_parts <- function(ann, text_body_width, arrow_mode = "stem",
                                    verbal_align = TRUE, layout_mode = "gat",
                                    symbol_merge = FALSE, time_tolerance = 0.5,
                                    time_tolerance_point = 0.2,
                                    min_description = 10L, lone_symbol_fill = 2L,
                                    symbol_order = NULL, layer_order = NULL,
                                    layer_rows = "person") {
	runs <- function(table) {
		.align_and_render_runs(table, text_body_width, arrow_mode = arrow_mode, verbal_align = verbal_align,
			layout_mode = layout_mode, symbol_merge = symbol_merge, time_tolerance = time_tolerance,
			time_tolerance_point = time_tolerance_point, min_description = min_description,
			lone_symbol_fill = lone_symbol_fill, symbol_order = symbol_order, layer_order = layer_order,
			layer_rows = layer_rows)
	}
	arguments <- list(text_body_width, arrow_mode, verbal_align, layout_mode, symbol_merge, time_tolerance, time_tolerance_point,
		min_description, lone_symbol_fill, symbol_order, layer_order, layer_rows, .pass_part_act_options())
	head <- .align_pass_head(ann, text_body_width, verbal_align, layout_mode, time_tolerance, character(0))
	if (nrow(head$ann) == 0L) return(runs(ann))
	part_of <- .pass_part_rows(head)
	parts <- unname(split(seq_along(part_of), part_of))
	whole <- .pass_part_whole(head)
	on.exit({ .PASS$part <- NULL; .PASS$part_kept <- NULL }, add = TRUE)
	results <- vector("list", length(parts))
	fresh <- logical(length(parts))
	done <- 0L
	for (k in seq_along(parts)) {
		.PASS$part <- list(head = .pass_part_head(head, parts[[k]]), whole = whole, rows = parts[[k]],
			span = c(done, done + length(parts[[k]])) / nrow(head$ann))
		results[[k]] <- .pass_part_memo(head, arguments, function() runs(.PASS$part$head$ann))
		fresh[k] <- !isTRUE(.PASS$part_kept)
		# (the end of the part on the bar of the print: a part taken from the memory reports nothing by itself)
		.layout_progress_span(0, 95)
		.layout_progress_at(1)
		done <- done + length(parts[[k]])
	}
	.PASS$part <- NULL
	joined <- .pass_part_join(head, results, parts)
	# (for helper_layout_render(): the rows of the parts and the parts set anew; beside the result, which stays
	# the result of a print set in one piece)
	.PASS$parts_last <- list(rows = parts, fresh = fresh)
	if (isTRUE(getOption("act.layout.parts.check", FALSE))) {
		stale <- vapply(results, function(result) isTRUE(attr(result, "memo_differs")), logical(1))
		joined <- .pass_part_check(runs(ann), joined, part_of, vapply(parts[stale], function(rows) rows[1], integer(1)))
	}
	joined
}

# Which rows the pass ties together, as edges between rows of the table after the head:
#   pair     a bracket and its partner
#   match    a layer mark and the verbal mark it stands under
#   parent   a row and the verbal row it belongs to (translation, gloss, layer)
#   closing  a closing bracket without an opening one and the closing bracket it stands under (.closing_pairs())
#   follows  a verbal row that begins with '[' and the row of its tier that ends where it begins
#            (apply_speaker_continuation() reads the printed line of that row)
#   time     a layer mark without a partner and the verbal rows at its time; a picture mark also the verbal row that
#            begins next (.main_place_at_time() puts the mark there)
.pass_part_edges <- function(head) {
	a <- head$ann
	main <- which(a$is_main %in% TRUE)
	ref <- head$ref_main
	edges <- list(
		data.frame(from = head$pairs$i_row, to = head$pairs$j_row, kind = rep("pair", nrow(head$pairs))),
		data.frame(from = head$mm_matches$layer_row, to = head$mm_matches$main_row, kind = rep("match", nrow(head$mm_matches))),
		data.frame(from = which(!is.na(ref)), to = ref[!is.na(ref)], kind = rep("parent", sum(!is.na(ref)))),
		if (is.null(head$closing)) NULL else data.frame(from = head$closing$low_row, to = head$closing$up_row, kind = rep("closing", nrow(head$closing))))
	add <- function(from, to, kind) {
		if (length(to) > 0L) edges[[length(edges) + 1L]] <<- data.frame(from = rep(from, length(to)), to = to, kind = rep(kind, length(to)))
	}
	for (i in main) {
		if (!isTRUE(stringr::str_detect(stringr::str_trim(a$content[i]), "^\\["))) next
		before <- main[main < i & a$tierName[main] == a$tierName[i] & abs(a$endsec[main] - a$startsec[i]) < .MARK_SEAM]
		if (length(before) > 0L) add(i, max(before), "follows")
	}
	for (i in which(!(a$is_main %in% TRUE))) {
		times <- if (is.null(a$symbol_times_table)) NULL else a$symbol_times_table[[i]]
		if (!is.data.frame(times) || nrow(times) == 0L) next
		mine <- head$mm_matches[head$mm_matches$layer_row == i, , drop = FALSE]
		free <- !(paste(times$char, times$occurrence) %in% paste(mine$char, mine$layer_occurrence))
		for (time in unique(times$time[free & !is.na(times$time)])) {
			rows <- main[a$startsec[main] - 0.05 <= time & a$endsec[main] + 0.05 >= time]
			if (identical(a$align_mode[i], "point")) {
				later <- main[a$startsec[main] > time]
				if (length(later) > 0L) rows <- c(rows, later[which.min(a$startsec[later])])
			}
			add(i, rows, "time")
		}
	}
	edges <- do.call(rbind, edges)
	edges <- edges[!is.na(edges$from) & !is.na(edges$to) & edges$from >= 1L & edges$to >= 1L &
		edges$from <= nrow(a) & edges$to <= nrow(a), , drop = FALSE]
	rownames(edges) <- NULL
	edges
}

# The part of every row: the smallest row of the rows it is tied to.
.pass_part_rows <- function(head) {
	edges <- .pass_part_edges(head)
	part <- seq_len(nrow(head$ann))
	root <- function(x) {
		while (part[x] != x) x <- part[x]
		x
	}
	for (q in seq_len(nrow(edges))) {
		a <- root(edges$from[q])
		b <- root(edges$to[q])
		if (a != b) part[max(a, b)] <- min(a, b)
	}
	vapply(seq_along(part), root, integer(1))
}

# What a part reads of the whole print: the verbal row the transcript begins with, and the layer rows with their
# typed text (a mark without a partner is sorted by the tiers that use it anywhere in the transcript).
.pass_part_whole <- function(head) {
	a <- head$ann
	layer <- which(!(a$is_main %in% TRUE) & !is.na(a$align_chars))
	# (for the key of the memory: every kind of layer row - tier, mode, person, the marks in its text - and its first row)
	marks <- unique(c(head$mm_anchor_chars, head$point_chars))
	kind <- paste(a$tierName[layer], a$align_mode[layer], if (is.null(a$person_rank)) "" else a$person_rank[layer],
		vapply(a$content[layer], function(text) paste(marks[stringr::str_detect(text, stringr::fixed(marks))], collapse = ""), character(1)))
	first <- if (length(layer) == 0L) integer(0) else vapply(split(layer, kind), min, integer(1))
	list(first_main = .first_main_row(a),
		frame = a[, intersect(c("tierName", "align_mode", "person_rank"), names(a)), drop = FALSE],
		mark_rows = layer, mark_texts = a$content[layer], marks = nrow(head$mm_matches) > 0L, mark_first = first)
}

# The marks that hang on a word are read where the pass widens its descriptions, so only in a print with a bound
# mark. A part without one belongs to such a print all the same: its rows get what the whole pass gives them.
.pass_part_hanging <- function(ann, mm_matches, mark_chars) {
	if (is.null(.PASS$part) || nrow(mm_matches) > 0L || !isTRUE(.PASS$part$whole$marks)) return(ann)
	ann$hanging_marks <- .main_hanging_marks(ann, mark_chars)
	ann
}

# Keys "main row:utterance" (or "main row:*") with the row numbers of the part; keys of other rows are left out.
.pass_part_keys <- function(keys, rows) {
	at <- match(as.integer(stringr::str_extract(keys, "^[0-9]+")), rows)
	paste0(at, stringr::str_remove(keys, "^[0-9]+"))[!is.na(at)]
}

# ----- the memory of the parts -----
# The result of a part is kept under a key of all it was set from (.pass_part_memo_key()); a part that comes again -
# in the next print of the transcript after a change somewhere else - is taken from there. Option
# act.layout.parts.memo; at most .PARTS_MEMO_MAX results, then the memory is emptied (as .LAYOUT_ROW_MEMO).
# The line numbers of the rows are no part of the key: a part keeps its result when lines are added in front of
# it, and takes the numbers of the print at hand (.pass_part_memo_numbers()).
.PARTS_MEMO <- new.env(parent = emptyenv(), hash = TRUE)
.PARTS_MEMO_MAX <- 5000L

.pass_part_memo <- function(head, arguments, compute) {
	.PASS$part_kept <- FALSE
	if (!isTRUE(getOption("act.layout.parts.memo", TRUE))) return(compute())
	part <- .PASS$part
	key <- .pass_part_memo_key(part, head, arguments)
	kept <- .PARTS_MEMO[[key]]
	if (is.null(kept)) {
		value <- compute()
		if (length(.PARTS_MEMO) >= .PARTS_MEMO_MAX) rm(list = ls(.PARTS_MEMO, all.names = TRUE), envir = .PARTS_MEMO)
		assign(key, value, envir = .PARTS_MEMO)
		return(value)
	}
	value <- .pass_part_memo_numbers(kept, part$head$ann)
	.PASS$part_kept <- TRUE
	attr(value, "main_fragment_starts") <- head$main_fragment_starts
	if (isTRUE(getOption("act.layout.parts.check", FALSE))) {
		fresh <- compute()
		if (!identical(fresh, value)) {
			attr(fresh, "memo_differs") <- TRUE
			.PASS$part_kept <- FALSE
		}
		return(fresh)
	}
	value
}

# The key: the head cut to the part without the line numbers (their width stays), the starts of the verbal
# annotations at the time of the part (compute_anchors() asks whether one begins at the time of a mark, within
# 0.05 s), what the part reads of the whole print, the arguments and the act options.
# Of the whole print a part reads: whether the transcript begins in it, whether the print has a bound mark, and for
# a mark without a partner the layer rows that use the mark anywhere - their tier, mode and person, and whether the
# first of them stands in front of a row of the part (.block_row_order() ends on the row number).
# Times and annotation ids stay in the key as they are: the result table carries them.
.pass_part_memo_key <- function(part, head, arguments) {
	slice <- part$head
	a <- slice$ann
	attr(a, "main_fragment_starts") <- NULL
	numbers <- NULL
	if (!is.null(a$line_number) && !is.null(a$prefix_first)) {
		with_number <- !is.na(a$line_number) & nzchar(a$line_number) & startsWith(a$prefix_first, a$line_number)
		numbers <- list(nchar(a$line_number), with_number,
			ifelse(with_number, stringr::str_sub(a$prefix_first, nchar(a$line_number) + 1L), a$prefix_first))
		a$line_number <- NULL
		a$prefix_first <- NULL
	}
	span <- range(c(a$startsec, a$endsec), na.rm = TRUE)
	starts <- head$main_fragment_starts
	starts <- sort(starts[!is.na(starts) & starts >= span[1] - 0.1 & starts <= span[2] + 0.1])
	whole <- part$whole
	before <- vapply(whole$mark_first, function(row) sum(part$rows < row), integer(1))
	digest::digest(list(a, numbers, slice$pairs, slice$closing, slice$mm_matches, slice$ref_main, slice$rect_forced, slice$rect_off_start,
		slice$mm_anchor_chars, slice$point_chars, starts, match(whole$first_main, part$rows), whole$marks,
		names(whole$mark_first), unname(before), arguments), algo = "md5")
}

# The act options in the key of a part: all but the three of the setting per part itself. They change nothing in
# the result of a part, and the check mode (act.layout.parts.check) has to meet the results kept without it.
.pass_part_act_options <- function() {
	set <- options()
	digest::digest(set[startsWith(names(set), "act.") & !startsWith(names(set), "act.layout.parts.")], algo = "md5")
}

# The kept result with the line numbers of the rows as they are now.
.pass_part_memo_numbers <- function(kept, ann) {
	if (is.null(ann$prefix_first) || identical(kept$prefix_first, ann$prefix_first)) return(kept)
	for (i in which(kept$prefix_first != ann$prefix_first)) {
		lines <- kept$rendered_lines[[i]]
		mine <- startsWith(lines, kept$prefix_first[i])
		lines[mine] <- paste0(ann$prefix_first[i], stringr::str_sub(lines[mine], nchar(kept$prefix_first[i]) + 1L))
		kept$rendered_lines[[i]] <- lines
	}
	kept$prefix_first <- ann$prefix_first
	kept$line_number <- ann$line_number
	kept
}

# The head cut to the rows of one part, with the row numbers of the part.
.pass_part_head <- function(head, rows) {
	local <- rep(NA_integer_, nrow(head$ann))
	local[rows] <- seq_along(rows)
	a <- head$ann[rows, , drop = FALSE]
	rownames(a) <- NULL
	attr(a, "main_fragment_starts") <- head$main_fragment_starts
	pairs <- head$pairs[head$pairs$i_row %in% rows | head$pairs$j_row %in% rows, , drop = FALSE]
	matches <- head$mm_matches[head$mm_matches$layer_row %in% rows | head$mm_matches$main_row %in% rows, , drop = FALSE]
	pairs$i_row <- local[pairs$i_row]
	pairs$j_row <- local[pairs$j_row]
	matches$layer_row <- local[matches$layer_row]
	matches$main_row <- local[matches$main_row]
	closing <- if (is.null(head$closing)) .closing_pairs_none() else head$closing[head$closing$low_row %in% rows | head$closing$up_row %in% rows, , drop = FALSE]
	closing$low_row <- local[closing$low_row]
	closing$up_row <- local[closing$up_row]
	if (anyNA(closing$low_row) || anyNA(closing$up_row)) stop("a pair of closing brackets leaves its part")
	rownames(closing) <- NULL
	if (anyNA(pairs$i_row) || anyNA(pairs$j_row) || anyNA(matches$layer_row) || anyNA(matches$main_row)) {
		stop("a bracket pair or a mark match leaves its part")
	}
	rownames(pairs) <- NULL
	rownames(matches) <- NULL
	attr(matches, "cluster_splits") <- NULL
	attr(matches, "ann_updated") <- NULL
	list(ann = a, mm_anchor_chars = head$mm_anchor_chars, point_chars = head$point_chars,
		main_fragment_starts = head$main_fragment_starts, pairs = pairs, ref_main = local[head$ref_main[rows]],
		rect_forced = .pass_part_keys(head$rect_forced, rows), rect_off_start = .pass_part_keys(head$rect_off_start, rows),
		mm_matches = matches, closing = closing)
}

# The head of a pass inside a part: the cut head; the rectangles taken off come from the run, as in the whole print.
.pass_part_pass_head <- function(rect_off_start) {
	slice <- .PASS$part$head
	slice$rect_off_start <- c(.rect_off_but_forced(rect_off_start, slice$rect_forced, slice$ann), slice$rect_off_start)
	slice
}

# The verbal row the transcript begins with, as a row of the table in the pass (NA: it lies in another part).
.pass_part_first_main <- function(ann) {
	part <- .PASS$part
	if (is.null(part)) return(.first_main_row(ann))
	match(part$whole$first_main, part$rows)
}

# The layer rows that use the mark `char` in their text, the table that holds their tier, mode and person, and rows
# of the pass as rows of that table: inside a part the whole print, else the table of the pass.
.pass_part_mark_rows <- function(ann, char) {
	part <- .PASS$part
	if (!is.null(part)) return(part$whole$mark_rows[.mark_kind_in_text(part$whole$mark_texts, char)])
	layer <- which(!(ann$is_main %in% TRUE) & !is.na(ann$align_chars))
	layer[.mark_kind_in_text(ann$text[layer], char)]
}
.pass_part_frame <- function(ann) if (is.null(.PASS$part)) ann else .PASS$part$whole$frame
.pass_part_whole_rows <- function(rows) if (is.null(.PASS$part)) rows else .PASS$part$rows[rows]

# The place of every row in the order the pass sets the rows of the whole print: the verbal rows, then the other
# rows behind the last verbal row they take a mark from (as `process_order` in .render_pass()).
.pass_part_rank <- function(head) {
	a <- head$ann
	index <- seq_len(nrow(a))
	key <- pmax(index, ifelse(is.na(head$ref_main), index, head$ref_main))
	for (layer_row in unique(head$mm_matches$layer_row)) {
		key[layer_row] <- max(key[layer_row], max(head$mm_matches$main_row[head$mm_matches$layer_row == layer_row]))
	}
	main <- a$is_main %in% TRUE
	rank <- integer(nrow(a))
	rank[order(!main, key, index)] <- index
	rank
}

# One result table from the results of the parts: every row at its place, the row numbers of the whole print in
# the columns and attributes, the tables in the order of the whole print.
.pass_part_join <- function(head, results, parts) {
	n <- nrow(head$ann)
	row_fields <- c("row", "main_row", "layer_row", "source_row", "i_row", "j_row")
	whole_rows <- function(frame, rows) {
		if (!is.data.frame(frame) || nrow(frame) == 0L) return(frame)
		for (field in intersect(row_fields, names(frame))) frame[[field]] <- rows[frame[[field]]]
		frame
	}
	bind <- function(name) {
		frames <- lapply(seq_along(results), function(k) {
			frame <- whole_rows(attr(results[[k]], name), parts[[k]])
			if (is.data.frame(frame) && nrow(frame) > 0L) frame$.part <- rep(k, nrow(frame))
			frame
		})
		frames <- frames[vapply(frames, is.data.frame, logical(1))]
		if (length(frames) == 0L) return(NULL)
		filled <- frames[vapply(frames, nrow, integer(1)) > 0L]
		out <- if (length(filled) == 0L) frames[[1]] else do.call(rbind, filled)
		rownames(out) <- NULL
		out
	}
	rank <- .pass_part_rank(head)
	# the bracket pairs: the order of the head, pairs a pass made behind them
	pair_key <- function(p) paste(p$i_row, p$i_occurrence, p$j_row, p$j_occurrence)
	pairs <- bind("bracket_pairs")
	if (is.null(pairs)) pairs <- cbind(head$pairs[0, , drop = FALSE], .part = integer(0))
	at <- match(pair_key(pairs), pair_key(head$pairs))
	sorted <- order(is.na(at), at, seq_along(at))
	pair_new <- integer(nrow(pairs))
	pair_new[sorted] <- seq_along(sorted)
	pair_part <- pairs$.part
	pairs <- pairs[sorted, setdiff(names(pairs), ".part"), drop = FALSE]
	rownames(pairs) <- NULL
	columns <- unique(unlist(lapply(results[order(-lengths(results))], names)))
	joined <- data.frame(row = seq_len(n))[, 0, drop = FALSE]
	for (column in columns) {
		as_list <- any(vapply(results, function(result) is.list(result[[column]]), logical(1)))
		value <- if (as_list) vector("list", n) else NULL
		for (k in seq_along(results)) {
			x <- results[[k]][[column]]
			if (is.null(x)) next
			if (column == "anchor_specs") {
				mine <- pair_new[which(pair_part == k)]
				x <- lapply(x, function(specs) {
					if (!is.data.frame(specs) || nrow(specs) == 0L) return(specs)
					specs$source_row <- parts[[k]][specs$source_row]
					specs$pair_id <- mine[specs$pair_id]
					specs
				})
			}
			if (is.factor(x)) x <- as.character(x)
			if (is.null(value)) value <- rep(x[NA_integer_][1], n)
			value[parts[[k]]] <- x
		}
		joined[[column]] <- value
	}
	attr(joined, "main_fragment_starts") <- head$main_fragment_starts
	# the marks: a pass keeps the rows of the head in their order and puts the rows it adds (a seam mark split in two)
	# behind them; so the rows of the head come to their place and the added rows of all parts stand at the end
	matches <- bind("mm_matches")
	if (!is.null(matches) && nrow(matches) > 0L) {
		at <- rep(Inf, nrow(matches))
		for (k in unique(matches$.part)) {
			mine <- which(matches$.part == k)
			given <- which(head$mm_matches$layer_row %in% parts[[k]])
			both <- seq_len(min(length(mine), length(given)))
			at[mine[both]] <- given[both]
		}
		matches <- matches[order(at, seq_along(at)), , drop = FALSE]
		at <- at[order(at, seq_along(at))]
		# (a row added is a copy of a row of the head and R names it after that row, made unique among all names. The
		# part named it after the same row, among its own names: from that name the row is found, and the name is made
		# again among the names of the whole table - so the table is the table of the whole pass down to its row names)
		names_new <- as.character(at)
		names_new[is.infinite(at)] <- NA_character_
		for (r in which(is.na(names_new))) {
			k <- matches$.part[r]
			mine <- which(matches$.part == k)
			own <- rownames(attr(results[[k]], "mm_matches"))
			place <- match(r, mine)
			before <- own[seq_len(place - 1L)]
			from <- which(vapply(before, function(name) identical(utils::tail(make.unique(c(before, name), sep = ""), 1L), own[place]), logical(1)))
			base <- if (length(from) >= 1L) names_new[mine[from[1]]] else as.character(r)
			names_new[r] <- utils::tail(make.unique(c(names_new[!is.na(names_new)], base), sep = ""), 1L)
		}
		rownames(matches) <- if (any(is.infinite(at))) make.unique(names_new, sep = "") else NULL
	}
	if (!is.null(matches)) {
		matches$.part <- NULL
		attr(matches, "cluster_splits") <- attr(head$mm_matches, "cluster_splits")
	}
	attr(joined, "mm_matches") <- matches
	# what the rows reported: in the order the pass sets the rows (as the pass itself puts its report together)
	report <- bind("anchor_report")
	if (!is.null(report)) {
		if (nrow(report) > 0L) report <- report[order(rank[report$row], seq_len(nrow(report))), , drop = FALSE]
		report$.part <- NULL
		rownames(report) <- NULL
	}
	attr(joined, "anchor_report") <- report
	warnings <- unlist(lapply(seq_along(results), function(k) lapply(attr(results[[k]], "render_warnings"), function(w) {
		if (!is.null(w$row)) w$row <- parts[[k]][w$row]
		w
	})), recursive = FALSE)
	if (length(warnings) > 0L) {
		warning_rank <- vapply(warnings, function(w) if (is.null(w$row) || is.na(w$row)) 0L else rank[w$row], integer(1))
		warnings <- warnings[order(warning_rank, seq_along(warnings))]
	}
	attr(joined, "render_warnings") <- if (is.null(warnings)) list() else warnings
	attr(joined, "bracket_pairs") <- pairs
	events <- bind("merge_events")
	if (!is.null(events)) {
		if (!is.null(events$row) && nrow(events) > 0L) events <- events[order(events$row), , drop = FALSE]
		events$.part <- NULL
		rownames(events) <- NULL
	}
	attr(joined, "merge_events") <- events
	ref <- rep(NA_integer_, n)
	for (k in seq_along(results)) ref[parts[[k]]] <- parts[[k]][attr(results[[k]], "ref_main")]
	attr(joined, "ref_main") <- ref
	attr(joined, "cluster_splits") <- attr(head$mm_matches, "cluster_splits")
	# the rectangles: read by the runs of a part only, kept with the rows of the whole print
	turn_keys <- function(name) unlist(lapply(seq_along(results), function(k) {
		keys <- attr(results[[k]], name)
		if (length(keys) == 0L) return(character(0))
		first <- stringr::str_match(keys, "^([0-9]+)([|]([0-9]+))?(.*)$")
		paste0(parts[[k]][as.integer(first[, 2])], ifelse(is.na(first[, 4]), "", paste0("|", parts[[k]][as.integer(first[, 4])])), first[, 5])
	}), use.names = FALSE)
	turns <- sort(unique(unlist(lapply(seq_along(results), function(k) parts[[k]][attr(results[[k]], "rect_turns")]))))
	# (a pass names no turn as one NA, see the end of .render_pass())
	attr(joined, "rect_turns") <- if (length(turns) == 0L) NA_integer_ else turns
	attr(joined, "rect_off") <- turn_keys("rect_off")
	attr(joined, "rect_torn") <- turn_keys("rect_torn")
	map <- vector("list", n)
	has_map <- FALSE
	for (k in seq_along(results)) {
		own <- attr(results[[k]], "merge_map")
		if (!is.null(own)) {
			map[parts[[k]]] <- own
			has_map <- TRUE
		}
	}
	if (has_map) attr(joined, "merge_map") <- map
	joined
}

# The check of the option act.layout.parts.check: `whole` is the print set in one piece, `joined` the print set per
# part. Every row and every table that differs is named in the attribute "parts_check" (row, part, what, where) and
# as a warning of the kind "parts_differ" with both versions of the lines; the print stays the one set per part.
.pass_part_check <- function(whole, joined, part_of, stale = integer(0)) {
	found <- lapply(stale, function(part) data.frame(row = NA_integer_, part = part, what = "memo_differs", where = "result"))
	warnings <- attr(joined, "render_warnings")
	plain <- function(x) {
		if (is.data.frame(x)) rownames(x) <- NULL
		x
	}
	if (nrow(whole) != nrow(joined)) {
		found[[1L]] <- data.frame(row = NA_integer_, part = NA_integer_, what = "part_differs", where = "rows")
	} else {
		for (i in seq_len(nrow(whole))) {
			for (column in c("rendered_lines", "anchor_specs")) {
				if (identical(plain(whole[[column]][[i]]), plain(joined[[column]][[i]]))) next
				found[[length(found) + 1L]] <- data.frame(row = i, part = part_of[i], what = "part_differs", where = column)
				if (column == "rendered_lines") {
					warnings[[length(warnings) + 1L]] <- list(kind = "parts_differ", row = i, tier = joined$tierName[i],
						startsec = joined$startsec[i], endsec = joined$endsec[i], content = joined$content[i], part = part_of[i],
						whole = whole$rendered_lines[[i]], parts = joined$rendered_lines[[i]])
				}
			}
		}
		for (name in c("bracket_pairs", "mm_matches", "anchor_report", "render_warnings")) {
			if (identical(plain(attr(whole, name)), plain(attr(joined, name)))) next
			found[[length(found) + 1L]] <- data.frame(row = NA_integer_, part = NA_integer_, what = "part_differs", where = name)
		}
	}
	attr(joined, "parts_check") <- if (length(found) == 0L) {
		data.frame(row = integer(0), part = integer(0), what = character(0), where = character(0))
	} else {
		do.call(rbind, found)
	}
	attr(joined, "render_warnings") <- warnings
	joined
}

# ===== PASS 1: MEASURE THE MAIN ROWS =====
# Renders the main rows exactly as pass 2 would, but only keeps the symbol
# positions (char, occurrence, col, line). Nothing is emitted.

# Most sweeps of a call measure a table that was measured before (205_005 mondada: 519 sweeps, 114 different
# ones, 28.12.2026): one key for the whole sweep instead of one per row.
.render_main_positions <- function(ann, pairs, text_body_width, ref_main,
                                   mm_matches, main_fragment_starts, arrow_mode,
                                   all_anchor_chars, mondada = FALSE) {
	memo <- .PASS$memo
	if (is.null(memo)) {
		return(.render_main_positions_work(ann, pairs, text_body_width, ref_main, mm_matches, main_fragment_starts,
			arrow_mode, all_anchor_chars, mondada = mondada))
	}
	key <- paste0("sweep", digest::digest(list(ann, pairs, text_body_width, ref_main, mm_matches, main_fragment_starts,
		arrow_mode, all_anchor_chars, .MARK$folded, .MARK$kind, mondada), algo = "md5"))
	kept <- memo[[key]]
	if (!is.null(kept)) {
		.layout_progress_sweep(0)
		.layout_progress_sweep(1)
		return(kept)
	}
	kept <- .render_main_positions_work(ann, pairs, text_body_width, ref_main, mm_matches, main_fragment_starts,
		arrow_mode, all_anchor_chars, mondada = mondada)
	assign(key, kept, envir = memo)
	kept
}

.render_main_positions_work <- function(ann, pairs, text_body_width, ref_main,
                                   mm_matches, main_fragment_starts, arrow_mode,
                                   all_anchor_chars, mondada = FALSE) {
	cache <- vector("list", nrow(ann))
	.layout_progress_sweep(0)
	fixed <- .row_memo_fixed(ann, text_body_width, main_fragment_starts, arrow_mode, all_anchor_chars, mondada = mondada)
	for (i in which(ann$is_main)) {
		cache[[i]] <- .render_main_row(ann, i, cache, pairs, text_body_width,
		                               ref_main, mm_matches, main_fragment_starts, arrow_mode,
		                               all_anchor_chars, fixed = fixed, mondada = mondada)
		.layout_progress_sweep(sum(ann$is_main[seq_len(i)]) / sum(ann$is_main))
	}
	cache
}

# ===== RESULTS PER VERBAL ROW =====
# A pass of the room loops changes about one verbal row, and all rows were
# measured again (706_002 Mondada: 195 passes, measured 2026-12-21). What a row
# gave for the same inputs is kept, also for the next print of the file.
.LAYOUT_ROW_MEMO <- new.env(parent = emptyenv(), hash = TRUE)

# What the passes of ONE call of .align_and_render_once() compute alike is computed once (measured 28.12.2026,
# 205_005 mondada: 16 passes, the matching of the marks 16 times on the same table). The memo lives for that call
# only; without it (the interface for the validation) everything is computed as before.
.PASS <- new.env()
.pass_memo <- function(kind, parts, compute) {
	memo <- .PASS$memo
	if (is.null(memo)) return(compute())
	# (the same objects compare at once; a digest of the whole table took 50 ms per pass)
	for (kept in memo[[kind]]) if (identical(kept$parts, parts)) return(kept$value)
	value <- compute()
	assign(kind, c(memo[[kind]], list(list(parts = parts, value = value))), envir = memo)
	value
}
# The same with a digest as key, for steps with many different inputs per call.
.pass_memo_digest <- function(kind, parts, compute) {
	memo <- .PASS$memo
	if (is.null(memo)) return(compute())
	key <- paste0(kind, digest::digest(parts, algo = "md5"))
	kept <- memo[[key]]
	if (!is.null(kept)) return(kept$value)
	value <- compute()
	assign(key, list(value = value), envir = memo)
	value
}
# The rows of a small table as a list of its columns (`[.data.frame` on tables of a few marks was the largest
# single cost of the span step, 28.12.2026). Read like the table: column[1], and length of a column for nrow().
.frame_rows <- function(frame, keep) lapply(frame, function(column) column[keep])

# The act options as the key of a row holds them. Within one call of .align_and_render_once() they are read once
# (options() took 8 % of the time of a print, 28.12.2026); the engine itself sets none.
.pass_act_options <- function() {
	memo <- .PASS$memo
	if (!is.null(memo) && !is.null(memo$act_options)) return(memo$act_options)
	set <- options()
	set <- digest::digest(set[startsWith(names(set), "act.")], algo = "md5")
	if (!is.null(memo)) memo$act_options <- set
	set
}

# The key holds everything the work on one row reads: the given values, and
# the act options, which the engine reads on its way (a changed option must
# never print an old result).
# (and the mode: the tokens of a row end differently in mondada, see tokenize_content())
.row_memo_key <- function(kind, ..., mondada = FALSE) {
	paste0(kind, digest::digest(list(..., .pass_act_options(), .MARK$kind, mondada), algo = "md5"))
}

.row_memo_keep <- function(key, value) {
	if (length(.LAYOUT_ROW_MEMO) > 20000L) {
		rm(list = ls(.LAYOUT_ROW_MEMO, all.names = TRUE), envir = .LAYOUT_ROW_MEMO)
	}
	assign(key, value, envir = .LAYOUT_ROW_MEMO)
	value
}

# All columns of the given rows, and what else hangs on the table.
.row_memo_fields <- function(ann, rows) {
	list(lapply(ann, function(column) column[rows]),
	     attributes(ann)[setdiff(names(attributes(ann)), c("names", "row.names", "class"))])
}

# What the keys of all rows of one sweep share, as one value (it was two thirds of what each key digested,
# measured 28.12.2026): what hangs on the table, the width, the folded marks, the starts of the fragments, the
# marks, the act options, the kinds of the marks and the mode.
.row_memo_fixed <- function(ann, text_body_width, main_fragment_starts, arrow_mode, all_anchor_chars, mondada = FALSE) {
	digest::digest(list(attributes(ann)[setdiff(names(attributes(ann)), c("names", "row.names", "class"))], text_body_width,
		.MARK$folded, main_fragment_starts, arrow_mode, all_anchor_chars, .pass_act_options(), .MARK$kind, mondada),
		algo = "md5")
}

.render_main_row <- function(ann, i, cache, pairs, text_body_width, ref_main,
                             mm_matches, main_fragment_starts,
                             arrow_mode, all_anchor_chars, fixed = NULL, mondada = FALSE) {
	# as in the work itself: a row is measured against the rows before it only
	if (length(cache) >= i) cache[seq.int(i, length(cache))] <- list(NULL)
	partners <- pairs[pairs$j_row %in% i, , drop = FALSE]
	if (is.null(fixed)) fixed <- .row_memo_fixed(ann, text_body_width, main_fragment_starts, arrow_mode, all_anchor_chars, mondada = mondada)
	closing <- .PASS$closing
	closing <- if (is.null(closing)) NULL else closing[closing$low_row %in% i, , drop = FALSE]
	key <- paste0("row", digest::digest(list(lapply(ann, function(column) column[i]), partners, cache[partners$i_row], closing, cache[closing$up_row],
		mm_matches[mm_matches$main_row %in% i, , drop = FALSE], fixed), algo = "md5"))
	kept <- .LAYOUT_ROW_MEMO[[key]]
	if (!is.null(kept)) return(kept)
	.row_memo_keep(key, .render_main_row_work(ann, i, cache, pairs, text_body_width, ref_main,
		mm_matches, main_fragment_starts, arrow_mode, all_anchor_chars, mondada = mondada))
}

# One main row as `.render_main_positions()` measures it; `cache` holds the
# rows measured before (overlap brackets align to them).
.render_main_row_work <- function(ann, i, cache, pairs, text_body_width, ref_main,
                                  mm_matches, main_fragment_starts,
                                  arrow_mode, all_anchor_chars, mondada = FALSE) {
	# A single row is measured against the rows before it only, as in the whole
	# pass: with the later rows in the cache the control measurement of an
	# unchanged row gave other lines (24 of 1609 measurements, 13.12.2026), and
	# steps that compare a try with it decided on a layout that never prints.
	if (length(cache) >= i) cache[seq.int(i, length(cache))] <- list(NULL)
	anchor_info <- compute_anchors(ann, i, cache, pairs, text_body_width,
	                               ref_main, mm_matches, main_fragment_starts)
	width_i <- if (isTRUE(ann$wrap[i])) text_body_width else Inf
	# the measured row wraps as the printed one: without the column of the second
	# latch sign the room step set a translation by lines that never print
	# (310_023 line 73, 'to the back' in three rows)
	set <- function(start_col = NULL) {
		for (latch_try in c(TRUE, FALSE)) {
			result <- render_annotation_tokens(
				text         = ann$text[i],
				anchors      = anchor_info$anchors,
				width        = width_i,
				prefix_first = ann$prefix_first[i],
				prefix_cont  = ann$prefix_cont[i],
				arrow_mode   = arrow_mode,
				pair_mode    = identical(ann$align_mode[i], "bracket"),
				latch_reserve = latch_try, mondada = mondada, start_col = start_col)
			if (!latch_try || !.latch_reserve_harms(result$lines, nchar(ann$prefix_cont[i]), all_anchor_chars)) break
		}
		result$lines <- .latch_reserve_resolve(result$lines, nchar(ann$prefix_cont[i]))
		result$lines <- .collapse_latch_in_lines(result$lines, all_anchor_chars)
		result$lines <- .keep_marks_on_words(result$lines,
			setdiff(all_anchor_chars, "["), nchar(ann$prefix_cont[i]),
			if (is.null(ann$hanging_marks)) NULL else ann$hanging_marks[[i]])
		result$lines <- .drop_space_after_leading_mark(result$lines,
			all_anchor_chars, nchar(ann$prefix_cont[i]), width = width_i)
		result$lines <- gsub(KEEP_TOGETHER_CHAR, " ", result$lines,
		                     fixed = TRUE)
		result
	}
	result <- set()
	# a closing bracket without an opening one goes under its partner: the row begins further right (.closing_pairs())
	shift <- .closing_shift(ann, i, cache, result$lines)
	if (!is.na(shift) && shift > 0L) {
		tried <- set(nchar(ann$prefix_first[i]) + 1L + shift)
		if (identical(.closing_shift(ann, i, cache, tried$lines, given = shift), 0L) && length(tried$lines) <= length(result$lines) + 1L && !any(nchar(tried$lines, type = "width") > width_i)) result <- tried
	}
	list(lines     = result$lines,
	     positions = extract_anchor_positions(result$lines, all_anchor_chars))
}

# The annotations torn around the row of another speaker (rule 10), as turn row and number of the annotation in it: the
# annotation begins on a printed line under which the row of another speaker stands (that row has a bracket whose
# partner is on this line) and ends on a later line.
.annotations_torn <- function(ann, main_order, specs, rendered_lines) {
	found <- data.frame(row = integer(0), fragment = integer(0))
	for (i in main_order) {
		lines <- rendered_lines[[i]]
		fragments <- if (is.null(ann$fragments)) NULL else ann$fragments[[i]]
		if (length(lines) < 2L) next
		under <- integer(0)
		for (j in setdiff(main_order, i)) {
			asked <- specs[[j]]
			if (is.null(asked) || nrow(asked) == 0L || identical(ann$tierName[j], ann$tierName[i])) next
			under <- c(under, asked$target_line[asked$char == "[" & asked$source_row %in% i & !is.na(asked$target_line)])
		}
		under <- unique(under[under < length(lines)])
		if (length(under) == 0L) next
		pad <- nchar(ann$prefix_cont[i])
		joined <- is.data.frame(fragments) && nrow(fragments) > 0L
		# (a row that is one annotation has no parts: it begins on its first line and ends on its last)
		starts <- if (joined) .fragment_text_starts(lines, fragments, pad)$line else 1L
		ends <- if (joined) .fragment_text_ends(lines, fragments, pad) else length(lines)
		torn <- which(!is.na(starts) & !is.na(ends) & starts %in% under & ends > starts)
		if (length(torn) > 0L) found <- rbind(found, data.frame(row = i, fragment = torn))
	}
	found
}

# The texts of the turn rows (`text`: the texts the pass began with) broken in front of the torn annotations, all of
# them or (`first`) the first one only; NULL when there is none to break. Left out: annotations in `tried`, the first
# annotation of a row (no place in front of it in the row) and annotations wider than a line (torn with any break).
.annotation_torn_breaks <- function(ann, torn, text, tried, width, first = FALSE) {
	keys <- character(0)
	places <- character(0)
	found <- NULL
	given <- text
	strict <- FALSE
	# (from the last annotation of a row to the first: a break set does not move the places in front of it)
	for (k in rev(seq_len(nrow(torn)))) {
		i <- torn$row[k]
		f <- torn$fragment[k]
		fragments <- ann$fragments[[i]]
		if (f < 2L || .annotation_torn_key(i, f, given) %in% tried) next
		if (is.finite(width) && nchar(stringr::str_trim(fragments$content[f])) > width) next
		graphemes <- helper_text_graphemes_split(text[i])
		talk_at <- which(.text_graphemes_talk(text[i])$talk[[1]])
		before <- cumsum(c(0L, vapply(.text_graphemes_talk(fragments$content)$talk, sum, integer(1))))
		if (before[f] + 1L > length(talk_at)) next
		start <- talk_at[before[f] + 1L]
		# what the annotation begins with in front of its first letter (a latch sign, a bracket, a comment) stays with it
		head <- helper_text_graphemes_split(stringr::str_trim(fragments$content[f]))
		head <- head[seq_len(which(.text_graphemes_talk(paste(head, collapse = ""))$talk[[1]])[1] - 1L)]
		fits <- TRUE
		latched <- FALSE
		for (sign in rev(head)) {
			while (sign != " " && start > 1L && graphemes[start - 1L] == " ") start <- start - 1L
			if (start <= 1L || graphemes[start - 1L] != sign) { fits <- FALSE; break }
			start <- start - 1L
		}
		if (!fits || start <= 1L) next
		if (identical(graphemes[start], "=") && graphemes[start - 1L] != " ") {
			# latched to the annotation before it: the line ends with the latch sign, which is set again on the next
			graphemes <- append(graphemes, HARD_BREAK_CHAR, after = start)
		} else if (identical(graphemes[start - 1L], " ")) {
			graphemes[start - 1L] <- HARD_BREAK_CHAR
		} else if (identical(graphemes[start - 1L], "=")) {
			# latched by the sign the annotation before it ends with ('CAso,=como me agarr\u00f3'): the same form, and these
			# places were never tried (5 of the 14 torn annotations of 208_005). Kept only where the row needs no more
			# lines for it ('=y*' alone on a line and the rest on the next one, 203_023).
			graphemes <- append(graphemes, HARD_BREAK_CHAR, after = start - 1L)
			latched <- TRUE
		} else next
		if (first) {
			# (the first in the order of the rows is the last one met here)
			keys <- .annotation_torn_key(i, f, given)
			one <- given
			one[i] <- paste(graphemes, collapse = "")
			found <- list(keys = keys, places = paste(i, f), text = one, strict = latched)
			next
		}
		keys <- c(keys, .annotation_torn_key(i, f, given))
		strict <- strict || latched
		places <- c(places, paste(i, f))
		text[i] <- paste(graphemes, collapse = "")
	}
	if (length(keys) == 0L) return(NULL)
	if (first) found else list(keys = keys, places = places, text = text, strict = strict)
}

# What names one try: the row, the annotation in it and the text of the row (the passes of one print differ in it).
.annotation_torn_key <- function(row, fragment, text) paste(row, fragment, text[row], sep = "\r")

# How many annotations of a row answer brackets on more than one printed line of another row: such an annotation is
# printed in two parts, one under each of those lines.
.annotations_over_lines <- function(ann, main_order, specs) {
	n <- 0L
	for (j in main_order) {
		asked <- specs[[j]]
		if (is.null(asked) || nrow(asked) == 0L) next
		asked <- asked[asked$char == "[" & !is.na(asked$target_line) & !is.na(asked$source_row), , drop = FALSE]
		if (nrow(asked) < 2L) next
		fragments <- if (is.null(ann$fragments)) NULL else ann$fragments[[j]]
		brackets <- if (is.data.frame(fragments) && nrow(fragments) > 0L) cumsum(stringr::str_count(fragments$content, stringr::fixed("["))) else Inf
		part <- vapply(asked$occurrence, function(o) c(which(brackets >= o), length(brackets))[1], integer(1))
		n <- n + sum(vapply(split(paste(asked$source_row, asked$target_line), part), function(lines) length(unique(lines)) > 1L, logical(1)))
	}
	n
}

# On how many printed rows the layer rows have text (letters): a description on two rows counts twice.
.layer_text_rows <- function(ann, layer_order, rendered_lines) {
	sum(vapply(layer_order, function(i) {
		lines <- rendered_lines[[i]]
		if (length(lines) == 0L) return(0L)
		sum(stringr::str_detect(stringr::str_sub(lines, nchar(ann$prefix_cont[i]) + 1L), "\\p{L}"))
	}, integer(1)))
}

# What a pass holds at one moment (the values in its frame without `leave`, and the logs of the marks), to go back to it.
.pass_state_keep <- function(frame, leave = character(0)) {
	values <- mget(setdiff(ls(frame, all.names = TRUE), leave), envir = frame)
	list(values = values[!vapply(values, is.function, logical(1))], early_log = .MARK$early_log, edge_blanks = .MARK$edge_blanks)
}

.pass_state_restore <- function(frame, kept) {
	list2env(kept$values, envir = frame)
	.MARK$early_log <- kept$early_log
	.MARK$edge_blanks <- kept$edge_blanks
	invisible(NULL)
}

# ===== EARLY BREAK OF THE VERBAL LINE =====
# A symbol that opens a layer description must not sit at the very end of a
# verbal line - the description would have no room and would lose its
# alignment. In that case the verbal line breaks BEFORE the word carrying
# the symbol, so symbol and description start together on the next line.
# Realised by inserting the hard-break character, which the renderer
# already honours.

apply_main_break_hints <- function(ann, mm_matches, preliminary,
                                   text_body_width, min_description,
                                   one_per_row = TRUE,
                                   anchor_chars = character(0),
                                   closing_first = FALSE,
                                   mark_breaks = NULL, early_off = NULL) {
	if (nrow(mm_matches) == 0 || !is.finite(text_body_width)) return(ann)
	for (main_row in unique(mm_matches$main_row)) {
		# A row that never wraps must not get a hard break either - the
		# hint would turn a deliberately single-line row into two lines
		# (user comment 205_005 GAT K1, 2026-08-17).
		if (!isTRUE(ann$wrap[main_row])) next
		cache <- preliminary[[main_row]]
		if (is.null(cache) || nrow(cache$positions) == 0) next
		positions <- cache$positions
		graphemes <- helper_text_graphemes_split(ann$text[main_row])
		breaks <- integer(0)
		splits <- list()
		askers <- list()
		# two typed marks folded into one are one mark here: asked once
		my_matches <- unique(mm_matches[mm_matches$main_row == main_row, c("layer_row", "char", "layer_occurrence", "main_row", "main_occurrence"), drop = FALSE])
		# rule i: a description that came out on two lines without a rectangle asks its verbal line to break
		# in front of its mark; the mark is named by its place in the printed row, never by a typed count
		forced <- .search_wrap_asked(main_row, mark_breaks)
		for (k in seq_len(nrow(my_matches) + nrow(forced))) {
			asker <- NA_character_
			if (k > nrow(my_matches)) {
				asked <- forced[k - nrow(my_matches), , drop = FALSE]
				if (identical(asked$kind, "close")) {
					# in front of the word that carries the closing mark; the marks of that word stay with it
					index <- .mark_place(.mark_kind(graphemes), asked$close_char, asked$close_n)
					if (is.na(index) || index <= 1L) next
					start <- index
					while (start > 1L && !(graphemes[start - 1L] %in% c(" ", HARD_BREAK_CHAR))) start <- start - 1L
					if (start <= 1L || isTRUE(graphemes[start - 1L] == HARD_BREAK_CHAR)) next
					if (all(graphemes[seq_len(start - 1L)] %in% c(" ", anchor_chars))) next
					if (sum(graphemes[seq_len(start - 1L)] == "[") > sum(graphemes[seq_len(start - 1L)] == "]")) next
					breaks <- c(breaks, start)
					next
				}
				# read from a print: the typed character and its number in the printed row, so the mark is found by its kind
				index <- .mark_place(.mark_kind(graphemes), asked$char, asked$n)
				hit <- positions[.mark_kind(positions$char) == asked$char, , drop = FALSE]
				hit <- hit[seq_len(nrow(hit)) == asked$n, , drop = FALSE]
				if (is.na(index) || index <= 1L || nrow(hit) == 0) next
				# a mark that also ends the description before it stays where it is: brought down, that description
				# lost its end on its line and the mark stood once where the base form sets it twice (702_001
				# "(0.6)|#S::EIS- (0.5)|": the rest on a second row is the form of the base rule there)
				# (only the mark folded from two typed ones: a mark inside a joined layer row whose description ended
				# earlier comes down with its line, 204_008 "(LARgo)." / "|&#corTI:to.")
				if (isTRUE(asked$wrap) && .main_symbol_folded(main_row, graphemes, index)) next
			} else {
			# only symbols that OPEN a description with text behind it
			layer_row <- my_matches$layer_row[k]
			# the matches count the marks as typed, the layer text is folded: behind a folded seam the mark was looked up
			# one place too far, and a closing mark got the description of the next action (702_001: '(0.2)|' closes
			# 'moves torso ...' and was asked for the room of 'bends torso to the right', measured 25.12.2026)
			layer_char <- my_matches$char[k]
			main_char <- my_matches$char[k]
			layer_at <- my_matches$layer_occurrence[k]
			description <- .description_after_symbol(ann, layer_row, layer_char, layer_at)
			if (description <= 0L) next
			printed <- my_matches$main_occurrence[k]
			hit <- positions[positions$char == main_char &
			                 positions$occurrence == printed, ,
			                 drop = FALSE]
			if (nrow(hit) == 0) next
			# the first word behind the mark has to fit as well: "*establishes" from column 55 ran to 66,
			# and a short description ("|opens") counts when its word does not fit; a figure number is no description
			first_word <- .description_first_word(ann, layer_row, layer_char, layer_at)
			word_fits <- hit$col[1] + first_word <= text_body_width ||
				identical(.mark_kind(my_matches$char[k]), getOption("act.layout.figure.char", "#"))
			if (description < min_description && word_fits) next
			if ((text_body_width - hit$col[1]) >= min_description && word_fits) next
			index <- .mark_place(graphemes, main_char, printed)
			if (is.na(index) || index <= 1L) next
			# a break the finished print showed to be without need is not asked again
			if (.search_early_break_off(main_row, main_char, early_off)) next
			asker <- main_char
			}
			symbol_index <- index
			# Never break INSIDE a marker cluster: the break moves in
			# front of the whole cluster, so "+&" stays together (user
			# report 205_005 GAT line 66, 2026-08-17). Closing marks are
			# the exception: their description ends on the previous line,
			# so they stay in front of the break and only the opening
			# halves travel down (unfold at break, user mock-up 207_024
			# 2026-08-17). Where the caller orders the marks, they follow the
			# lines of their tiers (08.12.2026) and a closing mark can stand
			# behind an opening one: the cluster is then split by role.
			first <- index
			while (first > 1L && graphemes[first - 1L] %in% anchor_chars) first <- first - 1L
			last <- index
			while (last < length(graphemes) && graphemes[last + 1L] %in% anchor_chars) last <- last + 1L
			# a mark that ends the row would stand alone on the new line
			if (last == length(graphemes) || all(graphemes[(last + 1L):length(graphemes)] == " ")) next
			# a mark with nothing but the end of its word behind it ('M*\u00cdrenme' + mark + '.>', 320_001): alone with it on
			# the new line the mark made a numbered line without talk. The mark is inside its word, the whole word travels.
			if (!any(stringr::str_detect(graphemes[(last + 1L):length(graphemes)], "^[\\p{L}\\p{N}(\\[]$"))) {
				start <- first
				while (start > 1L && !(graphemes[start - 1L] %in% c(" ", HARD_BREAK_CHAR))) start <- start - 1L
				if (start <= 1L || isTRUE(graphemes[start - 1L] == HARD_BREAK_CHAR)) next
				if (!any(stringr::str_detect(graphemes[seq_len(start - 1L)], "^[\\p{L}\\p{N}(]$"))) next
				if (sum(graphemes[seq_len(start - 1L)] == "[") > sum(graphemes[seq_len(start - 1L)] == "]")) next
				breaks <- c(breaks, start)
				if (!is.na(asker)) askers[[as.character(start)]] <- c(askers[[as.character(start)]], asker)
				next
			}
			split <- NULL
			if (isTRUE(closing_first)) {
				split <- .cluster_closing_first(ann, mm_matches, main_row,
				                                graphemes, first, last, anchor_chars)
				index <- first + split$closing
			} else {
				while (index > 1L && graphemes[index - 1L] %in% anchor_chars) {
					if (.main_symbol_closes(ann, mm_matches, main_row, graphemes, index - 1L,
					                        anchor_chars)) break
					index <- index - 1L
				}
			}
			if (index <= 1L) next
			# The break goes right BEFORE the symbol - only the mark itself
			# travels to the next line, the word it was attached to stays
			# ("ABro|" -> "ABro" / "|bien ..."). Breaking before the whole
			# word would tear the verbal line apart (user mock-up
			# 2026-08-14).
			# A mark INSIDE a word belongs to the word: the whole word
			# travels ("r:o+TAS:?" was split into "r:o" / "+TAS:?", user
			# rule 2026-12-06).
			word_start <- .break_before_word(graphemes, first, anchor_chars,
				hit$col[1] - (symbol_index - first),
				nchar(ann$prefix_cont[main_row]), text_body_width)
			if (!is.na(word_start)) {
				# the word cannot travel when an overlap bracket closes in it in front of the marks: the bracket stays whole on
				# its line, and without a break the description had room for one word at the right edge and went on two lines
				# further down (206_003 '[es M]U:' + marks + 'Y pOco.'). Only then the word is split, once, in front of the
				# first marks behind the bracket: what follows travels whole ('[en ]' / mark + 'TON' + mark + 'ces', 208_032).
				brackets_at <- function(n) sum(graphemes[seq_len(n)] == "[") - sum(graphemes[seq_len(n)] == "]")
				if (brackets_at(word_start - 1L) > 0L && brackets_at(first - 1L) == 0L) {
					cut_first <- max(which(graphemes[seq_len(first - 1L)] == "]")) + 1L
					while (cut_first < first && !(graphemes[cut_first] %in% anchor_chars)) cut_first <- cut_first + 1L
					cut_last <- cut_first
					while (cut_last < length(graphemes) && graphemes[cut_last + 1L] %in% anchor_chars) cut_last <- cut_last + 1L
					if (cut_first < first || isTRUE(closing_first)) {
						split <- .cluster_closing_first(ann, mm_matches, main_row, graphemes, cut_first, cut_last, anchor_chars)
						index <- cut_first + split$closing
						first <- cut_first
					}
					if (!is.null(split) && split$closing > 0L) splits[[as.character(index)]] <- list(first = first, marks = split$graphemes)
				} else {
					index <- word_start
				}
			} else if (first > 1L && last < length(graphemes) && .grapheme_in_word(graphemes, first - 1L) && .grapheme_in_word(graphemes, last + 1L) &&
			           # (a word wider than the line is the one word that is split in front of its mark)
			           !.word_wider_than_line(graphemes, first, last, text_body_width - nchar(ann$prefix_cont[main_row]))) {
				# the word with the marks inside begins its line already or is wider than the line: no break, a word is never
				# cut between its marks (308_003 'coDI' + mark / mark + 'to,>' on two numbered lines)
				next
			} else if (!is.null(split) && split$closing > 0L) {
				splits[[as.character(index)]] <- list(first = first, marks = split$graphemes)
			}
			# no early break inside an overlap bracket, and none where a break stands
			# (asked again on the settled layout, the rule set a second one)
			if (sum(graphemes[seq_len(index - 1L)] == "[") > sum(graphemes[seq_len(index - 1L)] == "]")) next
			if (isTRUE(graphemes[index - 1L] == HARD_BREAK_CHAR) || isTRUE(graphemes[index] == HARD_BREAK_CHAR)) next
			breaks <- c(breaks, index)
			if (!is.na(asker)) askers[[as.character(index)]] <- c(askers[[as.character(index)]], asker)
		}
		if (length(breaks) == 0) next
		breaks <- sort(unique(breaks), decreasing = TRUE)
		# One break per pass: every break shifts everything behind it, so
		# the remaining candidates have to be measured again.
		if (isTRUE(one_per_row)) breaks <- breaks[length(breaks)]
		.search_early_break_note(main_row, unlist(askers[as.character(breaks)]))
		for (position in breaks) {
			split <- splits[[as.character(position)]]
			if (!is.null(split)) {
				graphemes[split$first - 1L + seq_along(split$marks)] <- split$marks
			}
			# A mark that starts a line needs no space behind it - the space
			# only separated it from the following word while it still sat
			# at the end of the previous line (user rule 2026-08-14).
			if (position < length(graphemes) &&
			    stringr::str_detect(graphemes[position + 1L], "^\\s$")) {
				if (graphemes[position] %in% setdiff(anchor_chars, "[")) {
					.MARK$edge_blanks <- union(.MARK$edge_blanks, paste(main_row, graphemes[position],
						stringr::str_extract(paste(graphemes[-seq_len(position + 1L)], collapse = ""), "^[^\\s]{1,6}"), sep = "\u0001"))
				}
				graphemes <- graphemes[-(position + 1L)]
			}
			# a cluster of marks and '=' that already holds a break gets no second one
			edge <- c(anchor_chars, "=", HARD_BREAK_CHAR)
			lo <- position; while (lo > 1L && graphemes[lo - 1L] %in% edge) lo <- lo - 1L
			hi <- position; while (hi < length(graphemes) && graphemes[hi + 1L] %in% edge) hi <- hi + 1L
			if (graphemes[position] %in% edge && any(graphemes[lo:hi] == HARD_BREAK_CHAR)) next
			# a '=' behind the opening mark goes to the upper line: the line never breaks inside marks and '=' (user 26.12.2026, C)
			latch <- position
			while (latch < length(graphemes) && graphemes[latch + 1L] %in% anchor_chars) latch <- latch + 1L
			if (latch < length(graphemes) && graphemes[latch + 1L] == "=" && position > 1L &&
			    graphemes[position - 1L] %in% anchor_chars) {
				graphemes <- append(graphemes[-(latch + 1L)], "=", after = position - 1L)
				position <- position + 1L
			}
			graphemes <- append(graphemes, HARD_BREAK_CHAR, after = position - 1L)
			# remembered, so the break can be taken back when a later break leaves it without a reason
			if (is.null(ann$hint_breaks)) ann$hint_breaks <- NA_character_
			key <- .break_key(graphemes, position)
			ann$hint_breaks[main_row] <- if (is.na(ann$hint_breaks[main_row])) as.character(key) else paste(ann$hint_breaks[main_row], key, sep = ",")
		}
		ann$text[main_row] <- paste(graphemes, collapse = "")
	}
	ann
}

# Where a break stands, counted in the graphemes that no later step adds or takes away (blanks, fill and breaks do not count).
.break_key <- function(graphemes, index) {
	sum(!(graphemes[seq_len(index - 1L)] %in% c(" ", "_", HARD_BREAK_CHAR)))
}

# An early break (rule 2.3) whose reason is gone: it was set where the mark stood near the right edge, and a break set
# later in front of it left the line above short ("todas seguiditas +" / "|en la OTra+ diagonAl.|", 706_002;
# "segui|m*os" / "VIAj|e.", 208_032). Both lines fit on one and the description has its room there: the break goes.
# Rule 2.3 is asked again afterwards on the layout that stays.
.drop_stale_hint_breaks <- function(ann, measured, anchor_chars, text_body_width, min_description) {
	if (is.null(ann$hint_breaks)) return(ann)
	marks <- setdiff(anchor_chars, "[")
	for (r in which(ann$is_main %in% TRUE & ann$wrap %in% TRUE & !is.na(ann$hint_breaks))) {
		cache <- measured[[r]]
		if (is.null(cache) || length(cache$lines) < 2L || is.na(ann$text[r])) next
		graphemes <- helper_text_graphemes_split(ann$text[r])
		keys <- suppressWarnings(as.integer(strsplit(ann$hint_breaks[r], ",", fixed = TRUE)[[1]]))
		pad <- nchar(ann$prefix_cont[r])
		line_graphemes <- lapply(cache$lines, function(line) {
			g <- helper_text_graphemes_split(line)
			g[seq_along(g) > pad]
		})
		ends <- cumsum(vapply(line_graphemes, function(g) sum(.run_counted(g, anchor_chars)), integer(1)))
		counted <- cumsum(.run_counted(graphemes, anchor_chars))
		for (b in which(graphemes == HARD_BREAK_CHAR)) {
			if (b <= 1L || b >= length(graphemes) || !(.break_key(graphemes, b) %in% keys)) next
			k <- match(counted[b - 1L], ends)
			if (is.na(k) || k >= length(cache$lines)) next
			upper <- stringr::str_trim(paste(line_graphemes[[k]], collapse = ""), side = "right")
			lower <- line_graphemes[[k + 1L]]
			lower <- lower[seq_len(max(which(!stringr::str_detect(lower, "^\\s$")), 0L))]
			if (nchar(upper) == 0L || length(lower) == 0L || all(helper_text_graphemes_split(upper) %in% c(" ", marks))) next
			glue <- if (graphemes[b - 1L] %in% marks && graphemes[b + 1L] %in% marks) 0L else 1L
			first_mark <- which(lower %in% marks)
			if (length(first_mark) == 0L) next
			column <- pad + nchar(upper) + glue + first_mark[1]
			if (pad + nchar(upper) + glue + length(lower) > text_body_width) next
			if (text_body_width - column < min_description) next
			ann$text[r] <- paste(if (glue == 0L || graphemes[b - 1L] == " ") graphemes[-b] else replace(graphemes, b, " "), collapse = "")
			break
		}
	}
	ann
}

.word_wider_than_line <- function(graphemes, first, last, room) {
	start <- first
	while (start > 1L && !.word_boundary_at(graphemes, start - 1L)) start <- start - 1L
	end <- last
	while (end < length(graphemes) && !.word_boundary_at(graphemes, end + 1L)) end <- end + 1L
	end - start + 1L > room
}

# Where an early break goes when the mark cluster at `index` sits inside a
# word: in front of the word. NA when the cluster is not inside a word, the
# word already begins its printed line (`column` = printed column of
# `index`), or the word is wider than a line - only then a word is split.
.break_before_word <- function(graphemes, index, anchor_chars, column, pad, width) {
	count <- length(graphemes)
	first <- index
	while (first > 1L && graphemes[first - 1L] %in% anchor_chars) first <- first - 1L
	last <- index
	while (last < count && graphemes[last + 1L] %in% anchor_chars) last <- last + 1L
	if (first <= 1L || last >= count) return(NA_integer_)
	if (!.grapheme_in_word(graphemes, first - 1L) || !.grapheme_in_word(graphemes, last + 1L)) return(NA_integer_)
	start <- first
	while (start > 1L && !.word_boundary_at(graphemes, start - 1L)) start <- start - 1L
	end <- last
	while (end < count && !.word_boundary_at(graphemes, end + 1L)) end <- end + 1L
	if (start <= 1L) return(NA_integer_)
	if (end - start + 1L > width - pad) return(NA_integer_)
	if (is.na(column) || column - (index - start) <= pad + 1L) return(NA_integer_)
	start
}

# The marks first..last of a cluster split by an early break: the closing
# ones in front, then the rest, each part in the order it stands. A closing
# mark behind an equal mark that does not close stays behind it - moved, the
# two would swap their matches.
.cluster_closing_first <- function(ann, mm_matches, main_row,
                                   graphemes, first, last, anchor_chars) {
	at <- first:last
	closes <- vapply(at, function(index) {
		.main_symbol_closes(ann, mm_matches, main_row, graphemes,
		                    index, anchor_chars)
	}, logical(1))
	for (j in which(closes)) {
		before <- seq_len(j - 1L)
		if (any(!closes[before] & graphemes[at[before]] == graphemes[at[j]])) closes[j] <- FALSE
	}
	list(graphemes = graphemes[at][order(!closes, at)], closing = sum(closes))
}

# Length of the description a symbol OPENS. A symbol counts as opening
# when a word follows it directly (no space) - "|moves ..." opens,
# "... position|" closes. Only opening symbols need room behind them.
.description_after_symbol <- function(ann, row, char, occurrence) {
	graphemes <- helper_text_graphemes_split(ann$text[row])
	index <- .mark_place(graphemes, char, occurrence)
	if (is.na(index) || index >= length(graphemes)) return(0L)
	following <- graphemes[index + 1L]
	if (stringr::str_detect(following, "^\\s$")) return(0L)
	rest <- graphemes[(index + 1L):length(graphemes)]
	stop_at <- which(.mark_kind(rest) == .mark_kind(char))[1]
	if (is.na(stop_at)) length(rest) else stop_at - 1L
}

# Length of the first word of the description a symbol opens (the mark itself not counted).
.description_first_word <- function(ann, row, char, occurrence) {
	graphemes <- helper_text_graphemes_split(ann$text[row])
	index <- .mark_place(graphemes, char, occurrence)
	if (is.na(index) || index >= length(graphemes)) return(0L)
	rest <- graphemes[(index + 1L):length(graphemes)]
	stop_at <- which(stringr::str_detect(rest, "^\\s$") | .mark_kind(rest) == .mark_kind(char))[1]
	if (is.na(stop_at)) length(rest) else stop_at - 1L
}

# ===== BREAK INSIDE A RUN OF MARKS AND PAUSES =====
# A run of marks and pauses without blanks ("+%(0.7)&(0.6)") is one word for
# the renderer and wraps as a whole (user comments 212_001, 08.12.2026:
# keep the nonverbal annotations together, splitting pauses is fine). At every
# line break of a verbal row the run in front of the break and the run behind
# it may break between their pieces instead: the place that tears the fewest
# layer descriptions wins, and of those the last one that fits; no line ends
# with an opening mark. A folded mark at the end stands twice
# (`.folds_across_break()`). One change per row and pass, kept only when the
# row measured again breaks there without a line more.

.apply_run_breaks <- function(ann, measured, mm_matches, anchor_chars, text_body_width, measure_row) {
	if (is.null(mm_matches) || nrow(mm_matches) == 0 ||
	    !is.finite(text_body_width)) return(ann)
	marks <- setdiff(anchor_chars, "[")
	blank <- function(g) stringr::str_detect(g, "^\\s$")
	for (r in unique(mm_matches$main_row)) {
		if (!isTRUE(ann$is_main[r]) || !isTRUE(ann$wrap[r]) || is.na(ann$text[r])) next
		cache <- measured[[r]]
		if (is.null(cache) || length(cache$lines) < 2L) next
		graphemes <- helper_text_graphemes_split(ann$text[r])
		count <- length(graphemes)
		pad <- nchar(ann$prefix_cont[r])
		counted <- .run_counted(graphemes, anchor_chars)
		text_at <- which(counted)
		counted_in_lines <- function(lines) {
			vapply(lines, function(line) {
				line_g <- helper_text_graphemes_split(line)
				sum(.run_counted(line_g[seq_along(line_g) > pad], anchor_chars))
			}, integer(1), USE.NAMES = FALSE)
		}
		printed <- counted_in_lines(cache$lines)
		roles <- NULL
		spans <- NULL
		for (k in seq_len(length(cache$lines) - 1L)) {
			before <- sum(printed[seq_len(k)])
			if (before + 1L > length(text_at)) break
			start <- text_at[before + 1L]
			line_first <- text_at[sum(printed[seq_len(k - 1L)]) + 1L]
			blanks <- 0L
			while (start - blanks - 1L >= 1L && blank(graphemes[start - blanks - 1L])) {
				blanks <- blanks + 1L
			}
			# only where the wrap broke at blanks: a hard break is meant, and a
			# word split by the renderer is no run
			if (blanks == 0L || start - blanks - 1L < 1L ||
			    graphemes[start - blanks - 1L] == HARD_BREAK_CHAR) next
			head_end <- start
			while (head_end < count && !blank(graphemes[head_end + 1L]) &&
			       graphemes[head_end + 1L] != HARD_BREAK_CHAR) {
				head_end <- head_end + 1L
			}
			tail_end <- start - blanks - 1L
			tail_start <- tail_end
			while (tail_start > 1L && !blank(graphemes[tail_start - 1L]) &&
			       graphemes[tail_start - 1L] != HARD_BREAK_CHAR) {
				tail_start <- tail_start - 1L
			}
			room <- text_body_width -
				length(helper_text_graphemes_split(cache$lines[k])) - blanks
			down <- if (tail_end > tail_start) seq(tail_start + 1L, tail_end) else integer(0)
			up <- if (room >= 1L && head_end > start) {
				seq(start + 1L, min(head_end, start + room))
			} else {
				integer(0)
			}
			if (length(down) + length(up) == 0L) next
			if (is.null(roles)) {
				roles <- .main_mark_roles(ann, mm_matches, r, graphemes,
				                          marks, anchor_chars)
				spans <- .main_row_spans(ann, mm_matches, r, graphemes)
				# a seam mark of a layer row ("...RL+turns ...") ends one
				# description and begins the next; its match reads only the
				# opening (206_003, "+&" behind "(2.0)", 08.12.2026)
				inside <- function(x) {
					x <- x[is.finite(x)]
					as.integer(x[x >= 1 & x <= count])
				}
				roles$opens[inside(spans$open)] <- TRUE
				roles$closes[inside(spans$close)] <- TRUE
			}
			candidates <- c(down, up)
			candidates <- candidates[vapply(candidates, function(p) {
				.run_break_allowed(graphemes, p, marks, roles)
			}, logical(1))]
			if (length(candidates) == 0L) next
			# torn descriptions when the line breaks in front of `p`; NA when an
			# opening mark would end the line
			torn <- function(p) {
				q <- p - 1L
				while (q >= 1L && blank(graphemes[q])) q <- q - 1L
				tail_at <- integer(0)
				while (q >= 1L && graphemes[q] %in% marks) {
					tail_at <- c(tail_at, q)
					q <- q - 1L
				}
				if (any(roles$opens[tail_at] & !roles$closes[tail_at])) return(NA_integer_)
				folded <- tail_at[roles$opens[tail_at] & roles$closes[tail_at]]
				torn_here <- sum(spans$open < p & spans$close >= p & !(spans$open %in% folded))
				# no closing mark is pulled up onto line k whose description does
				# not fit behind its opening mark there: it would wrap in its
				# block and leave blanks at the end of the verbal line (207_024,
				# 208_037, 08.12.2026; user rule: no empty end of a verbal line
				# above a running description)
				if (p > start) {
					pulled <- which(spans$close >= start & spans$close < p &
					                spans$open >= line_first & is.finite(spans$open))
					for (s in pulled) {
						at <- spans$open[s]
						hit <- cache$positions[cache$positions$line == k &
						                       cache$positions$char == graphemes[at] &
						                       cache$positions$occurrence ==
						                       	sum(graphemes[seq_len(at)] == graphemes[at]), ,
						                       drop = FALSE]
						if (nrow(hit) == 0L ||
						    hit$col[1] + spans$size[s] + 1L > text_body_width) {
							return(NA_integer_)
						}
					}
				}
				torn_here
			}
			score <- vapply(c(candidates, start), torn, integer(1))
			now <- score[length(score)]
			score <- score[-length(score)]
			# on a tie the last place that fits wins only across a typed blank:
			# behind fill blanks a pulled-up mark only leaves a gap (208_037,
			# "con ESte.           +", 08.12.2026)
			better <- !is.na(score) & (is.na(now) | score < now |
				(score == now & candidates > start & blanks <= 1L))
			if (!any(better)) next
			for (p in candidates[better][order(score[better], -candidates[better])]) {
				tried <- ann
				tried$text[r] <- paste(append(graphemes, HARD_BREAK_CHAR,
				                              after = p - 1L), collapse = "")
				again <- measure_row(tried, r)
				if (length(again$lines) <= length(cache$lines) &&
				    length(again$lines) > k &&
				    sum(counted_in_lines(again$lines[seq_len(k)])) ==
				    sum(counted[seq_len(p - 1L)])) {
					ann <- tried
					break
				}
			}
			if (!identical(ann$text[r], paste(graphemes, collapse = ""))) break
		}
	}
	ann
}

# A description a few columns too long for the room between its two marks on
# one verbal line gets these columns as blanks in front of the closing mark;
# what follows the closing mark on that line goes to the next line (user
# 14.12.2026, 702_001 line 04: two blanks instead of a whole line). The
# widening cannot do it: the run behind the mark wraps as a whole, the mark
# leaves the line and rule 3.6 takes the blanks back. At most `max_blanks`;
# kept only when the row gets no line more and the description then fits.
.widen_small_shortage <- function(ann, measured, mm_matches, anchor_chars,
                                  text_body_width, measure_row, max_blanks) {
	marks <- setdiff(anchor_chars, "[")
	for (r in unique(mm_matches$main_row)) {
		if (!isTRUE(ann$is_main[r]) || !isTRUE(ann$wrap[r]) || is.na(ann$text[r])) next
		for (attempt in seq_len(6L)) {
			cache <- measured[[r]]
			if (is.null(cache)) break
			graphemes <- helper_text_graphemes_split(ann$text[r])
			count <- length(graphemes)
			spans <- .main_row_spans(ann, mm_matches, r, graphemes)
			spans <- spans[is.finite(spans$open) & is.finite(spans$close) & spans$close > spans$open, , drop = FALSE]
			changed <- FALSE
			for (s in seq_len(nrow(spans))) {
				at_open <- spans$open[s]
				at_close <- spans$close[s]
				open_hit <- .position_of_mark(cache, graphemes[at_open], sum(graphemes[seq_len(at_open)] == graphemes[at_open]))
				close_hit <- .position_of_mark(cache, graphemes[at_close], sum(graphemes[seq_len(at_close)] == graphemes[at_close]))
				if (is.null(open_hit) || is.null(close_hit) || open_hit$line != close_hit$line) next
				short <- open_hit$col + spans$size[s] + 1L - close_hit$col
				if (short < 1L || short > max_blanks) next
				if (open_hit$col + spans$size[s] + 1L > text_body_width) next
				first <- at_close
				while (first - 1L > at_open && graphemes[first - 1L] %in% marks) first <- first - 1L
				if (first - 1L <= at_open || .grapheme_in_word(graphemes, first - 1L)) next
				last <- at_close
				while (last < count && graphemes[last + 1L] %in% marks) last <- last + 1L
				tried_g <- append(graphemes, rep(" ", short), after = first - 1L)
				end <- last + short
				if (end < length(tried_g) && tried_g[end + 1L] != HARD_BREAK_CHAR) {
					rest <- end + 1L
					while (rest <= length(tried_g) && tried_g[rest] == " ") rest <- rest + 1L
					stop_at <- rest
					while (stop_at <= length(tried_g) && tried_g[stop_at] != " " && tried_g[stop_at] != HARD_BREAK_CHAR) stop_at <- stop_at + 1L
					# the tail that goes down takes the break behind it along
					if (stop_at <= length(tried_g) && tried_g[stop_at] == HARD_BREAK_CHAR) tried_g <- tried_g[-stop_at]
					tried_g <- append(tried_g, HARD_BREAK_CHAR, after = end)
				}
				tried <- ann
				tried$text[r] <- paste(tried_g, collapse = "")
				again <- measure_row(tried, r)
				if (length(again$lines) > length(cache$lines)) next
				new_close <- .position_of_mark(again, close_hit$char, close_hit$occurrence)
				new_open <- .position_of_mark(again, open_hit$char, open_hit$occurrence)
				if (is.null(new_close) || is.null(new_open) || new_close$line != new_open$line ||
				    new_close$col != new_open$col + spans$size[s] + 1L) next
				ann <- tried
				measured[[r]] <- again
				changed <- TRUE
				break
			}
			if (!changed) break
		}
	}
	ann
}

# A word alone on its line in front of a hard break that sent its marks to the
# next line. The break ("ABro" / "|bien", 2026-08-14) was set on a layout that
# a later break changed: once the word begins its line, the marks stay on it
# (208_001, "sin" alone above "|%&_ |&%ms", 08.12.2026).
.drop_lone_word_breaks <- function(ann, anchor_chars) {
	marks <- setdiff(anchor_chars, "[")
	blank <- function(g) stringr::str_detect(g, "^\\s$")
	for (r in which(ann$is_main %in% TRUE & ann$wrap %in% TRUE)) {
		if (is.na(ann$text[r])) next
		graphemes <- helper_text_graphemes_split(ann$text[r])
		count <- length(graphemes)
		drop <- integer(0)
		for (b in which(graphemes == HARD_BREAK_CHAR)) {
			if (b <= 1L || b >= count) next
			if (!.grapheme_in_word(graphemes, b - 1L) || !(graphemes[b + 1L] %in% marks)) next
			start <- b - 1L
			while (start > 1L && !blank(graphemes[start - 1L]) &&
			       graphemes[start - 1L] != HARD_BREAK_CHAR) {
				start <- start - 1L
			}
			if (start == 1L || graphemes[start - 1L] == HARD_BREAK_CHAR) drop <- c(drop, b)
		}
		if (length(drop) > 0L) ann$text[r] <- paste(graphemes[-drop], collapse = "")
	}
	ann
}

# A printed line of nothing but marks that ends at a hard break: the break
# between the halves of an unfolded mark only helps while the closing half
# stays on the line of its description; wrapped down on its own it makes a
# line of marks (211_008, "|<>" alone, 08.12.2026). The marks join what follows.
.drop_mark_only_breaks <- function(ann, measured, anchor_chars, no_fold = NULL ) {
	marks <- setdiff(anchor_chars, "[")
	for (r in which(ann$is_main %in% TRUE & ann$wrap %in% TRUE)) {
		cache <- measured[[r]]
		if (is.null(cache) || length(cache$lines) < 2L || is.na(ann$text[r])) next
		graphemes <- helper_text_graphemes_split(ann$text[r])
		breaks <- which(graphemes == HARD_BREAK_CHAR)
		if (length(breaks) == 0L) next
		unfolded <- if (is.null(no_fold)) NULL else no_fold[no_fold$row == r, , drop = FALSE]
		closing_half <- opening_half <- integer(0)
		if (!is.null(unfolded) && nrow(unfolded) > 0L) {
			closing_half <- .unfold_half_index(graphemes, unfolded, unfolded$first, r, chars = .no_fold_first(unfolded))
			opening_half <- .unfold_half_index(graphemes, unfolded, unfolded$occurrence, r)
		}
		pad <- nchar(ann$prefix_cont[r])
		line_graphemes <- lapply(cache$lines, function(line) {
			g <- helper_text_graphemes_split(line)
			g[seq_along(g) > pad]
		})
		ends <- cumsum(vapply(line_graphemes, function(g) {
			sum(.run_counted(g, anchor_chars))
		}, integer(1)))
		counted <- cumsum(.run_counted(graphemes, anchor_chars))
		drop <- integer(0)
		for (b in breaks) {
			if (b <= 1L || b >= length(graphemes)) next
			if (!(graphemes[b - 1L] %in% marks) ||
			    !(graphemes[b + 1L] %in% c(marks, "("))) next
			# never between the two halves of one unfolded mark: joined, the
			# mark stands twice on one line and its descriptions slip
			# ("||#no le", 702_001; "+%%jUntos", 706_002; 08.12.2026)
			if (length(closing_half) > 0L) {
				left <- b - 1L
				while (left > 1L && graphemes[left - 1L] %in% marks) left <- left - 1L
				right <- b + 1L
				while (right < length(graphemes) && graphemes[right + 1L] %in% marks) right <- right + 1L
				if (any(closing_half %in% seq(left, b - 1L) &
				        opening_half %in% seq(b + 1L, right))) next
			}
			k <- match(counted[b - 1L], ends)
			if (is.na(k) || k >= length(cache$lines)) next
			shown <- line_graphemes[[k]]
			shown <- shown[!stringr::str_detect(shown, "^\\s$")]
			if (length(shown) > 0L && all(shown %in% marks)) drop <- c(drop, b)
		}
		if (length(drop) > 0L) ann$text[r] <- paste(graphemes[-drop], collapse = "")
	}
	ann
}

# A closing mark that the blanks of a widening pushed onto the next printed
# line goes back to the end of the line it was typed on; its description runs
# on in the rows below ("tirar para|", 207_024, user 09.12.2026, rule 3.6). The
# widening measured a layout that changed after it (later widenings, overlap
# brackets), so this is decided on the layout that stays. Kept only when the
# marks then end the line before and the row gets no line more.
.drop_fill_before_closing <- function(ann, measured, mm_matches, anchor_chars, measure_row) {
	marks <- setdiff(anchor_chars, "[")
	for (r in which(ann$is_main %in% TRUE & ann$wrap %in% TRUE)) {
		cache <- measured[[r]]
		if (is.null(cache) || length(cache$lines) < 2L || is.na(ann$text[r])) next
		graphemes <- helper_text_graphemes_split(ann$text[r])
		blank <- stringr::str_detect(graphemes, "^\\s$")
		for (at in which(graphemes %in% marks)) {
			if (at < 4L || !blank[at - 1L] || !blank[at - 2L]) next
			start <- at - 1L
			while (start > 1L && blank[start - 1L]) start <- start - 1L
			if (start <= 1L || graphemes[start - 1L] == HARD_BREAK_CHAR) next
			last <- at
			while (last < length(graphemes) && graphemes[last + 1L] %in% marks) last <- last + 1L
			closes <- vapply(at:last, function(index) {
				.main_symbol_closes(ann, mm_matches, r, graphemes, index, anchor_chars)
			}, logical(1))
			if (!all(closes)) next
			occurrence <- sum(graphemes[seq_len(at)] == graphemes[at])
			before <- .position_of_mark(cache, graphemes[at], occurrence)
			if (is.null(before) || before$line < 2L) next
			first <- stringr::str_locate(cache$lines[before$line], "\\S")[1, 1]
			if (is.na(first) || before$col != first) next
			pad <- nchar(ann$prefix_cont[r])
			torn <- .breaks_in_words(graphemes, cache$lines, pad, anchor_chars)
			pulled <- graphemes
			# where the rest would then break inside a word ("a" over "[TRAS;",
			# 207_024), it starts the next line as before
			behind <- if (last < length(graphemes) && blank[last + 1L]) {
				replace(graphemes, last + 1L, HARD_BREAK_CHAR)
			} else NULL
			kept <- FALSE
			for (candidate in list(pulled, behind)) {
				if (is.null(candidate)) next
				tried <- ann
				tried_graphemes <- candidate[-seq(start, at - 1L)]
				tried$text[r] <- paste(tried_graphemes, collapse = "")
				again <- measure_row(tried, r)
				after <- .position_of_mark(again, graphemes[at], occurrence)
				if (is.null(after) || after$line != before$line - 1L ||
				    length(again$lines) > length(cache$lines)) next
				if (.breaks_in_words(tried_graphemes, again$lines, pad, anchor_chars) > torn) next
				ann$text[r] <- tried$text[r]
				kept <- TRUE
				break
			}
			if (kept) break
		}
	}
	ann
}

# Printed line breaks that fall inside a word of the text.
.breaks_in_words <- function(graphemes, lines, pad, anchor_chars) {
	counted_at <- which(.run_counted(graphemes, anchor_chars))
	ends <- cumsum(vapply(lines, function(line) {
		g <- helper_text_graphemes_split(line)
		sum(.run_counted(g[seq_along(g) > pad], anchor_chars))
	}, integer(1)))
	torn <- 0L
	for (k in seq_len(length(ends) - 1L)) {
		if (ends[k] < 1L || ends[k] >= length(counted_at)) next
		between <- seq(counted_at[ends[k]], counted_at[ends[k] + 1L])
		if (!any(vapply(between, function(j) .word_boundary_at(graphemes, j), logical(1)))) torn <- torn + 1L
	}
	torn
}

.position_of_mark <- function(cache, char, occurrence) {
	positions <- cache$positions
	hit <- positions[positions$char == char & positions$occurrence == occurrence, , drop = FALSE]
	if (nrow(hit) == 0L) return(NULL)
	hit[1, , drop = FALSE]
}

# The graphemes a printed line and the text share one to one: letters,
# digits, marks and pause brackets. Blanks, latches and fill come and go.
.run_counted <- function(graphemes, anchor_chars) {
	graphemes %in% c(anchor_chars, "(", ")") |
		stringr::str_detect(graphemes, "^[\\p{L}\\p{N}]$")
}

# May a run break in front of grapheme `p`? Between a pause and a mark or two
# pauses, never inside a pause or next to an overlap bracket. Inside a cluster
# of marks only between its closing and its opening marks (marks side by side
# mark one moment; what closes ends the line, what opens starts the next).
.run_break_allowed <- function(graphemes, p, marks, roles) {
	left <- graphemes[p - 1L]
	right <- graphemes[p]
	if (!(left %in% marks || left == ")") || !(right %in% marks || right == "(")) {
		return(FALSE)
	}
	# a bracket that belongs to a word is no pause: 'aTRA:' + marks + '(S);' is one word (204_043)
	if ((right == "(" && !.word_boundary_at(graphemes, p)) || (left == ")" && !.word_boundary_at(graphemes, p - 1L))) return(FALSE)
	# marks inside a word belong to the word ("baJ|AN%|do." stays whole)
	outer <- .run_outer_neighbours(graphemes, p, marks)
	if (.grapheme_in_word(graphemes, outer[1]) &&
	    .grapheme_in_word(graphemes, outer[2])) return(FALSE)
	if (!(left %in% marks && right %in% marks)) return(TRUE)
	first <- p - 1L
	while (first > 1L && graphemes[first - 1L] %in% marks) first <- first - 1L
	last <- p
	while (last < length(graphemes) && graphemes[last + 1L] %in% marks) last <- last + 1L
	left_part <- first:(p - 1L)
	right_part <- p:last
	!any(roles$opens[left_part] & !roles$closes[left_part]) &&
		!any(roles$closes[right_part] & !roles$opens[right_part]) &&
		any(roles$opens[right_part])
}

# Indices of the graphemes just outside the run of marks and pauses that
# holds the break in front of `p` (0 / length + 1 at the ends of the text).
.run_outer_neighbours <- function(graphemes, p, marks) {
	count <- length(graphemes)
	q <- p - 1L
	repeat {
		if (q < 1L) break
		if (graphemes[q] %in% marks) { q <- q - 1L; next }
		if (graphemes[q] == ")" && .word_boundary_at(graphemes, q)) {
			opening <- which(graphemes[seq_len(q - 1L)] == "(")
			if (length(opening) == 0L) break
			q <- max(opening) - 1L
			next
		}
		break
	}
	s <- p
	repeat {
		if (s > count) break
		if (graphemes[s] %in% marks) { s <- s + 1L; next }
		if (graphemes[s] == "(" && .word_boundary_at(graphemes, s)) {
			closing <- which(graphemes[s:count] == ")")
			if (length(closing) == 0L) break
			s <- s + closing[1]
			next
		}
		break
	}
	c(q, s)
}

# What every mark of a main row does: it opens a description, closes one,
# or both (a folded mark). Read from its matched layer marks.
.main_mark_roles <- function(ann, mm_matches, main_row, graphemes,
                             marks, anchor_chars) {
	opens <- logical(length(graphemes))
	closes <- logical(length(graphemes))
	candidates <- mm_matches[mm_matches$main_row == main_row, , drop = FALSE]
	for (at in which(graphemes %in% marks)) {
		g <- graphemes[at]
		occurrence <- sum(graphemes[seq_len(at)] == g)
		mine <- candidates[candidates$char == g, , drop = FALSE]
		for (m in seq_len(nrow(mine))) {
			mapped <- mine$main_occurrence[m]
			if (is.na(mapped) || mapped != occurrence) next
			if (.layer_symbol_opens(ann, mine$layer_row[m], g,
			                        mine$layer_occurrence[m], anchor_chars)) {
				opens[at] <- TRUE
			} else {
				closes[at] <- TRUE
			}
		}
	}
	data.frame(opens = opens, closes = closes)
}

# The layer descriptions that touch a main row: index of the opening and of
# the closing mark in the row's text; -Inf / Inf where that mark lies in an
# earlier / later row or the description runs on without one ("->>").
.main_row_spans <- function(ann, mm_matches, main_row, graphemes) {
	open <- numeric(0)
	close <- numeric(0)
	size <- integer(0)
	mine <- mm_matches[mm_matches$main_row == main_row, , drop = FALSE]
	for (i in unique(mine$layer_row)) {
		chars <- ann$align_chars[i]
		if (is.na(chars) || !nzchar(chars)) next
		layer <- helper_text_graphemes_split(ann$text[i])
		positions <- symbol_positions_in_text(ann$text[i], strsplit(chars, "")[[1]])
		if (nrow(positions) == 0) next
		matches_i <- mm_matches[mm_matches$layer_row == i, , drop = FALSE]
		main_index <- vapply(seq_len(nrow(positions)), function(k) {
			hits <- matches_i[matches_i$char == positions$char[k], , drop = FALSE]
			if (nrow(hits) == 0) return(NA_real_)
			hits <- hits[!is.na(hits$layer_occurrence) & hits$layer_occurrence == positions$occurrence[k], ,
			             drop = FALSE]
			if (nrow(hits) == 0) return(NA_real_)
			here <- hits[hits$main_row == main_row, , drop = FALSE]
			if (nrow(here) == 0) return(if (hits$main_row[1] < main_row) -Inf else Inf)
			occurrence <- here$main_occurrence[1]
			as.numeric(.mark_place(graphemes, here$char[1], occurrence))
		}, numeric(1))
		for (k in seq_len(nrow(positions))) {
			to <- if (k < nrow(positions)) positions$index[k + 1L] else length(layer) + 1L
			between <- if (to - positions$index[k] > 1L) {
				layer[(positions$index[k] + 1L):(to - 1L)]
			} else {
				character(0)
			}
			if (!any(stringr::str_detect(between, "^[\\p{L}\\p{N}]$"))) next
			from_index <- main_index[k]
			to_index <- if (k < nrow(positions)) main_index[k + 1L] else Inf
			if (is.na(from_index)) next
			if (is.na(to_index)) to_index <- Inf
			if (!is.finite(from_index) && !is.finite(to_index)) next
			open <- c(open, from_index)
			close <- c(close, to_index)
			size <- c(size, length(between))
		}
	}
	data.frame(open = open, close = close, size = size)
}

# Unfolded marks get a hard break between their halves: the closing half
# stays on the line where its description ends, the opening half starts
# the next line (user mock-up 207_024, 2026-08-17). Without this break the
# whole cluster is one unbreakable token and wraps down as a block.

.apply_unfold_breaks <- function(ann, no_fold, mm_matches = NULL,
                                 anchor_chars = character(0)) {
	if (is.null(no_fold) || nrow(no_fold) == 0) return(ann)
	for (k in seq_len(nrow(no_fold))) {
		r <- no_fold$row[k]
		# Only MAIN rows carry the hard break; an unfolded layer seam is
		# distributed by its anchors, a break in the layer text would
		# corrupt the close/open role detection.
		if (!isTRUE(ann$is_main[r])) next
		if (!isTRUE(ann$wrap[r])) next
		g <- no_fold$char[k]
		occurrence <- no_fold$occurrence[k]
		graphemes <- helper_text_graphemes_split(ann$text[r])
		index <- .mark_place(graphemes, g, occurrence)
		if (is.na(index) || index <= 1L) next
		# ONE break for the whole cluster (user file 203_002, 2026-12-06:
		# two marks in front of "(1.2)" came out as a line with the first
		# mark alone and a line with the second - two unfolded marks, one
		# break each). It stands in front of the first
		# mark of the cluster that does not close: the closing marks end
		# the upper line, everything that opens starts the lower one.
		cluster <- c(anchor_chars, "=")
		first <- index
		while (first > 1L && graphemes[first - 1L] %in% cluster) first <- first - 1L
		last <- index
		while (last < length(graphemes) && graphemes[last + 1L] %in% cluster) last <- last + 1L
		before <- if (first > 1L) graphemes[first - 1L] else ""
		if (identical(before, HARD_BREAK_CHAR) ||
		    any(graphemes[first:last] == HARD_BREAK_CHAR)) next
		# The halves of an unfolded pair have their role by definition (the
		# first closes, the second opens); the role read from the layer row
		# is wrong while the seam mark of that row is itself folded.
		mine <- no_fold[no_fold$row == r, , drop = FALSE]
		closing_half <- .unfold_half_index(graphemes, mine, mine$first, r, chars = .no_fold_first(mine))
		opening_half <- .unfold_half_index(graphemes, mine, mine$occurrence, r)
		position <- index
		if (first < index) {
			for (at in first:index) {
				if (at %in% opening_half) { position <- at; break }
				if (at %in% closing_half) next
				if (is.null(mm_matches) ||
				    !.main_symbol_closes(ann, mm_matches, r, graphemes, at,
				                         anchor_chars)) {
					position <- at
					break
				}
			}
		}
		# a line never breaks inside a cluster of marks and '=': closing marks, then '=', end the upper line; what opens
		# starts the lower one (user 26.12.2026, K3 and C)
		cluster_at <- first:last
		if (any(graphemes[cluster_at] == "=")) {
			is_latch <- graphemes[cluster_at] == "="
			closes <- vapply(cluster_at, function(at) {
				if (graphemes[at] == "=" || at %in% opening_half) return(FALSE)
				if (at %in% closing_half) return(TRUE)
				!is.null(mm_matches) && .main_symbol_closes(ann, mm_matches, r, graphemes, at, anchor_chars)
			}, logical(1))
			graphemes[cluster_at] <- .marks_kind_order_kept(graphemes[cluster_at],
				c(graphemes[cluster_at][closes], graphemes[cluster_at][is_latch], graphemes[cluster_at][!closes & !is_latch]))
			position <- first + sum(closes) + sum(is_latch)
		}
		if (position <= 1L) next
		# Nothing follows the cluster in this row (the next row is a pause line or another speaker): the half that
		# opens would stand alone on a numbered line ("adeLANte.*%&" / "&", 307_007)
		if (last >= length(graphemes) || all(graphemes[(last + 1L):length(graphemes)] == " ")) next
		graphemes <- append(graphemes, HARD_BREAK_CHAR, after = position - 1L)
		ann$text[r] <- paste(graphemes, collapse = "")
	}
	ann
}

# Where the halves of the unfolded marks `unfolded` (rows of no_fold of main
# row r) stand in the graphemes of the row; NA where one is not found.
.unfold_half_index <- function(graphemes, unfolded, occurrences, r, chars = unfolded$char) {
	vapply(seq_len(nrow(unfolded)), function(j) {
		as.integer(.mark_place(graphemes, chars[j], occurrences[j]))
	}, integer(1))
}

# Role of a main-text mark, derived from its matched layer symbols: it
# CLOSES when at least one match maps onto this rendered occurrence and
# none of the mapped matches opens a description. A still-folded mark
# carries an opening half too and therefore never counts as closing.

# The layer mark is looked up in the layer text as it is folded now, by its
# identity. Marks that stand beside it are passed over: in "+&walks+&"
# the first two open and the last two close, although a mark follows the
# "+" each time; of two equal marks side by side the first closes.

.main_symbol_closes <- function(ann, mm_matches, main_row,
                                graphemes, at, anchor_chars = character(0), lone_follows = TRUE) {
	g <- graphemes[at]
	rendered_occurrence <- sum(graphemes[seq_len(at)] == g)
	candidates <- mm_matches[mm_matches$main_row == main_row &
	                         mm_matches$char == g, , drop = FALSE]
	found <- FALSE
	for (k in seq_len(nrow(candidates))) {
		mapped <- candidates$main_occurrence[k]
		if (is.na(mapped) || mapped != rendered_occurrence) next
		if (.layer_symbol_opens(ann, candidates$layer_row[k], g,
		                        candidates$layer_occurrence[k], anchor_chars)) {
			return(FALSE)
		}
		found <- TRUE
	}
	if (found || !isTRUE(lone_follows)) return(found)
	# a mark without partner goes with the marks it stands with: with the one behind it (it moves along to the next line, 402_009), else the one before
	# ('sin|%&_|%&ms', 208_001: '&' stays with the closing '|%')
	marks <- unique(unlist(strsplit(ann$align_chars[!is.na(ann$align_chars)], "")))
	partnered <- function(p) any(vapply(which(mm_matches$main_row == main_row & mm_matches$char == graphemes[p]), function(k)
		identical(mm_matches$main_occurrence[k],
			sum(graphemes[seq_len(p)] == graphemes[p])), logical(1)))
	for (step in c(1L, -1L)) {
		p <- at + step
		while (p >= 1L && p <= length(graphemes) && graphemes[p] %in% marks) {
			if (partnered(p)) return(.main_symbol_closes(ann, mm_matches, main_row, graphemes, p, anchor_chars, lone_follows = FALSE))
			p <- p + step
		}
	}
	FALSE
}

.layer_symbol_opens <- function(ann, layer_row, char, occurrence,
                                anchor_chars = character(0)) {
	layer <- helper_text_graphemes_split(ann$text[layer_row])
	index <- .mark_place(layer, char,
		occurrence)
	if (is.na(index)) return(FALSE)
	start <- index
	while (start > 1L && layer[start - 1L] %in% anchor_chars) start <- start - 1L
	while (index < length(layer) &&
	       layer[index + 1L] %in% c(anchor_chars, char)) {
		index <- index + 1L
		if (.mark_kind(layer[index]) == .mark_kind(char)) return(FALSE)
	}
	if (index >= length(layer)) return(FALSE)
	if (!stringr::str_detect(layer[index + 1L], "^\\s$")) return(TRUE)
	# typed with a blank, "|<> freeze in position|<>" (211_008, 08.12.2026):
	# marks at the start of a description still open it; behind a word they
	# close
	if (start > 1L && !stringr::str_detect(layer[start - 1L], "^\\s$")) return(FALSE)
	after <- index + 1L
	while (after < length(layer) && stringr::str_detect(layer[after], "^\\s$")) after <- after + 1L
	stringr::str_detect(layer[after], "^[\\p{L}\\p{N}]$")
}

.layer_symbol_inner <- function(ann, layer_row, char, occurrence, anchor_chars = character(0)) {
	layer <- helper_text_graphemes_split(ann$text[layer_row])
	index <- .mark_place(layer, char, occurrence)
	if (is.na(index)) return(FALSE)
	while (index > 1L && layer[index - 1L] %in% anchor_chars) index <- index - 1L
	index > 1L && any(stringr::str_detect(layer[seq_len(index - 1L)], "^[\\p{L}\\p{N}]$"))
}

# Where the mark `char` stands in the graphemes of a text: its place `number` (1, or 2 for the second place of
# a mark doubled at a line break; for a typed character without identity its number among that character).
# The ONE lookup of a mark by its identity.
.mark_place <- function(graphemes, char, number = 1L) {
	hits <- which(graphemes == char)
	if (is.na(number) || length(hits) < number) return(NA_integer_)
	hits[number]
}

# ===== REFERENCE MAIN RESOLUTION =====
# Layer rows are matched to the main-tier row with the largest TEMPORAL
# overlap - not by walk-back in sort order. Layers that start before their
# main (continued gestures, leading annotations) still find the right main.
# Fallbacks: last preceding main, then first main of the transcript.

resolve_reference_main <- function(ann) {
	n <- nrow(ann)
	ref <- rep(NA_integer_, n)
	main_rows <- which(ann$is_main)
	if (length(main_rows) == 0) return(ref)
	base_lower <- tolower(sub("#.*$", "", ann$tierName))
	main_names_lower <- tolower(ann$tierName[main_rows])
	for (i in seq_len(n)) {
		if (ann$is_main[i]) {
			ref[i] <- i
			next
		}
		overlap <- pmin(ann$endsec[main_rows], ann$endsec[i]) -
		           pmax(ann$startsec[main_rows], ann$startsec[i])
		candidates <- which(overlap > 0)
		if (length(candidates) > 0) {
			base_hits <- candidates[main_names_lower[candidates] == base_lower[i]]
			pool <- if (length(base_hits) > 0) base_hits else candidates
			best_overlap <- max(overlap[pool])
			pool <- pool[overlap[pool] >= best_overlap - 1e-9]
			ref[i] <- main_rows[max(pool)]
		} else {
			preceding <- main_rows[main_rows < i]
			ref[i] <- if (length(preceding) > 0) max(preceding) else main_rows[1]
		}
	}
	ref
}

# The verbal row the transcript begins with.
.first_main_row <- function(ann) {
	main_rows <- which(ann$is_main %in% TRUE)
	if (length(main_rows) == 0L) return(NA_integer_)
	main_rows[which.min(ann$startsec[main_rows])]
}

# Layer rows that lead the transcript: they begin before the first verbal
# annotation, or carry the mark ">>" (begun before the excerpt) and begin
# no later than the first verbal row ends. Mondada writes such an action
# under the first line, from the left edge of the text.
.leads_transcript <- function(ann) {
	first_main <- .first_main_row(ann)
	if (is.na(first_main)) return(rep(FALSE, nrow(ann)))
	marked <- stringr::str_detect(stringr::str_trim(ann$content), "^>>")
	!(ann$is_main %in% TRUE) & !is.na(ann$align_mode) &
		!(ann$align_mode %in% "point") &
		!is.na(ann$align_chars) & nzchar(ann$align_chars) &
		(ann$startsec < ann$startsec[first_main] - 0.02 |
		 (marked %in% TRUE & ann$startsec <= ann$endsec[first_main]))
}

# ===== SCORE MODE: CONCATENATION AND LINE NUMBERS =====
# Score mode (Mondada partitur): annotations of the same tier are joined
# into one flowing row. Seamless boundaries (<= 0.02s) always join; across
# larger gaps MAIN tiers join unless another main tier's annotation STARTS
# inside the gap (= turn change breaks the flow; the pause itself is
# already written as GAT notation at the fragment end). Layer tiers join
# unconditionally (their lines are re-distributed per target main line by
# the interleaver). Separator: no space when a boundary grapheme is an
# anchor char - EXCEPT layer joins across a real gap, which always get a
# space so that two boundary symbols stay separate and match main symbols
# monotonically (F1/F2, user GO 2026-08-13).
#
# Because joined rows span time gaps, plain whole-row interpolation would
# skew symbol times. Each joined row therefore carries a symbol time table
# (char, occurrence, time, index, fragment_start, flush_candidate) built
# per ORIGINAL fragment; matching and pairing use it when present.

.is_pause_only_content <- function(x, anchor_char_set) {
	if (is.na(x)) return(FALSE)
	stripped <- gsub("\\((?:[0-9.]+|[.\\-]{1,3})\\)", "", x)
	stripped <- gsub("[[:space:]]", "", stripped)
	g <- strsplit(stripped, "")[[1]]
	length(g) == 0 || all(g %in% anchor_char_set)
}

concatenate_mondada_rows <- function(ann, anchor_char_set,
                                     layer_seam = 0.08,
                                     pause_only = FALSE,
                                     pause_line_limit = Inf, layer_join = TRUE) {
	# pause_only (GAT exception, user decision 2026-08-17): ONLY verbal
	# annotations consisting of nothing but pauses and annotation symbols
	# are joined into one line; everything else keeps one line per
	# annotation, and layer rows are never joined.
	is_pause_only <- function(x) {
		.is_pause_only_content(x, anchor_char_set)
	}
	ann <- .drop_typed_fill(ann)
	ann <- .seam_open_mark_supplied(ann, anchor_char_set)
	# (not for the validation, `layer_join` FALSE: it reads the marks by their number in the annotation as typed. A mark
	# set at the start of the next line counted there as its first mark, and every mark of the annotation was read
	# one mark on - 208_001, three typed marks and four in the row. The seam gives the mark of the annotation before.)
	if (isTRUE(pause_only) && isTRUE(layer_join)) ann <- .open_marks_to_next_line(ann, anchor_char_set)
	pause_row <- if (isTRUE(pause_only)) rep(FALSE, nrow(ann)) else .mondada_turn_pause_rows(ann, anchor_char_set)
	# pause rows that would stand directly after each other are ONE numbered row, whoever's tier they are typed on and
	# with or without a gap between them, as long as nobody talks in between (user 28.12.2026: '(1.5) (1.5)')
	pause_run <- .mondada_pause_runs(ann, pause_row)
	ann$tierName <- pause_run$tier
	# ... and the mark of an action that ENDS where the row of a pause meets a row of talk, typed once at the start of
	# the second row, also ends the first (rule 3.4: a shared border at a line break stands twice)
	if (any(pause_row)) ann <- .close_marks_at_row_end(ann, anchor_char_set, pause_row)
	# the row of a pause is a line of its own like a line of gat: the mark of an action that begins with it, typed
	# behind the talk before, begins that row (205_016 'tro.||' + '(0.1)|': the comma row stood under the talk)
	if (any(pause_row) && isTRUE(layer_join)) ann <- .open_marks_to_next_line(ann, anchor_char_set, into = which(pause_row))
	main_fragment_starts <- ann$startsec[ann$is_main]
	if (nrow(ann) < 2) {
		ann <- .attach_symbol_time_tables(ann, NULL, anchor_char_set)
		ann$fragments <- lapply(seq_len(nrow(ann)), function(i) {
			.fragment_of_row(ann, i)
		})
		attr(ann, "main_fragment_starts") <- main_fragment_starts
		return(ann)
	}
	seam_tolerance <- .MARK_SEAM
	# Layer fragments use the merge-guard tolerance instead: a latch or a
	# boundary within 0.08 s still denotes the same point (user comments
	# 207_021 K0/K2, 2026-08-17); the verbal seam stays strict.
	fragment_rows <- lapply(seq_len(nrow(ann)), function(i) {
		.fragment_of_row(ann, i)
	})
	keep <- rep(TRUE, nrow(ann))
	last_of_tier <- list()
	# Where a verbal row of a speaker begins. A joined translation or gloss ends
	# there too: a verbal row can end for a reason the layer does not see (an
	# annotation that opens with "[" into a younger turn), and the joined row then
	# ran over two turns - all its parts were set under the second (406_002).
	main_row_starts <- list()
	# gat keeps one row per layer annotation - except where one action hands
	# over to the next at a point the verbal line does not mark: printed as
	# two rows, the second began at the left edge under the first although
	# it begins later. Joined, the two follow each other in one line, the
	# unmarked change between them (user file 706_002, 2026-12-01).
	unmarked_seams <- if (isTRUE(pause_only)) {
		.unmarked_seam_rows(ann, anchor_char_set)
	} else {
		integer(0)
	}
	for (i in seq_len(nrow(ann))) {
		tier <- ann$tierName[i]
		previous <- last_of_tier[[tier]]
		join <- FALSE
		gap <- NA_real_
		if (!is.null(previous) && !is.na(ann$content[i]) &&
		    !is.na(ann$content[previous])) {
			gap <- ann$startsec[i] - ann$endsec[previous]
			seam_i <- if (ann$is_main[i]) seam_tolerance else layer_seam
			if (pause_row[i] || pause_row[previous]) {
				# the pause between two speakers stands on a row of its own; pauses of one such run stay together
				join <- pause_row[i] && pause_row[previous] && (gap <= seam_i || pause_run$follows[i])
			} else if (!ann$is_main[i] && .pause_row_between(ann, pause_row, previous, i)) {
				# a layer row does not run on across the row of such a pause: its two parts stand under two rows
				join <- FALSE
				# the upper part ends without its closing mark when the action was typed open up to the next one
				# ('\u25a1...' before '\u25a1steps fwd'): it goes on into the pause row and says so (rule 4.2)
				upper <- stringr::str_trim(ann$content[previous], side = "right")
				open_part <- stringr::str_trim(fragment_rows[[previous]]$content[nrow(fragment_rows[[previous]])])
				own_marks <- c(anchor_char_set, if (!is.na(ann$align_chars[previous])) strsplit(ann$align_chars[previous], "")[[1]])
				# not where both parts stand under one run of pause rows, printed as one line: the action does not leave its line
				# (205_005 '|.....|places RH on her right thigh|' under '|(0.2)|(0.1)')
				pause_at <- function(t) which(pause_row & ann$is_main %in% TRUE & ann$startsec <= t + 0.02 & ann$endsec > t + 0.02)[1]
				from_pause <- pause_at(ann$startsec[previous])
				to_pause <- pause_at(ann$startsec[i])
				one_run <- !is.na(from_pause) && !is.na(to_pause) && ann$tierName[from_pause] == ann$tierName[to_pause] &&
					all(pause_row[ann$is_main %in% TRUE & ann$tierName == ann$tierName[from_pause] &
						ann$startsec >= ann$startsec[from_pause] & ann$startsec <= ann$startsec[to_pause]])
				if (gap <= layer_seam && !one_run && !.layer_is_plain(ann$align_chars[i], ann$align_mode[i]) && !(ann$align_mode[i] %in% "point") && nzchar(upper) &&
				    stringr::str_sub(open_part, 1L, 1L) %in% own_marks && sum(helper_text_graphemes_split(open_part) %in% own_marks) == 1L &&
				    !(stringr::str_sub(upper, -1L) %in% c(anchor_char_set, ">"))) {
					ann$content[previous] <- paste0(upper, "->")
					last_fragment <- nrow(fragment_rows[[previous]])
					fragment_rows[[previous]]$content[last_fragment] <- paste0(stringr::str_trim(fragment_rows[[previous]]$content[last_fragment], side = "right"), "->")
				}
			} else if (ann$is_main[i] && !is.null(ann$number_lines) &&
			    !identical(isTRUE(ann$number_lines[i]),
			               isTRUE(ann$number_lines[previous]))) {
				# the line that begins the numbering starts a row of its own
				join <- FALSE
			} else if (ann$is_main[i] && isTRUE(ann$table_break[i])) {
				# a table stands in front of this row
				join <- FALSE
			} else if (i %in% unmarked_seams && gap <= seam_i) {
				join <- TRUE
			} else if (isTRUE(pause_only) &&
			    ((!ann$is_main[i] && .layer_is_plain(ann$align_chars[i], ann$align_mode[i])) ||
			     (ann$is_main[i] && (!is_pause_only(ann$content[i]) ||
			     !is_pause_only(ann$content[previous]))))) {
				join <- FALSE
			} else if (isTRUE(pause_only) && !ann$is_main[i] && !isTRUE(layer_join)) {
				# the interface for the validation answers per annotation (helper_layout_symbol_matches())
				join <- FALSE
			} else if (isTRUE(pause_only) && !ann$is_main[i]) {
				join <- !any(ann$is_main & ann$startsec > ann$startsec[previous] + 0.02 & ann$startsec <= ann$startsec[i] + 0.02)
				# Both actions typed with their marks, and a verbal annotation that begins just behind the second (within the
				# tolerance of the tier) opens with the mark of the tier: that mark begins the second action, which stands
				# under that line ("+...+" ends at "ij?+#", "+squeezes+" begins at "#+(0.2)")
				behind <- which(ann$is_main & ann$startsec > ann$startsec[i] + 0.02 & ann$startsec <= ann$startsec[i] + min(seam_i, 0.1))
				if (join && length(behind) > 0L && !is.na(ann$align_chars[i])) {
					chars <- helper_text_graphemes_split(ann$align_chars[i])
					upper <- stringr::str_trim(ann$content[previous])
					lower <- stringr::str_trim(ann$content[i])
					head <- stringr::str_extract(stringr::str_trim(ann$content[behind]), "^[^\\p{L}\\p{N}\\s(<\\[]+")
					mark <- stringr::str_sub(lower, 1L, 1L)
					if (mark %in% chars && identical(stringr::str_sub(upper, -1L), mark) && any(!is.na(head) & stringr::str_detect(head, stringr::fixed(mark)))) join <- FALSE
				}
				# ... and only while the joined row fits one line, as a run of pauses does: a row that wraps tears its second
				# description ('\u00b0turns upper body to the left\u00b0 \u2022gazes over her shoulder' / 'at StuL\u2022', 203_023). Before
				# the talk begins nothing is joined across a gap: each chain of actions starts its row (1803_001)
				inside <- any(ann$is_main & ann$startsec <= ann$startsec[previous] + 0.02 & ann$endsec > ann$startsec[previous])
				join <- join && (inside || gap <= seam_i) &&
					nchar(ann$content[previous]) + 1L + nchar(ann$content[i]) <= pause_line_limit - nchar(ann$prefix_first[i])
			} else if (isTRUE(pause_only) && ann$is_main[i]) {
				# pause runs join unless a NON-pause main starts in the gap
				turn_break <- any(ann$is_main &
				                  !vapply(ann$content, is_pause_only, logical(1)) &
				                  ann$startsec > ann$endsec[previous] &
				                  ann$startsec < ann$startsec[i])
				# ... and only while the joined line still fits the
				# transcript width - a pause run never wraps, so the join
				# starts a NEW line instead of growing a mega block
				# (user comment 205_005, 2026-08-17).
				fits <- nchar(ann$content[previous]) + 1L +
					nchar(ann$content[i]) <=
					pause_line_limit - nchar(ann$prefix_first[i])
				join <- !turn_break && fits
			} else if (!ann$is_main[i] && .layer_is_plain(ann$align_chars[i], ann$align_mode[i])) {
				# a translation or gloss stays one row per annotation, printed
				# under the line on which ITS utterance ends (user decision
				# 2026-10-05), unless its style says join (2026-10-11): then
				# it joins within the turn of its own speaker - a main row
				# of ANOTHER speaker starting in the gap ends the joined row
				base_of <- function(x) tolower(sub("#.*$", "", x))
				# the verbal tier may carry a name behind the speaker ('TeaF-Chiara' with 'teaf#trans-en'): without it the
				# row starts were not found and a translation ran on under the turn before (801_010_21)
				starts_of <- function(b) {
					keys <- names(main_row_starts)
					unlist(main_row_starts[keys == b | stringr::str_starts(keys, stringr::fixed(paste0(b, "-")))], use.names = FALSE)
				}
				join <- isTRUE(ann$join[i]) &&
					!any(ann$is_main & base_of(ann$tierName) != base_of(tier) &
					     ann$startsec > ann$endsec[previous] &
					     ann$startsec < ann$startsec[i]) &&
					!any(starts_of(base_of(tier)) > ann$startsec[previous] + seam_tolerance &
					     starts_of(base_of(tier)) <= ann$startsec[i] + seam_tolerance)
			} else if (ann$is_main[i] && !isTRUE(pause_only) && .other_row_began(ann, keep, pause_row, previous, i, anchor_char_set)) {
				# another speaker began a row of his own while this row ran: the row ends at the next border of its annotations,
				# or the other's row stands behind all of it, after talk that began later (nccsp05_005 'joder pero')
				join <- FALSE
			} else if (gap <= seam_i) {
				join <- TRUE
			} else if (ann$is_main[i]) {
				# Another speaker who begins in the gap ends the row, and so does one who goes on talking through it: a
				# back-channel '[si;]' inside the other's turn was joined with the own next turn, and the other's second line
				# stood nine lines below its first (1201_007; lines follow time as in Mondada 2018, extract 3).
				other <- ann$is_main & ann$tierName != tier
				# the row of a pause between two speakers ends the turn it falls into: joined across it, the turn was printed
				# whole and the pause row behind talk that began later (205_024 '(0.7)' after '[ES-]')
				turn_break <- any(pause_row & ann$tierName != tier & ann$startsec >= ann$endsec[previous] - seam_tolerance &
						ann$startsec < ann$startsec[i] - seam_tolerance) ||
					any(other & ann$startsec > ann$endsec[previous] & ann$startsec < ann$startsec[i]) ||
					any(other & ann$startsec <= ann$endsec[previous] & ann$endsec > ann$endsec[previous] + min(layer_seam, 0.2) &
					    ann$startsec < ann$startsec[i] & ann$endsec <= ann$startsec[i] + min(layer_seam, 0.2) & !vapply(ann$content, is_pause_only, logical(1)))
				# An annotation that opens with an overlap bracket answers the talk
				# it falls into. Where that talk belongs to a turn YOUNGER than the
				# own one - the other fell into the turn, now the turn overlaps the
				# other - it keeps a row of its own and so stands below its
				# counterpart: joined to the own turn, its bracket stood before it
				# (user 15.12.2026, 208_032 "[<<p> paRA;>]" before "[co la ans]").
				# Below an OLDER turn the whole row is the follower already and stays
				# one (206_010 "aCA:- [(luego aca va)]").
				other_rows <- unlist(last_of_tier[setdiff(names(last_of_tier), tier)])
				other_rows <- other_rows[ann$is_main[other_rows] %in% TRUE]
				into_other <- stringr::str_detect(ann$content[i], "^\\s*\\[") &&
					any(ann$startsec[other_rows] > ann$startsec[previous] + seam_i &
					    ann$startsec[other_rows] < ann$startsec[i] - seam_i &
					    ann$endsec[other_rows] > ann$startsec[i] &
					    !vapply(ann$content[other_rows], is_pause_only, logical(1)))
				join <- !turn_break && !into_other
			} else {
				# A layer row joins across a gap only while it stays inside
				# one turn: as soon as ANY main annotation starts in the gap,
				# the fragments anchor into different main rows, and one
				# joined row could not be distributed by the interleaver
				# (its anchors would point outside its group).
				turn_break <- any(ann$is_main &
				                  ann$startsec > ann$endsec[previous] &
				                  ann$startsec < ann$startsec[i])
				join <- !turn_break
			}
		}
		if (join) {
			# Glue without a space only when BOTH sides carry a symbol that
			# must not be separated from its neighbour: an anchor char or
			# the GAT latching "=". A word on either side always keeps the
			# space ("laterAL;+" + "y busca" -> "laterAL;+ y busca").
			glue_chars <- c(anchor_char_set, "=")
			previous_g <- helper_text_graphemes_split(ann$content[previous])
			next_g <- helper_text_graphemes_split(ann$content[i])
			left_glue <- length(previous_g) > 0 &&
				previous_g[length(previous_g)] %in% glue_chars
			right_glue <- length(next_g) > 0 && next_g[1] %in% glue_chars
			# A symbol next to a pause bracket already separates the two -
			# no extra space is inserted there: "(0.1)" + "&(0.2)" becomes
			# "(0.1)&(0.2)" (user comment K4, 2026-08-16).
			left_pause <- length(previous_g) > 0 &&
				previous_g[length(previous_g)] == ")"
			right_pause <- length(next_g) > 0 && next_g[1] == "("
			# talk that ends in a closing mark is no pause side: the pause behind it takes a blank ('EN:,+' + '(7.6)' ->
			# 'EN:,+ (7.6)', user 26.12.2026); only marks, or a pause before the mark, glue as before
			left_rest <- previous_g[seq_len(max(c(0L, which(!(previous_g %in% glue_chars)))))]
			left_talk <- ann$is_main[i] && length(left_rest) > 0L && left_rest[length(left_rest)] != ")"
			pause_glue <- (left_pause && right_glue) ||
				(left_glue && right_pause && !left_talk)
			layer_gap_join <- !ann$is_main[i] && gap > layer_seam
			separator <- if (((left_glue && right_glue) || pause_glue) &&
			                 !layer_gap_join) "" else " "
			# A blank stands between the words of two verbal annotations also
			# when marks stand on both sides of the seam: glued, the words ran
			# together ("dos+" + "+tres" -> "dos+tres"). The marks stay with
			# their words and still fold across this blank (user rule
			# 2026-12-01). A latch means no gap and keeps the glue; beside a
			# pause the mark itself separates (K4 above).
			# a layer handover with a mark on one side only and words on the
			# other takes no blank: the mark ends the one description and begins
			# the other ("more+" + "arms fwd" + "+...+", 706_002, 08.12.2026);
			# dots or commas alone keep it, without it they push the verbal line
			if (identical(separator, " ") && !ann$is_main[i] && xor(left_glue, right_glue) &&
			    !layer_gap_join && !identical(ann$align_mode[i], "point")) {
				beside <- if (right_glue) {
					previous_g[seq_along(previous_g) > max(c(0L, which(previous_g %in% glue_chars)))]
				} else {
					next_g[seq_len(min(c(length(next_g), which(next_g %in% glue_chars) - 1L)))]
				}
				if (any(stringr::str_detect(beside, "^[\\p{L}\\p{N}]$"))) separator <- ""
			}
			seam_blank <- FALSE
			if (identical(separator, "") && ann$is_main[i] && left_glue && right_glue &&
			    .seam_between_words(previous_g, next_g, anchor_char_set)) {
				separator <- " "
				seam_blank <- TRUE
			}
			# a joined plain layer separates its parts with the separator of
			# its style (", "); none after a part that already ends in punctuation
			if (!ann$is_main[i] && .layer_is_plain(ann$align_chars[i], ann$align_mode[i])) {
				sep_text <- if (is.null(ann$join_separator)) NA_character_ else ann$join_separator[i]
				if (is.na(sep_text)) sep_text <- ""
				ends_punct <- length(previous_g) > 0 &&
					grepl("^[.,;:!?]$", previous_g[length(previous_g)])
				separator <- paste0(if (ends_punct) "" else sep_text, " ")
			}
			# Two latch marks meeting head-on are ONE latch, so the text
			# carries a single "=". Should the line break exactly there,
			# .duplicate_latch_at_break() writes the second one back - GAT
			# needs it on both sides then. Reducing here (and not after
			# rendering) matters: otherwise the wrap decision is made on a
			# line that is one character too long (user rule 2026-08-14).
			# pauses that do not touch stay apart by a blank
			if (pause_row[i] && pause_row[previous] && gap > seam_tolerance) separator <- " "
			next_content <- ann$content[i]
			if (identical(separator, "") &&
			    length(previous_g) > 0 && length(next_g) > 0 &&
			    previous_g[length(previous_g)] == "=" && next_g[1] == "=") {
				next_content <- paste(next_g[-1], collapse = "")
			}
			# Seamlessly adjacent layer annotations share ONE boundary
			# symbol (user comment 206_010 K0, 2026-08-16; latch "="
			# transparent, 207_021 K0/K2). The fold itself happens in
			# apply_symbol_merge - the adjacent marks stay in the text
			# here, so an unfold at a line break can veto the fold
			# (user mock-up 207_024, 2026-08-17).
			new_fragment <- fragment_rows[[i]][1, ]
			new_fragment$sep_before <- separator
			new_fragment$seam_blank <- seam_blank
			new_fragment$content <- next_content
			fragment_rows[[previous]] <- rbind(fragment_rows[[previous]],
			                                   new_fragment)
			# Rectangle directives of the joined fragment address symbol
			# occurrences within THEIR fragment - shift them by the counts
			# already present in the accumulated row.
			if (!is.null(ann$rect_directives)) {
				next_directives <- ann$rect_directives[[i]]
				if (!is.null(next_directives) && nrow(next_directives) > 0) {
					accumulated_g <- helper_text_graphemes_split(ann$content[previous])
					next_directives$occurrence <- next_directives$occurrence +
						vapply(next_directives$char,
						       function(ch) sum(accumulated_g == ch),
						       integer(1), USE.NAMES = FALSE)
					ann$rect_directives[[previous]] <- rbind(
						ann$rect_directives[[previous]], next_directives)
				}
			}
			ann$content[previous] <- paste0(ann$content[previous], separator,
			                                next_content)
			ann$endsec[previous] <- ann$endsec[i]
			if (!is.null(ann$space_after)) {
				ann$space_after[previous] <- ann$space_after[i]
			}
			# A turn that opens with a pause took the empty sigle of that
			# pause for the whole joined row - its talk stood without a
			# speaker. The row carries the sigle of its first talk instead
			# (user rule 2026-12-01).
			if (isTRUE(ann$is_main[i]) && !is.null(ann$pause_only) &&
			    !is.null(ann$sigle) && !is.null(ann$sigle_start)) {
				if (isTRUE(ann$pause_only[previous]) && !isTRUE(ann$pause_only[i]) && !isTRUE(pause_row[i])) {
					ann$sigle[previous] <- ann$sigle[i]
					ann$prefix_first[previous] <- paste0(
						substr(ann$prefix_first[previous], 1L,
						       ann$sigle_start[previous] - 1L),
						ann$sigle[i])
				}
				ann$pause_only[previous] <- isTRUE(ann$pause_only[previous]) &&
					isTRUE(ann$pause_only[i])
			}
			keep[i] <- FALSE
		} else {
			last_of_tier[[tier]] <- i
			if (ann$is_main[i]) {
				speaker <- tolower(sub("#.*$", "", tier))
				main_row_starts[[speaker]] <- c(main_row_starts[[speaker]], ann$startsec[i])
			}
		}
	}
	ann$turn_pause <- pause_row
	fragment_rows <- fragment_rows[keep]
	ann <- ann[keep, , drop = FALSE]
	fragment_rows <- .collapse_latch_around_marks(ann, fragment_rows,
	                                              anchor_char_set)
	ann$content <- vapply(fragment_rows, function(fragments) {
		paste0(fragments$sep_before, fragments$content, collapse = "")
	}, character(1))
	rownames(ann) <- NULL
	ann <- .attach_symbol_time_tables(ann, fragment_rows, anchor_char_set)
	ann$fragments <- fragment_rows
	if (isTRUE(pause_only)) ann <- .renumber_joined_lines(ann)
	attr(ann, "main_fragment_starts") <- main_fragment_starts
	ann
}

# What a transcriber types between the description of an action and its
# closing mark - blanks, dashes, an arrow ("nods -->+") - was printed as
# typed: an arrow although the action ends in the same line, a blank in
# front of the dashes. The engine draws both itself (dashes right behind the
# text, an arrow only where the action goes on in another line), so the
# typed run is dropped (user rule 2026-12-01). An annotation without a
# closing mark keeps its arrow and loses only the blank in front of it.
# "->>" (beyond the excerpt) stays as typed, and so do dots and commas:
# they say how the action unfolds.
.drop_typed_fill <- function(ann) {
	rows <- which(!ann$is_main & !is.na(ann$content) & !is.na(ann$align_chars) &
	              nzchar(ann$align_chars) & !(ann$align_mode %in% "point"))
	for (r in rows) {
		g <- helper_text_graphemes_split(ann$content[r])
		blank <- stringr::str_detect(g, "^\\s$")
		if (length(g) < 3L || all(blank)) next
		chars <- strsplit(ann$align_chars[r], "")[[1]]
		last <- max(which(!blank))
		has_close <- g[last] %in% chars
		p <- if (has_close) last - 1L else last
		while (p >= 1L && blank[p]) p <- p - 1L
		run_end <- p
		heads <- 0L
		while (p >= 1L && g[p] == ">") {
			heads <- heads + 1L
			p <- p - 1L
		}
		stem <- 0L
		while (p >= 1L && g[p] %in% c("-", "=")) {
			stem <- stem + 1L
			p <- p - 1L
		}
		if (stem == 0L || heads > 1L) next
		text_end <- p
		while (text_end >= 1L && blank[text_end]) text_end <- text_end - 1L
		if (text_end < 1L ||
		    !any(!(g[seq_len(text_end)] %in% chars) & !blank[seq_len(text_end)])) next
		kept <- if (has_close) {
			c(g[seq_len(text_end)], g[last])
		} else {
			c(g[seq_len(text_end)], g[(p + 1L):run_end])
		}
		ann$content[r] <- paste(kept, collapse = "")
	}
	ann
}

# The gat mode prints one line per verbal annotation. An action that begins
# exactly where the next annotation begins belongs to that line, but
# transcribers type its opening mark in three ways: at the end of the
# annotation before (once, as the mark that also closes the action before,
# or twice) or at the start of the new one. All of them give one picture:
# the opening mark stands at the start of the new line, behind its latch
# (user decision 2026-12-01). A mark of the annotation before stays only
# when an action of a layer closes there.
.open_marks_to_next_line <- function(ann, anchor_char_set, into = NULL) {
	tolerance <- 0.05
	edge_chars <- c(anchor_char_set, "=")
	is_edge <- function(g) g %in% edge_chars | stringr::str_detect(g, "^\\s$")
	main_rows <- which(ann$is_main & !is.na(ann$content))
	layer_rows <- which(!ann$is_main & !is.na(ann$content) & !is.na(ann$align_chars) &
	                    !(ann$align_mode %in% "point"))
	layer_marks <- lapply(layer_rows, function(r) {
		g <- helper_text_graphemes_split(ann$content[r])
		g <- g[!stringr::str_detect(g, "^\\s$")]
		chars <- strsplit(ann$align_chars[r], "")[[1]]
		list(open = if (length(g) > 0 && g[1] %in% chars) g[1] else NA_character_,
		     close = if (length(g) > 0 && g[length(g)] %in% chars) g[length(g)] else NA_character_)
	})
	for (k in seq_along(layer_rows)) {
		mark <- layer_marks[[k]]$open
		if (is.na(mark)) next
		started <- ann$startsec[layer_rows[k]]
		for (second in main_rows[abs(ann$startsec[main_rows] - started) <= tolerance]) {
			if (!is.null(into) && !(second %in% into)) next
			text_b <- helper_text_graphemes_split(ann$content[second])
			lead_block <- text_b[seq_len(.verbal_head_end(text_b, anchor_char_set))]
			if (mark %in% lead_block) next
			first <- main_rows[main_rows != second &
			                   ann$tierName[main_rows] == ann$tierName[second] &
			                   abs(ann$endsec[main_rows] - ann$startsec[second]) <= tolerance]
			if (length(first) != 1L) next
			text_a <- helper_text_graphemes_split(ann$content[first])
			words_a <- which(!is_edge(text_a))
			if (length(words_a) == 0) next
			trail_from <- max(words_a) + 1L
			typed <- which(seq_along(text_a) >= trail_from & text_a == mark)
			if (length(typed) == 0) next
			closes <- any(vapply(seq_along(layer_rows), function(j) {
				identical(layer_marks[[j]]$close, mark) &&
					abs(ann$endsec[layer_rows[j]] - ann$endsec[first]) <= tolerance
			}, logical(1)))
			# into a pause row of mondada only the second of two marks goes, the one typed behind the mark that closes:
			# a single mark behind the talk opens its action there and runs on with "->" (203_002 "JU::nto;%" kept
			# its line 60 wide; brought down, the row grew to the edge and the number of its image was flipped)
			if (!is.null(into) && !closes) next
			surplus <- length(typed) - if (closes) 1L else 0L
			if (surplus > 0L) {
				text_a <- text_a[-utils::tail(typed, surplus)]
				ann$content[first] <- paste(text_a, collapse = "")
				if (!is.null(into)) {
					if (is.null(ann$time_pad)) ann$time_pad <- 0L
					ann$time_pad[first] <- ann$time_pad[first] + surplus
				}
			}
			latches <- 0L
			while (latches < length(text_b) &&
			       (text_b[latches + 1L] == "=" ||
			        stringr::str_detect(text_b[latches + 1L], "^\\s$"))) {
				latches <- latches + 1L
			}
			if (!is.null(ann$time_blanks) && nzchar(ann$time_blanks[second])) {
				at <- as.integer(strsplit(ann$time_blanks[second], ",", fixed = TRUE)[[1]])
				ann$time_blanks[second] <- paste(at + (at > latches), collapse = ",")
			}
			ann$content[second] <- paste(c(text_b[seq_len(latches)], mark,
			                               text_b[seq_len(length(text_b) - latches) + latches]),
			                             collapse = "")
		}
	}
	ann
}

# gat prints the rows in the order of their time. A row of a third speaker without a bracket that begins between a
# row with a bracket and the row with its partner stands behind the partner: the partner stands on the next line, as
# in mondada (user 30.12.2026, 204_027: 'CLAro.' stood between '[UO:    ]' and '[eXACto.]'). A row of one of the two
# speakers keeps its place (the talk of a speaker stays in its order), a pause too. The two rows change their line
# numbers, so the numbers follow the printed order; interleave_layer_lines() changes their places.
.third_speaker_behind_partner <- function(ann, pairs) {
	# (the head of the print is built a second time on the same rows where a mark was moved: the numbers change once)
	if (!is.null(ann$behind_partner)) return(ann)
	ann$behind_partner <- rep(FALSE, nrow(ann))
	if (is.null(pairs) || nrow(pairs) == 0L) return(ann)
	main <- which(ann$is_main)
	k <- 2L
	while (k < length(main)) {
		up <- main[k - 1L]
		mid <- main[k]
		low <- main[k + 1L]
		tiers <- as.character(ann$tierName[c(up, mid, low)])
		if (any((pairs$i_row == up & pairs$j_row == low) | (pairs$i_row == low & pairs$j_row == up)) && !(mid %in% c(pairs$i_row, pairs$j_row)) &&
		    !(tiers[2] %in% tiers[c(1L, 3L)]) && !isTRUE(ann$pause_only[mid]) && !isTRUE(ann$pause_only[low]) &&
		    !is.na(ann$content[mid]) && !stringr::str_detect(ann$content[mid], stringr::fixed("["))) {
			ann$behind_partner[mid] <- TRUE
			ann <- .line_numbers_swap(ann, mid, low)
			k <- k + 2L
		} else {
			k <- k + 1L
		}
	}
	ann
}

# Two rows change their line numbers, in the column and in the prefix of the first line.
.line_numbers_swap <- function(ann, a, b) {
	if (is.null(ann$line_number) || is.null(ann$prefix_first)) return(ann)
	numbers <- ann$line_number[c(a, b)]
	if (anyNA(numbers) || !all(nzchar(numbers)) || nchar(numbers[1]) != nchar(numbers[2])) return(ann)
	if (!all(startsWith(ann$prefix_first[c(a, b)], numbers))) return(ann)
	ann$prefix_first[a] <- paste0(numbers[2], stringr::str_sub(ann$prefix_first[a], nchar(numbers[1]) + 1L))
	ann$prefix_first[b] <- paste0(numbers[1], stringr::str_sub(ann$prefix_first[b], nchar(numbers[2]) + 1L))
	ann$line_number[c(a, b)] <- numbers[c(2L, 1L)]
	ann
}

# The gat mode numbers the verbal annotations before consecutive pause
# annotations are joined into one line: the number of a joined annotation
# was lost with it and the count jumped (01, 03; user report 2026-12-01).
# The lines that are left are numbered through again, each number in the
# slot of the old one.
.renumber_joined_lines <- function(ann) {
	if (is.null(ann$line_number) || is.null(ann$prefix_first)) return(ann)
	numbered <- which(!is.na(ann$line_number) & nzchar(ann$line_number))
	if (length(numbered) == 0) return(ann)
	fresh <- as.character(seq_along(numbered))
	short <- seq_len(min(length(fresh), 9L))
	fresh[short] <- stringr::str_pad(fresh[short], width = 2, side = "left", pad = "0")
	for (k in seq_along(numbered)) {
		row <- numbered[k]
		old <- ann$line_number[row]
		if (identical(old, fresh[k]) || nchar(fresh[k]) > nchar(old)) next
		prefix <- ann$prefix_first[row]
		head_end <- if (is.null(ann$sigle_start) || is.na(ann$sigle_start[row])) {
			nchar(prefix)
		} else {
			min(ann$sigle_start[row] - 1L, nchar(prefix))
		}
		at <- regexpr(old, substr(prefix, 1L, head_end), fixed = TRUE)
		if (at < 0) next
		substr(prefix, at, at + nchar(old) - 1L) <- stringr::str_pad(
			fresh[k], width = nchar(old), side = "right", pad = " ")
		ann$prefix_first[row] <- prefix
		ann$line_number[row] <- fresh[k]
	}
	ann
}

# Whether the seam of two verbal annotations, marks on both sides, lies
# between two words: no latch among the marks (a latch means no gap), and
# neither neighbour of the marks is the bracket of a pause.
.seam_between_words <- function(previous_g, next_g, mark_chars) {
	edge <- c(mark_chars, "=")
	left <- length(previous_g)
	while (left >= 1L && previous_g[left] %in% edge) left <- left - 1L
	right <- 1L
	while (right <= length(next_g) && next_g[right] %in% edge) right <- right + 1L
	if (left < 1L || right > length(next_g)) return(FALSE)
	if (any(previous_g[seq_len(length(previous_g) - left) + left] == "=") ||
	    any(next_g[seq_len(right - 1L)] == "=")) return(FALSE)
	word <- function(g) !(g %in% c("(", ")")) && !stringr::str_detect(g, "^\\s$")
	word(previous_g[left]) && word(next_g[right])
}

# Where in the text of a row the blanks stand that join two verbal
# annotations across marks (flag seam_blank of the fragments). Checked
# against the text: an offset that holds no blank counts for nothing.
.seam_blank_positions <- function(ann, row, graphemes) {
	fragments <- if (is.null(ann$fragments)) NULL else ann$fragments[[row]]
	if (is.null(fragments) || is.null(fragments$seam_blank) ||
	    !any(fragments$seam_blank %in% TRUE)) return(integer(0))
	lengths <- vapply(seq_len(nrow(fragments)), function(f) {
		if (is.na(fragments$content[f])) return(0L)
		length(helper_text_graphemes_split(paste0(fragments$sep_before[f],
		                                         fragments$content[f])))
	}, integer(1))
	starts <- cumsum(c(0L, lengths[-length(lengths)])) + 1L
	positions <- starts[fragments$seam_blank %in% TRUE]
	positions <- positions[positions <= length(graphemes)]
	positions[graphemes[positions] == " "]
}

# GAT latching around a marker: "=#=" means one latch, not two - the "="
# in front of the mark is dropped ("=#=" -> "#=", user rule 2026-08-14).
.collapse_latch_around_marks <- function(ann, fragment_rows, anchor_char_set) {
	for (r in seq_len(nrow(ann))) {
		if (!isTRUE(ann$is_main[r])) next
		fragments <- fragment_rows[[r]]
		frag_g <- lapply(fragments$content, function(x) {
			if (is.na(x)) character(0) else helper_text_graphemes_split(x)
		})
		sep_g <- lapply(fragments$sep_before, function(x) {
			if (is.na(x) || !nzchar(x)) character(0) else helper_text_graphemes_split(x)
		})
		glyphs <- character(0)
		owner <- integer(0)
		is_sep <- logical(0)
		for (f in seq_len(nrow(fragments))) {
			glyphs <- c(glyphs, sep_g[[f]], frag_g[[f]])
			owner <- c(owner, rep(f, length(sep_g[[f]]) + length(frag_g[[f]])))
			is_sep <- c(is_sep, rep(TRUE, length(sep_g[[f]])),
			            rep(FALSE, length(frag_g[[f]])))
		}
		# Two latch marks with nothing but annotation symbols between them
		# are ONE latch: "=+&=" -> "+&=" (user comment K7, 2026-08-15;
		# generalises the old single-mark "=#=" -> "#=" rule, also across
		# the fragment seam).
		drop <- integer(0)
		i <- 1L
		n <- length(glyphs)
		while (i <= n) {
			if (glyphs[i] == "=" && !is_sep[i]) {
				j <- i + 1L
				while (j <= n && glyphs[j] %in% anchor_char_set) j <- j + 1L
				if (j <= n && j > i + 1L && glyphs[j] == "=") {
					drop <- c(drop, i)
					i <- j
					next
				}
			}
			i <- i + 1L
		}
		if (length(drop) > 0) {
			keep <- setdiff(seq_len(n), drop)
			for (f in seq_len(nrow(fragments))) {
				sel <- keep[owner[keep] == f & !is_sep[keep]]
				fragments$content[f] <- paste(glyphs[sel], collapse = "")
			}
			fragment_rows[[r]] <- fragments
		}
	}
	fragment_rows
}

.attach_symbol_time_tables <- function(ann, fragment_rows, anchor_char_set) {
	time_chars <- unique(c(anchor_char_set, "["))
	tables <- vector("list", nrow(ann))
	for (r in seq_len(nrow(ann))) {
		fragments <- if (is.null(fragment_rows)) {
			.fragment_of_row(ann, r)
		} else {
			fragment_rows[[r]]
		}
		offset <- 0L
		rows_list <- list()
		occ_counter <- list()
		for (f in seq_len(nrow(fragments))) {
			offset <- offset + length(helper_text_graphemes_split(fragments$sep_before[f]))
			if (is.na(fragments$content[f])) next
			graphemes <- helper_text_graphemes_split(fragments$content[f])
			hits <- which(graphemes %in% time_chars)
			# A latch "=" at the edge of a verbal annotation is no talk: a
			# mark typed beside it ("word+=" | "=+word") still stands AT the
			# edge. Without this the mark sat one character inside, lost its
			# edge flag and its exact edge time, and the close of one action
			# and the open of the next both went to the same mark (user case
			# 706_002, 2026-12-01).
			# A line break the user typed at the edge is no talk either, in a
			# verbal and in a layer annotation: the mark behind "<break>+BA swd+"
			# lost the start time and with it its verbal partner (706_002,
			# user 16.12.2026).
			latch <- graphemes == HARD_BREAK_CHAR | (isTRUE(ann$is_main[r]) & graphemes == "=")
			leading_end <- 0L
			g_idx <- 1L
			while (g_idx <= length(graphemes) &&
			       stringr::str_detect(graphemes[g_idx], "^\\s$")) {
				g_idx <- g_idx + 1L
			}
			# a blank typed in front of the first mark is no time either (" |..." began 0.08 s late, 208_001)
			lead_blanks <- g_idx - 1L
			while (g_idx <= length(graphemes) &&
			       (graphemes[g_idx] %in% time_chars || latch[g_idx])) {
				if (!latch[g_idx]) leading_end <- g_idx
				g_idx <- g_idx + 1L
			}
			# The opener of a GAT comment ("<<all>") is no talk either: a mark
			# typed behind it opens the annotation like one typed in front of
			# it (test file 206_003, 2026-12-01).
			if (isTRUE(ann$is_main[r])) {
				head_end <- .verbal_head_end(graphemes, time_chars)
				head_marks <- which(graphemes %in% time_chars &
				                    seq_along(graphemes) <= head_end)
				if (length(head_marks) > 0) {
					leading_end <- max(leading_end, max(head_marks))
					latch[seq_len(head_end)] <- !(graphemes[seq_len(head_end)] %in% time_chars)
				}
			}
			word_positions <- which(!(graphemes %in% time_chars) & !latch &
			                        !stringr::str_detect(graphemes, "^\\s$"))
			trailing_from <- if (length(word_positions) == 0) {
				1L
			} else {
				max(word_positions) + 1L
			}
			duration <- max(fragments$endsec[f] - fragments$startsec[f], 0)
			# marks that left the end of this annotation for the row below still count for the times of the marks inside
			pad <- if (is.null(fragments$time_pad) || is.na(fragments$time_pad[f])) 0L else fragments$time_pad[f]
			# blanks the engine set (`.typed_blanks_set()`) are no time: the marks keep the times of the text as typed
			set_blanks <- integer(0)
			if (!is.null(fragments$time_blanks) && !is.na(fragments$time_blanks[f]) && nzchar(fragments$time_blanks[f])) {
				set_blanks <- as.integer(strsplit(fragments$time_blanks[f], ",", fixed = TRUE)[[1]])
				if (anyNA(set_blanks) || any(set_blanks > length(graphemes)) || any(graphemes[set_blanks] != " ")) set_blanks <- integer(0)
			}
			for (hit in hits) {
				char <- graphemes[hit]
				n <- occ_counter[[char]]
				if (is.null(n)) n <- 0L
				occ_counter[[char]] <- n + 1L
				# Only the marks of the two edge blocks step over the latch;
				# every mark inside keeps its interpolated time.
				time_index <- if (hit <= leading_end) {
					hit - sum(latch[seq_len(hit)]) - lead_blanks
				} else if (hit >= trailing_from) {
					hit + sum(latch[hit:length(graphemes)]) + pad
				} else {
					hit
				}
				time_index <- time_index - sum(set_blanks < hit)
				rows_list[[length(rows_list) + 1]] <- data.frame(
					char = char, occurrence = n + 1L,
					time = fragments$startsec[f] +
						duration * (time_index - 1L) / max(length(graphemes) - length(set_blanks) - 1L + pad, 1L),
					index = offset + hit,
					fragment_start = fragments$startsec[f],
					fragment_end = fragments$endsec[f],
					fragment_index = hit,
					flush_candidate = hit <= leading_end,
					trailing_candidate = hit >= trailing_from
				)
			}
			offset <- offset + length(graphemes)
		}
		if (length(rows_list) > 0) {
			tables[[r]] <- do.call(rbind, rows_list)
		}
	}
	ann$symbol_times_table <- tables
	ann
}

# How far the head of a verbal annotation reaches before talk begins: marks,
# latches, blanks and the openers of GAT comments ("<<all>") are no talk.
# Returns the index of the last grapheme of the head, 0 when talk begins at
# once.
.verbal_head_end <- function(graphemes, mark_chars) {
	n <- length(graphemes)
	p <- 0L
	while (p < n) {
		g <- graphemes[p + 1L]
		if (g %in% mark_chars || g == "=" || stringr::str_detect(g, "^\\s$")) {
			p <- p + 1L
			next
		}
		if (g == "<" && p + 2L <= n && graphemes[p + 2L] == "<") {
			closing <- which(graphemes == ">" & seq_len(n) > p + 2L)[1]
			if (!is.na(closing) && closing > p + 3L &&
			    !any(graphemes[(p + 3L):(closing - 1L)] == "<")) {
				p <- closing
				next
			}
		}
		break
	}
	p
}

# ===== INDENT ALIGNMENT (F9, user rule 2026-08-13) =====
# A layer symbol can be unreachable because text precedes it while its
# target sits at the very start of a main line - nothing can be padded to
# the left of column 1. Instead of leaving the symbol misaligned, the MAIN
# line is indented until it sits under the layer symbol. Everything else
# that targets the same main line is indented by the same amount, so all
# other alignments within that line are preserved.

apply_indent_alignment <- function(ann, report, anchor_chars,
                                   text_body_width = Inf) {
	if (is.null(report) || nrow(report) == 0) {
		return(list(ann = ann, report = report))
	}
	stuck <- report[report$degraded &
	                report$note == "target_within_prefix", , drop = FALSE]
	if (nrow(stuck) == 0) return(list(ann = ann, report = report))

	prefix_len <- nchar(ann$prefix_cont)
	line_of_anchor <- function(row, char, occurrence) {
		positions <- extract_anchor_positions(ann$rendered_lines[[row]],
		                                      anchor_chars)
		hit <- positions[positions$char == char &
		                 positions$occurrence == occurrence, , drop = FALSE]
		if (nrow(hit) == 0) NA_integer_ else hit$line[1]
	}

	# deficit per (main_row, main_line), and per layer line causing it
	demands <- list()
	for (k in seq_len(nrow(stuck))) {
		row <- stuck$row[k]
		specs <- ann$anchor_specs[[row]]
		if (is.null(specs) || nrow(specs) == 0) next
		spec <- specs[specs$char == stuck$char[k] &
		              specs$occurrence == stuck$occurrence[k], , drop = FALSE]
		if (nrow(spec) == 0 || is.na(spec$source_row[1]) ||
		    is.na(spec$target_line[1])) next
		layer_line <- line_of_anchor(row, stuck$char[k], stuck$occurrence[k])
		if (is.na(layer_line)) next
		key <- paste(spec$source_row[1], spec$target_line[1])
		deficit <- stuck$placed_col[k] - stuck$target_col[k]
		entry <- demands[[key]]
		if (is.null(entry)) {
			entry <- list(main_row = spec$source_row[1],
			              main_line = spec$target_line[1],
			              max_deficit = 0L, lines = list())
		}
		entry$max_deficit <- max(entry$max_deficit, deficit)
		line_key <- paste(row, layer_line)
		entry$lines[[line_key]] <- max(
			if (is.null(entry$lines[[line_key]])) 0L else entry$lines[[line_key]],
			deficit)
		demands[[key]] <- entry
	}
	if (length(demands) == 0) return(list(ann = ann, report = report))

	shift_line <- function(line, pad, n) {
		if (n <= 0) return(line)
		paste0(substr(line, 1L, pad), strrep(" ", n),
		       substr(line, pad + 1L, nchar(line)))
	}

	for (entry in demands) {
		n <- entry$max_deficit
		if (n <= 0) next
		main_row <- entry$main_row
		main_line <- entry$main_line
		lines_main <- ann$rendered_lines[[main_row]]
		if (main_line > length(lines_main)) next
		# The indent must not push the verbal line past the transcript
		# width - the format has priority over the alignment of a single
		# symbol (user rule 2026-08-14, comment K1 on 702).
		if (is.finite(text_body_width)) {
			current <- length(helper_text_graphemes_split(lines_main[main_line]))
			if (current + n > text_body_width) next
		}
		lines_main[main_line] <- shift_line(lines_main[main_line],
		                                    prefix_len[main_row], n)
		ann$rendered_lines[[main_row]] <- lines_main

		# every layer line targeting this main line moves with it, reduced
		# by the deficit it caused itself
		for (row in which(!ann$is_main)) {
			specs <- ann$anchor_specs[[row]]
			if (is.null(specs) || nrow(specs) == 0) next
			specs <- specs[!is.na(specs$target_col) &
			               !is.na(specs$target_line) &
			               specs$source_row == main_row &
			               specs$target_line == main_line, , drop = FALSE]
			if (nrow(specs) == 0) next
			lines_row <- ann$rendered_lines[[row]]
			touched <- unique(stats::na.omit(vapply(seq_len(nrow(specs)),
				function(s) line_of_anchor(row, specs$char[s], specs$occurrence[s]),
				integer(1))))
			for (line_index in touched) {
				if (line_index > length(lines_row)) next
				own <- entry$lines[[paste(row, line_index)]]
				if (is.null(own)) own <- 0L
				lines_row[line_index] <- shift_line(lines_row[line_index],
				                                    prefix_len[row], n - own)
			}
			ann$rendered_lines[[row]] <- lines_row
		}
	}

	# The indent moved the targets themselves - carry that into the specs
	# and the report so both keep describing the rendered result.
	for (row in seq_len(nrow(ann))) {
		specs <- ann$anchor_specs[[row]]
		if (is.null(specs) || nrow(specs) == 0) next
		for (s in seq_len(nrow(specs))) {
			if (is.na(specs$target_col[s]) || is.na(specs$source_row[s]) ||
			    is.na(specs$target_line[s])) next
			entry <- demands[[paste(specs$source_row[s], specs$target_line[s])]]
			if (is.null(entry) || entry$max_deficit <= 0) next
			specs$target_col[s] <- specs$target_col[s] + entry$max_deficit
		}
		ann$anchor_specs[[row]] <- specs
	}
	for (k in seq_len(nrow(report))) {
		row <- report$row[k]
		specs <- ann$anchor_specs[[row]]
		if (is.null(specs) || nrow(specs) == 0) next
		spec <- specs[specs$char == report$char[k] &
		              specs$occurrence == report$occurrence[k], , drop = FALSE]
		if (nrow(spec) == 0 || is.na(spec$source_row[1]) ||
		    is.na(spec$target_line[1])) next
		entry <- demands[[paste(spec$source_row[1], spec$target_line[1])]]
		if (is.null(entry) || entry$max_deficit <= 0) next
		own <- entry$lines[[paste(row, line_of_anchor(row, report$char[k],
		                                              report$occurrence[k]))]]
		if (is.null(own)) own <- 0L
		report$target_col[k] <- report$target_col[k] + entry$max_deficit
		report$placed_col[k] <- report$placed_col[k] + entry$max_deficit - own
		if (identical(report$note[k], "target_within_prefix")) {
			report$degraded[k] <- FALSE
			report$note[k] <- "aligned_by_indent"
		}
	}
	list(ann = ann, report = report)
}

# Interleaves layer lines with the printed lines of their main (Mondada:
# multimodal annotations follow EVERY verbal line, not the whole block).
# Each rendered layer line is assigned to the main line its anchors target
# (target_line); anchorless continuation lines stay with their segment.
# Rows without any anchor at all (translations, comments) keep their block
# position after the main's LAST line. Used in both layout modes (F5,
# user rule 2026-08-13); only the line numbering differs between them.
# Returns the output plan: one row per printed line, with the source row
# and the group main row (NA for rows before the first main).

# A continuation whose closing mark is the ONLY thing left on the line
# reads badly ("<U+25CA>" alone). The mark gets a short fill in front of it and
# the verbal line - plus everything else pointing at it - is indented by
# the same amount, so the alignment holds (user rule 2026-08-14).
.pad_lone_symbol_lines <- function(ann, anchor_chars, fill_width, text_body_width = Inf) {
	if (fill_width <= 0L) return(ann)
	prefix_len <- nchar(ann$prefix_cont)
	# A line that CONTINUES a description starts with its fill character -
	# the shift has to extend that fill, not punch spaces into it
	# (user comment K3 on 207, 2026-08-14).
	shift <- function(line, pad, n) {
		if (n <= 0 || nchar(line) < pad) return(line)
		body <- substr(line, pad + 1L, nchar(line))
		lead <- substr(body, 1L, 1L)
		filler <- if (lead %in% c("-", "=", ".", ",")) lead else " "
		paste0(substr(line, 1L, pad), strrep(filler, n), body)
	}
	for (row in which(!ann$is_main)) {
		lines_row <- ann$rendered_lines[[row]]
		specs <- ann$anchor_specs[[row]]
		if (is.null(lines_row) || is.null(specs) || nrow(specs) == 0) next
		pad <- prefix_len[row]
		positions <- extract_anchor_positions(lines_row, anchor_chars)
		for (line_index in seq_along(lines_row)) {
			body <- substr(lines_row[line_index], pad + 1L,
			               nchar(lines_row[line_index]))
			body_g <- helper_text_graphemes_split(body)
			# a line holding nothing but marks (one or several, e.g. "<U+2020><U+2666>")
			if (length(body_g) == 0L || length(body_g) > 3L ||
			    !all(body_g %in% anchor_chars)) next
			# behind the rest of a description the mark closes what stands right
			# above it: no fill in front, and the verbal line keeps its column
			# (user 2026-12-13, 402_009 gat line 14)
			if ((line_index - 1L) %in% ann$hang_lines[[row]]) next
			hit <- positions[positions$line == line_index &
			                 positions$char == body_g[1], , drop = FALSE]
			if (nrow(hit) == 0) next
			body <- body_g[1]
			spec <- specs[specs$char == body &
			              specs$occurrence == hit$occurrence[1], , drop = FALSE]
			if (nrow(spec) == 0 || is.na(spec$source_row[1]) ||
			    is.na(spec$target_line[1])) next
			main_row <- spec$source_row[1]
			main_line <- spec$target_line[1]
			fill <- spec$pair_fill[1]
			if (is.na(fill) || fill == "") fill <- "-"

			main_lines <- ann$rendered_lines[[main_row]]
			if (main_line > length(main_lines)) next
			# the row of a pause between two turns begins at the left edge like the turns around it (user 27.12.2026)
			if (isTRUE(ann$turn_pause[main_row])) next
			# ... and so does the line that begins a turn with its speaker: a line stands in only under an overlap
			# (user 27.12.2026; 706_002 'Tea:   +%y CIErro?' stood two columns in)
			if (main_line == 1L && !is.null(ann$sigle) && !is.na(ann$sigle[main_row]) && nzchar(stringr::str_trim(ann$sigle[main_row]))) next
			# the format has priority over the fill of one mark: no shift beyond the edge
			if (length(helper_text_graphemes_split(main_lines[main_line])) + fill_width > text_body_width) next
			# ... nor a layer line under that verbal line: a description that ends in the last column stood two
			# columns beyond the edge ("--+transfers weight ... of stul->", 66 wide, 208_037)
			beyond <- FALSE
			for (other in which(!ann$is_main)) {
				other_specs <- ann$anchor_specs[[other]]
				if (is.null(other_specs) || nrow(other_specs) == 0 || (other == row && length(lines_row) == 1L)) next
				hits <- other_specs[!is.na(other_specs$target_col) & !is.na(other_specs$target_line) &
				                    other_specs$source_row == main_row & other_specs$target_line == main_line, , drop = FALSE]
				if (nrow(hits) == 0) next
				other_positions <- extract_anchor_positions(ann$rendered_lines[[other]], anchor_chars)
				touched <- unique(other_positions$line[paste(other_positions$char, other_positions$occurrence) %in% paste(hits$char, hits$occurrence)])
				touched <- touched[touched <= length(ann$rendered_lines[[other]])]
				if (any(nchar(ann$rendered_lines[[other]][touched]) + fill_width > text_body_width)) beyond <- TRUE
			}
			if (beyond) next
			main_lines[main_line] <- shift(main_lines[main_line],
			                               prefix_len[main_row], fill_width)
			ann$rendered_lines[[main_row]] <- main_lines

			# everything else targeting this main line moves along
			for (other in which(!ann$is_main)) {
				other_specs <- ann$anchor_specs[[other]]
				if (is.null(other_specs) || nrow(other_specs) == 0) next
				hits <- other_specs[!is.na(other_specs$target_col) &
				                    !is.na(other_specs$target_line) &
				                    other_specs$source_row == main_row &
				                    other_specs$target_line == main_line, ,
				                    drop = FALSE]
				if (nrow(hits) == 0) next
				other_lines <- ann$rendered_lines[[other]]
				other_positions <- extract_anchor_positions(other_lines,
				                                            anchor_chars)
				touched <- unique(stats::na.omit(vapply(seq_len(nrow(hits)),
					function(s) {
						h <- other_positions[other_positions$char == hits$char[s] &
						                     other_positions$occurrence ==
						                     hits$occurrence[s], , drop = FALSE]
						if (nrow(h) == 0) NA_integer_ else h$line[1]
					}, integer(1))))
				for (li in touched) {
					if (li > length(other_lines)) next
					if (other == row && li == line_index) {
						other_lines[li] <- paste0(
							substr(other_lines[li], 1L, prefix_len[other]),
							strrep(fill, fill_width),
							substr(other_lines[li], prefix_len[other] + 1L,
							       nchar(other_lines[li])))
					} else {
						other_lines[li] <- shift(other_lines[li],
						                         prefix_len[other], fill_width)
					}
				}
				ann$rendered_lines[[other]] <- other_lines
			}
		}
	}
	ann
}

# Printed line number of a main line, read back from the rendered text.

# Closes a description with "->l.XX" (Mondada, arrows always with a single
# dash). The reference replaces the trailing fill/arrow; when the line has
# no room left for the line number, the plain arrow is written instead -
# the resumed line below carries the continuation anyway.
.with_span_reference <- function(line, target, prefix_width, max_width = Inf) {
	reference <- if (is.na(target)) "->" else paste0("->l.", target)
	body <- substr(line, prefix_width + 1L, nchar(line))
	body <- sub("[-=]*>+$", "", body)
	body <- sub("\\s+$", "", body)
	if (is.finite(max_width) &&
	    prefix_width + nchar(body) + nchar(reference) > max_width) {
		reference <- "->"
	}
	paste0(substr(line, 1L, prefix_width), body, reference)
}

# Resumes a description on the target line: "->" directly in front of the
# symbol. The fill that used to run there becomes spaces, so the symbol
# keeps its column and the arrow sits glued to it (user comments K1/K8,
# 2026-08-15).
.with_span_resume <- function(line, prefix_width) {
	body <- substr(line, prefix_width + 1L, nchar(line))
	fill <- stringr::str_extract(body, "^[-=.,]+")
	if (is.na(fill) || nchar(fill) < 2L) return(line)
	rest <- substr(body, nchar(fill) + 1L, nchar(body))
	paste0(substr(line, 1L, prefix_width),
	       strrep(" ", nchar(fill) - 2L), "->", rest)
}

.with_row_label <- function(line, prefix_first, prefix_cont) {
	width <- nchar(prefix_cont)
	if (width == 0L || is.na(prefix_first) || nchar(line) < width) return(line)
	paste0(prefix_first, substr(line, width + 1L, nchar(line)))
}

# Overlays picture lines of one block into as few printed lines as
# possible. Colliding numbers first try the space-saving flipped form
# "08#" (digits left of the mark, anchor column unchanged); only when that
# collides as well does the entry keep its own line (user decisions
# 2026-08-17, 702_001 K0).
# A picture whose column comes from its time (no mark typed in the verbal
# line, `timed`) moves right past what stands there instead: the column is
# only as exact as the share of the time, and pictures at one place read as
# one row in temporal order (decision E5, 2026-12-06).
.merge_point_lines <- function(lines, pad, timed = rep(FALSE, length(lines)),
                               limit = Inf, edge = Inf) {
	lines <- vapply(lines, .point_line_within, character(1), pad = pad,
	                edge = edge, USE.NAMES = FALSE)
	merged <- character(0)
	for (k in seq_along(lines)) {
		line <- lines[k]
		placed <- FALSE
		for (mi in seq_along(merged)) {
			combo <- if (isTRUE(timed[k])) {
				moved <- .point_line_moved_right(merged[mi], line, pad, limit)
				if (is.null(moved)) NULL else .overlay_point_line(merged[mi], moved, pad)
			} else {
				.overlay_point_line(merged[mi], line, pad)
			}
			if (!is.null(combo)) {
				merged[mi] <- combo
				placed <- TRUE
				break
			}
		}
		if (!placed) merged <- c(merged, line)
	}
	merged
}

# A figure number whose mark stands in the last columns would end beyond the
# right edge: it is printed in the flipped form "04#", the mark keeping its
# column under the verbal mark (user 2026-12-24, 203_002). Only then, and
# only where blanks stand in front of it; `edge` is the whole line width.
.point_line_within <- function(line, pad, edge) {
	if (!is.finite(edge) || nchar(line) <= edge) return(line)
	body <- substr(line, pad + 1L, nchar(line))
	start <- stringr::str_locate(body, "\\S+$")[1, "start"]
	if (is.na(start)) return(line)
	figure_mark <- getOption("act.layout.figure.char", "#")
	label <- substr(body, start, nchar(body))
	# the mark of a matched figure stands as its place: it is told by its kind and written back as it stands
	if (identical(.mark_kind(substr(label, 1L, 1L)), figure_mark)) figure_mark <- substr(label, 1L, 1L)
	digits <- stringr::str_remove(label, stringr::fixed(figure_mark))
	if (!startsWith(label, figure_mark) ||
	    !stringr::str_detect(digits, "^[0-9]+$")) return(line)
	head <- substr(body, 1L, start - 1L)
	room <- nchar(head) - nchar(stringr::str_remove(head, "\\s+$"))
	# one blank stays between this number and a label before it
	if (nzchar(stringr::str_trim(head))) room <- room - 1L
	if (room < nchar(digits)) return(line)
	paste0(substr(line, 1L, pad),
	       substr(head, 1L, nchar(head) - nchar(digits)), digits, figure_mark)
}

.overlay_point_line <- function(base, incoming, pad) {
	width <- max(nchar(base), nchar(incoming))
	base_g <- c(helper_text_graphemes_split(base),
	            rep(" ", width - nchar(base)))
	in_g <- c(helper_text_graphemes_split(incoming),
	          rep(" ", width - nchar(incoming)))
	conflict <- which(base_g != " " & in_g != " " &
	                  seq_len(width) > pad)
	if (length(conflict) > 0) {
		# try to flip the base label that reaches into the incoming one:
		# "#08" becomes "08#" with the mark keeping its column
		figure_mark <- getOption("act.layout.figure.char", "#")
		first_in <- which(in_g != " " & seq_len(width) > pad)[1]
		label_start <- NA_integer_
		for (b in which(.mark_kind(base_g) == figure_mark)) {
			d <- b + 1L
			while (d <= width && stringr::str_detect(base_g[d], "^[0-9]$")) d <- d + 1L
			if (b < first_in && d - 1L >= first_in) {
				label_start <- b
				label_end <- d - 1L
				break
			}
		}
		if (is.na(label_start)) return(NULL)
		n_digits <- label_end - label_start
		flip_from <- label_start - n_digits
		if (flip_from <= pad) return(NULL)
		if (any(base_g[flip_from:(label_start - 1L)] != " ")) return(NULL)
		digits <- base_g[(label_start + 1L):label_end]
		base_g[flip_from:(label_start - 1L)] <- digits
		base_g[(label_start + 1L):label_end] <- " "
		conflict <- which(base_g != " " & in_g != " " &
		                  seq_len(width) > pad)
		if (length(conflict) > 0) return(NULL)
	}
	out <- ifelse(base_g == " ", in_g, base_g)
	sub("\\s+$", "", paste(out, collapse = ""))
}

# The picture line with its label at the first free place at or right of
# its own column (a blank on both sides); NULL when the line has no room.
# A line of several labels stays as it is.
.point_line_moved_right <- function(base, incoming, pad, limit) {
	body <- substr(incoming, pad + 1L, nchar(incoming))
	label <- stringr::str_trim(body)
	if (!nzchar(label) || stringr::str_detect(label, "\\s")) return(incoming)
	own <- pad + nchar(body) - nchar(stringr::str_trim(body, side = "left")) + 1L
	base_g <- helper_text_graphemes_split(base)
	taken <- which(base_g != " " & seq_along(base_g) > pad)
	if (length(taken) == 0L) return(incoming)
	size <- nchar(label)
	for (start in seq(own, max(own, max(taken) + 2L))) {
		if (!any(taken >= start - 1L & taken <= start + size)) {
			if (start + size - 1L > limit) return(NULL)
			return(paste0(substr(incoming, 1L, pad),
			              strrep(" ", start - 1L - pad), label))
		}
	}
	NULL
}

# A layer row without anchors of its own: plain text such as a translation.
.layer_is_plain <- function(align_chars, align_mode) {
	(is.na(align_chars) || !nzchar(align_chars)) && !identical(align_mode, "point")
}

# Printed line of a (merged) verbal row on which the fragment ends that is
# running at `endsec`. The fragments are located in the wrapped lines by
# their share of the non-space characters: wrapping moves only spaces, and
# the few characters a symbol fold removes shift the share by less than a word.
.layout_fragment_end_line <- function(result, main_row, endsec) {
	.layout_fragment_end_line_in(result$rendered_lines[[main_row]],
	                             if (!is.null(result$fragments)) result$fragments[[main_row]] else NULL,
	                             nchar(result$prefix_cont[main_row]), endsec)
}

.layout_fragment_end_line_in <- function(main_lines, fragments, pad, endsec) {
	n_main <- length(main_lines)
	if (!is.data.frame(fragments) || nrow(fragments) < 2 || n_main < 2) return(n_main)
	fragment <- max(c(1L, which(fragments$startsec < endsec - 0.01)))
	if (fragment >= nrow(fragments)) return(n_main)
	count <- function(x) nchar(stringr::str_remove_all(x, "\\s"))
	share <- cumsum(count(fragments$content))[fragment] / sum(count(fragments$content))
	per_line <- count(substr(main_lines, pad + 1L, nchar(main_lines)))
	if (sum(per_line) == 0 || !is.finite(share)) return(n_main)
	line <- which(cumsum(per_line) >= share * sum(per_line) - 0.5)
	if (length(line) == 0) n_main else line[1]
}

# The rows a row follows with a bracket, and the rows those follow: a change in any of them moves its columns.
.pairs_rows_followed <- function(pairs, row) {
	found <- integer(0)
	new <- row
	while (length(new) > 0L) {
		new <- setdiff(unique(pairs$i_row[pairs$j_row %in% new]), c(found, row))
		found <- c(found, new)
	}
	found
}

# One step of making room for the parts of the joined plain rows of a
# verbal row, on the measured lines (see the call for the rule):
#   - a part that would meet the part before it on the same printed line:
#     blanks in front of its utterance, as many as are missing; more than 8
#     missing: a hard break in front of the utterance
#   - a part that runs past the right edge while its utterance is not the
#     first thing on its line: a hard break in front of the utterance, when
#     the part then fits on one line or when less than half a line is left
#     behind its start (with half a line or more it runs on in its column)
# Only the first such place of a row is changed; the caller measures again.
apply_plain_room <- function(ann, measured, ref_main, text_body_width,
                             mm_matches = NULL, anchor_chars = character(0), closing_first = FALSE,
                             rect_off = character(0), mondada = FALSE, pairs = NULL) {
	plain <- which(!ann$is_main & ann$join %in% TRUE & !is.na(ref_main) &
	               vapply(seq_len(nrow(ann)), function(j) {
	               	.layer_is_plain(ann$align_chars[j], ann$align_mode[j])
	               }, logical(1)))
	if (length(plain) == 0L) return(ann)
	changed <- integer(0)
	for (main_row in sort(unique(ref_main[plain]))) {
		# such a row waits while a row it follows changes on this pass: its brackets stand in columns about to move
		if (isTRUE(ann$room_waits[main_row]) && !is.null(pairs) && any(.pairs_rows_followed(pairs, main_row) %in% changed)) next
		key <- .row_memo_key("room", .row_memo_fields(ann, c(main_row, which(ref_main %in% main_row))),
			measured[[main_row]]$lines, text_body_width,
			if (is.null(mm_matches)) NULL else mm_matches[mm_matches$main_row %in% main_row, , drop = FALSE],
			.MARK$folded, anchor_chars, closing_first, rect_off, mondada = mondada)
		kept <- .LAYOUT_ROW_MEMO[[key]]
		if (is.null(kept)) {
			kept <- .row_memo_keep(key, .plain_room_row(main_row, plain, ann, measured, ref_main, text_body_width,
				mm_matches, anchor_chars, closing_first, rect_off)$text[main_row])
		}
		if (!identical(ann$text[main_row], kept)) changed <- c(changed, main_row)
		ann$text[main_row] <- kept
	}
	ann
}

# The step for one verbal row; `plain`: the joined plain rows of the transcript.
.plain_room_row <- function(only_row, plain, ann, measured, ref_main, text_body_width,
                            mm_matches = NULL, anchor_chars = character(0), closing_first = FALSE,
                            rect_off = character(0)) {
	talk <- function(graphemes) stringr::str_detect(graphemes, "^[\\p{L}\\p{N}]$")
	for (main_row in unique(ref_main[plain])) {
		if (!identical(main_row, only_row)) next
		if (!isTRUE(ann$wrap[main_row])) next
		cache <- measured[[main_row]]
		utterances <- ann$fragments[[main_row]]
		if (is.null(cache) || length(cache$lines) == 0L ||
		    !is.data.frame(utterances) || nrow(utterances) < 2) next
		pad <- nchar(ann$prefix_cont[main_row])
		# the width counts from the left edge of the line, prefix included
		limit <- if (is.finite(text_body_width)) text_body_width else Inf
		change <- NULL
		ends <- NULL
		for (j in plain[ref_main[plain] == main_row]) {
			parts <- ann$fragments[[j]]
			if (!is.data.frame(parts) || nrow(parts) == 0L) next
			skip <- if (!is.null(ann$indent_skip)) ann$indent_skip[j] else NA_character_
			starts <- .fragment_text_starts(cache$lines, utterances, pad, skip)
			if (is.null(ends)) ends <- .fragment_text_ends(cache$lines, utterances, pad)
			parts <- .plain_parts_closed(ann, j, parts, utterances, starts, ends)
			spans <- .utterance_spans(cache$lines, utterances, pad, starts)
			starts <- .plain_starts_shifted(starts, parts, utterances, cache$lines)
			rect_rows <- .plain_rectangle_rows(ann, j)
			rectangle <- rect_rows > 0L && is.finite(limit) && !paste0(main_row, ":*") %in% rect_off
			if (rectangle) {
				if (is.null(ends)) ends <- .fragment_text_ends(cache$lines, utterances, pad)
				edges <- .plain_part_edges(cache$lines, utterances, starts, pad, limit)
			}
			previous_line <- NA_integer_
			previous_end <- 0L
			for (f in seq_len(nrow(parts))) {
				text <- parts$content[f]
				if (is.na(text)) next
				text <- stringr::str_squish(text)
				if (!nzchar(text)) next
				utterance <- max(c(1L, which(utterances$startsec <= parts$startsec[f] + 0.01)))
				line <- starts$line[utterance]
				col <- starts$col[utterance]
				if (is.na(line) || is.na(col)) next
				opens_overlap <- stringr::str_detect(utterances$content[utterance], "^\\s*\\[")
				if (is.finite(limit)) {
					asked_sign <- .rect_sign_lines(utterances)[utterance]
					sp <- spans[[utterance]]
					# behind a rectangle a sign asked for, the part keeps one blank from it (a turn without descriptions came
					# past the same check below: "perfect" stood a row lower, under the rectangle of "vos queres LIder,", 203_047)
					if (identical(previous_line, line) && previous_end + 1L > col - 1L && nrow(sp) > 0L) {
						change <- list(kind = "pad", utterance = utterance, n = previous_end + 1L - (col - 1L))
						break
					}
					if (!(!is.na(asked_sign) && asked_sign >= 2L) && nrow(sp) > 0L &&
							!.row_has_descriptions(ann, ref_main, main_row)) {
						k <- nrow(sp)
						if (nchar(strsplit(text, " ", fixed = TRUE)[[1]][1]) > limit - col + 1L) {
							word_at <- .utterance_first_word_at(ann$text[main_row], utterances, utterance, skip)
							if (!is.na(word_at)) {
								change <- list(kind = "word", at = word_at)
								break
							}
							# no head to split off: the whole utterance goes down, its latch sign with it
							if (utterance >= 2L && !opens_overlap) {
								change <- list(kind = "break", utterance = utterance)
								break
							}
						}
						if (nchar(text) > limit - col + 1L && nchar(text) <= limit - pad &&
								.plain_may_break(cache$lines[line], col, pad, utterances$content[utterance], skip, utterance,
																carries = .plain_description_ahead(ann, cache, main_row, line, col,
																																		mm_matches, anchor_chars))) {
							change <- list(kind = "break", utterance = utterance)
							break
						}
						v <- which(starts$line == sp$line[k] & starts$col > sp$first[k])
						v <- intersect(v, .parts_utterances(parts, utterances))
						follow <- if (length(v) > 0L) v[which.min(starts$col[v])] else NA_integer_
						over <- .plain_by_line_pieces(text, sp, if (is.na(follow)) NA_integer_ else starts$col[follow],
																					limit, nchar(ann$prefix_cont[j]),
						                              head_shift = starts$shift[utterance])$over
						if (over > 0L) {
							if (!is.na(follow)) {
								line_graphemes <- helper_text_graphemes_split(cache$lines[sp$line[k]])
								word_end <- starts$col[follow]
								while (word_end < length(line_graphemes) && !identical(line_graphemes[word_end + 1L], " ")) word_end <- word_end + 1L
								if (word_end + over <= limit) {
									change <- list(kind = "pad", utterance = follow, n = over)
									break
								}
								if (!stringr::str_detect(utterances$content[follow], "^\\s*\\[")) {
									change <- list(kind = "break", utterance = follow)
									break
								}
							} else {
								word_at <- .utterance_last_word_at(ann$text[main_row], sp$g_first[k], sp$g_last[k])
								if (!is.na(word_at)) {
									change <- list(kind = "word", at = word_at)
									break
								}
							}
						}
						next
					}
				}
				if (identical(previous_line, line) && previous_end + 1L > col - 1L) {
					missing <- previous_end + 1L - (col - 1L)
					# however wide the hole: the utterance stays on its line (user
					# 22.12.2026; until then it began a new line beyond 8 blanks, which
					# sent "perFECto." of 203_047 down from behind "vos queres LIder,")
					change <- list(kind = "pad", utterance = utterance, n = missing)
					break
				}
				wide <- .plain_part_wide(text, col, limit, pad)
				may_break <- .plain_may_break(cache$lines[line], col, pad, utterances$content[utterance],
				                              skip, utterance,
				                              carries = .plain_description_ahead(ann, cache, main_row, line, col,
				                                                                 mm_matches, anchor_chars))
				# Rectangle (user 08.12.2026): a part whose utterance ends on the line
				# where it begins stays in the columns up to the next utterance, in at
				# most `rect_rows` rows; what it lacks is made by blanks in front of the
				# next utterance (up to 8) or by a new line for its own utterance.
				# Else the rule of today.
				previous_line <- line
				previous_end <- col + nchar(text) - 1L
				if (rectangle && identical(ends[utterance], line) &&
				    !paste(main_row, utterance, sep = ":") %in% rect_off &&
				    !(.rect_sign_only(ann, j) && !isTRUE(.rect_sign_lines(utterances)[utterance] >= 2L))) {
					width <- edges$right[utterance] - col + 1L
					asked <- .rect_sign_lines(utterances)[utterance]
					need <- .plain_rect_width(text, if (!is.na(asked) && asked >= 2L) asked else rect_rows)
					follow <- edges$next_utterance[utterance]
					# one row with up to 8 blanks before two rows, as without the rectangle
					# (402_009 line 13: "that('s" / "it)" cost a line that 5 blanks spare)
					if (nchar(text) > width && !is.na(follow) && nchar(text) - width <= 8L) {
						change <- list(kind = "pad", utterance = follow, n = nchar(text) - width)
						break
					}
					if (need > width && !is.na(follow) && need - width <= 8L) {
						change <- list(kind = "pad", utterance = follow, n = need - width)
						break
					}
					if (need > width && (!is.na(follow) || wide) && may_break) {
						change <- list(kind = "break", utterance = utterance)
						break
					}
					# a rectangle that cannot get its width stays narrower and longer;
					# the next part keeps clear of the width it needs
					previous_end <- col + max(nchar(.plain_part_chunks(text, max(width, need)))) - 1L
				} else if (wide && may_break) {
					change <- list(kind = "break", utterance = utterance)
					break
				}
			}
			if (!is.null(change)) break
		}
		if (is.null(change)) next
		graphemes <- helper_text_graphemes_split(ann$text[main_row])
		if (identical(change$kind, "word")) {
			if (identical(graphemes[change$at - 1L], HARD_BREAK_CHAR)) next
			graphemes <- append(graphemes, HARD_BREAK_CHAR, after = change$at - 1L)
			ann$text[main_row] <- paste(graphemes, collapse = "")
			next
		}
		boundary <- .fragment_boundary_in_text(graphemes, utterances, change$utterance)
		if (is.na(boundary) || boundary <= 1L) next
		if (identical(change$kind, "break")) {
			if (identical(graphemes[boundary - 1L], HARD_BREAK_CHAR) ||
			    identical(graphemes[boundary], HARD_BREAK_CHAR)) next
			# the marks that lead the utterance go down with it, but what
			# ends stays on the upper line, like at an early break (706_002
			# line 14: the closing square of Stu went into the next block)
			if (isTRUE(closing_first) && !is.null(mm_matches) &&
			    graphemes[boundary] %in% anchor_chars) {
				last <- boundary
				while (last < length(graphemes) && graphemes[last + 1L] %in% anchor_chars) last <- last + 1L
				split <- .cluster_closing_first(ann, mm_matches, main_row,
				                                graphemes, boundary, last, anchor_chars)
				graphemes[boundary:last] <- split$graphemes
				boundary <- boundary + split$closing
			}
			graphemes <- append(graphemes, HARD_BREAK_CHAR, after = boundary - 1L)
		} else {
			graphemes <- append(graphemes, rep(" ", change$n), after = boundary - 1L)
		}
		ann$text[main_row] <- paste(graphemes, collapse = "")
	}
	ann
}

# ---- a plain part runs on under the lines of its utterance ----
# One row per printed line; the rectangle and "no word of the utterance moves
# down" stay where the turn carries descriptions (706_002: a moved word tore
# `|turns torso twd stuf--|`).

# Per utterance: the printed lines that hold a word of it (pauses left out),
# with the first and last column and the running number of these letters.
.utterance_spans <- function(lines, utterances, pad, starts) {
	found <- .line_talk_positions(lines, pad)
	found$pause <- rep(FALSE, nrow(found))
	for (l in unique(found$line)) {
		loc <- stringr::str_locate_all(lines[l], "\\((?:[0-9.]+|[.\\-]{1,3})\\)|<<[^>]*>|\\(\\([^)]*\\)\\)|\u00b0h+|h+\u00b0")[[1]]
		if (nrow(loc) == 0L) next
		rows <- which(found$line == l)
		found$pause[rows] <- vapply(found$col[rows], function(col) any(col >= loc[, 1] & col <= loc[, 2]), logical(1))
	}
	counts <- vapply(.text_graphemes_talk(utterances$content)$talk, sum, integer(1))
	before <- cumsum(c(0L, counts))[seq_along(counts)]
	empty <- data.frame(line = integer(0), first = integer(0), last = integer(0), g_first = integer(0), g_last = integer(0))
	lapply(seq_len(nrow(utterances)), function(u) {
		if (counts[u] == 0L || is.na(starts$line[u])) return(empty)
		idx <- seq.int(before[u] + 1L, before[u] + counts[u])
		idx <- idx[idx <= nrow(found)]
		idx <- idx[!found$pause[idx]]
		idx <- idx[found$line[idx] > starts$line[u] | (found$line[idx] == starts$line[u] & found$col[idx] >= starts$col[u])]
		if (length(idx) == 0L) return(empty)
		# split() keeps the lines in rising order; the table is put together by hand,
		# data.frame() cost a third of the room step in a turn of 62 utterances
		groups <- split(idx, found$line[idx])
		structure(list(line = unname(vapply(groups, function(i) found$line[i[1]], found$line[1])),
			first = unname(vapply(groups, function(i) min(found$col[i]), found$col[1])),
			last = unname(vapply(groups, function(i) max(found$col[i]), found$col[1])),
			g_first = unname(vapply(groups, min, integer(1))), g_last = unname(vapply(groups, max, integer(1)))),
			names = c("line", "first", "last", "g_first", "g_last"), row.names = names(groups), class = "data.frame")
	})
}

# The words of a plain text; a comment in double parentheses stays one piece.
.plain_text_units <- function(text) {
	words <- strsplit(text, " ", fixed = TRUE)[[1]]
	open <- cumsum(stringr::str_count(words, stringr::fixed("(("))) - cumsum(stringr::str_count(words, stringr::fixed("))")))
	if (!any(open > 0L)) return(words)
	group <- cumsum(c(TRUE, open[-length(open)] <= 0L))
	unname(vapply(split(words, group), paste, character(1), collapse = " "))
}

# How much of the original stands on each printed line of an utterance (spans of .utterance_spans()): its letters,
# pauses left out. Tokens would count 'beBIEN[do-]=[SAbes;' or 'va_a' as one word.
.utterance_line_words <- function(lines, spans) {
	if (nrow(spans) < 2L) return(NULL)
	vapply(seq_len(nrow(spans)), function(j) {
		part <- stringr::str_sub(lines[spans$line[j]], spans$first[j], spans$last[j])
		part <- stringr::str_remove_all(part, "\\((?:[0-9.]+|[.\\-]{1,3})\\)|<<[^>]*>|\\(\\([^)]*\\)\\)")
		max(1L, stringr::str_count(part, "\\p{L}"))
	}, integer(1))
}

# The words of the original on each printed line of an utterance: what stands between blanks and holds a letter,
# pauses and comments left out. For a gloss, which has one word for each of them.
.utterance_line_tokens <- function(lines, spans) {
	if (nrow(spans) < 2L) return(NULL)
	vapply(seq_len(nrow(spans)), function(j) {
		part <- stringr::str_sub(lines[spans$line[j]], spans$first[j], spans$last[j])
		part <- stringr::str_remove_all(part, "\\((?:[0-9.]+|[.\\-]{1,3})\\)|<<[^>]*>|\\(\\([^)]*\\)\\)")
		tokens <- stringr::str_split(stringr::str_squish(part), " ")[[1]]
		sum(stringr::str_detect(tokens, "\\p{L}"))
	}, integer(1))
}

# What divides a plain text over the printed lines of its annotation: for a gloss with as many words as the
# original the words on each line (exact), else the letters on each line (a share).
.plain_line_counts <- function(text, lines, spans, wordwise) {
	if (isTRUE(wordwise)) {
		tokens <- .utterance_line_tokens(lines, spans)
		if (!is.null(tokens) && sum(tokens) == length(.plain_text_units(text))) return(list(counts = tokens, exact = TRUE))
	}
	list(counts = .utterance_line_words(lines, spans), exact = FALSE)
}

# One row of the text under each line of the utterance; on its last line the
# rest, bounded by the next utterance. `over`: columns the rest lacks there.
.plain_by_line_pieces <- function(text, spans, follow_col, limit, own_pad, head_shift = 0L, counts = NULL, exact = FALSE) {
	words <- .plain_text_units(text)
	pieces <- list()
	k <- nrow(spans)
	over <- 0L
	# words a line may take: by the share of the original words printed on it (user 28.12.2026: 5 of 8 original words
	# on line 1 - about 5/8 of the words of the translation under it), none empty while words are left
	share <- rep(length(words), k)
	if (!is.null(counts) && length(counts) == k && k > 1L && sum(counts) > 0L) {
		total <- length(words)
		upto <- as.integer(floor(total * cumsum(counts) / sum(counts) + 0.5))
		upto <- pmin(pmax(upto, seq_len(k)), total - (k - seq_len(k)))
		upto <- pmax(cummax(upto), pmin(seq_len(k), total))
		share <- diff(c(0L, upto))
	}
	# a gloss is word by word: with as many words as the original each line gets the words of its own words, on as
	# many rows as they need (the share by letters put 'comp go.2sg.prs.sbjv towards' under 'atr\u00c1s.', 203_047)
	exact <- isTRUE(exact) && !is.null(counts) && length(counts) == k && k > 1L && sum(counts) == length(words)
	if (exact) share <- as.integer(counts)
	for (j in seq_len(k)) {
		col <- max(spans$first[j] - (if (j == 1L) head_shift else 0L), own_pad + 1L)
		if (exact && j < k) {
			if (share[j] < 1L) next
			mine <- words[seq_len(share[j])]
			words <- words[-seq_len(share[j])]
			room <- max(limit - col + 1L, max(nchar(mine)))
			if (col + room - 1L > limit) col <- max(own_pad + 1L, limit - room + 1L)
			pieces[[length(pieces) + 1L]] <- list(line = spans$line[j], col = col, chunks = .plain_part_chunks(paste(mine, collapse = " "), room))
			if (length(words) == 0L) break
			next
		}
		if (j < k) {
			room <- limit - col + 1L
			n <- 0L
			used <- 0L
			while (n < min(length(words), share[j]) && used + (n > 0L) + nchar(words[n + 1L]) <= room) {
				used <- used + (n > 0L) + nchar(words[n + 1L])
				n <- n + 1L
			}
			if (n > 0L) {
				pieces[[length(pieces) + 1L]] <- list(line = spans$line[j], col = col, chunks = paste(words[seq_len(n)], collapse = " "))
				words <- words[-seq_len(n)]
			}
			if (length(words) == 0L) break
		} else {
			right <- if (is.na(follow_col)) limit else min(limit, follow_col - 2L)
			rest <- paste(words, collapse = " ")
			over <- max(0L, nchar(rest) - (right - col + 1L))
			room <- max(right - col + 1L, max(nchar(words)))
			if (col + room - 1L > limit) col <- max(own_pad + 1L, limit - room + 1L)
			pieces[[length(pieces) + 1L]] <- list(line = spans$line[j], col = col, chunks = .plain_part_chunks(rest, room))
		}
	}
	list(pieces = pieces, over = as.integer(over))
}

.utterance_first_word_at <- function(text, utterances, index, skip_regex) {
	graphemes <- helper_text_graphemes_split(text)
	at <- which(.text_graphemes_talk(text)$talk[[1]])
	pieces <- .text_graphemes_talk(utterances$content)
	totals <- vapply(pieces$talk, sum, integer(1))
	in_head <- 0L
	if (!is.na(skip_regex)) {
		skipped <- stringr::str_extract(.mark_typed_text(utterances$content[index]), skip_regex)
		head <- if (is.na(skipped)) 0L else length(helper_text_graphemes_split(skipped))
		in_head <- sum(pieces$talk[[index]][seq_len(min(head, length(pieces$talk[[index]])))])
	}
	before <- sum(totals[seq_len(index - 1L)])
	if (in_head < 1L || before + in_head + 1L > length(at)) return(NA_integer_)
	start <- at[before + in_head + 1L]
	while (start > 1L && !graphemes[start - 1L] %in% c(" ", HARD_BREAK_CHAR)) start <- start - 1L
	if (start <= 1L || !identical(graphemes[start - 1L], " ")) return(NA_integer_)
	start
}

# Index at which the last word of an utterance on a printed line begins; NA
# when that word is the first of the utterance on the line.
.utterance_last_word_at <- function(text, g_first, g_last) {
	graphemes <- helper_text_graphemes_split(text)
	at <- which(.text_graphemes_talk(text)$talk[[1]])
	if (g_last > length(at)) return(NA_integer_)
	start <- at[g_last]
	while (start > 1L && !graphemes[start - 1L] %in% c(" ", HARD_BREAK_CHAR)) start <- start - 1L
	if (start <= 1L || !identical(graphemes[start - 1L], " ") || start <= at[g_first]) return(NA_integer_)
	start
}

# The parts of a joined plain row with the separator of its style behind a
# part whose next part begins on the printed line on which its own utterance
# ends: the two stand side by side there and show no border otherwise (user
# 15.12.2026: "ich schwoere, ich habe mich verlaufen gut"). None at the end of
# a line (convention) and none after a part that already ends in punctuation.
.plain_parts_closed <- function(ann, i, parts, utterances, starts, ends) {
	separator <- if (is.null(ann$join_separator)) NA_character_ else ann$join_separator[i]
	if (!is.data.frame(parts) || nrow(parts) < 2L || is.na(separator) || !nzchar(separator)) return(parts)
	text <- stringr::str_trim(parts$content, side = "right")
	filled <- which(!is.na(text) & nzchar(stringr::str_squish(text)))
	of <- vapply(parts$startsec, function(s) max(c(1L, which(utterances$startsec <= s + 0.01))), integer(1))
	for (k in seq_len(length(filled) - 1L)) {
		f <- filled[k]
		next_line <- starts$line[of[filled[k + 1L]]]
		if (is.na(next_line) || !identical(as.integer(ends[of[f]]), as.integer(next_line))) next
		if (stringr::str_detect(text[f], "[.,;:!?\\-]$")) next
		parts$content[f] <- paste0(text[f], PART_BORDER_CHAR)
	}
	parts
}

# A part that begins with the signs its utterance begins with ("\u00b0t" under
# "[\u00b0t    ]") starts under these signs, not under the first letter behind
# them (user 15.12.2026): the columns it moves to the left.
.plain_part_head_shift <- function(text, lines, line, col) {
	if (is.na(line) || is.na(col) || is.na(text)) return(0L)
	head <- stringr::str_extract(text, "^[^\\p{L}\\p{N}\\s]+(?=[\\p{L}\\p{N}])")
	if (is.na(head)) return(0L)
	signs <- helper_text_graphemes_split(head)
	printed <- helper_text_graphemes_split(lines[line])
	from <- col - length(signs)
	if (from < 1L || col - 1L > length(printed)) return(0L)
	if (identical(printed[seq.int(from, col - 1L)], signs)) length(signs) else 0L
}

# The starts of the utterances as the parts of a plain row use them: moved
# to the left by the signs a part shares with its utterance (`shift`).
.plain_starts_shifted <- function(starts, parts, utterances, lines) {
	starts$shift <- rep(0L, nrow(starts))
	if (!is.data.frame(parts)) return(starts)
	for (f in seq_len(nrow(parts))) {
		u <- max(c(1L, which(utterances$startsec <= parts$startsec[f] + 0.01)))
		if (starts$shift[u] > 0L) next
		starts$shift[u] <- .plain_part_head_shift(stringr::str_squish(parts$content[f]), lines, starts$line[u], starts$col[u])
	}
	starts$col <- starts$col - starts$shift
	starts
}

# The utterances that have a part in this plain row: only they bound the part before them.
.parts_utterances <- function(parts, utterances) {
	has <- !is.na(parts$content) & nzchar(stringr::str_squish(parts$content))
	unique(vapply(parts$startsec[has], function(s) max(c(1L, which(utterances$startsec <= s + 0.01))), integer(1)))
}

# A layer row with descriptions belongs to the verbal row: there the rectangle stays.
.row_has_descriptions <- function(ann, ref_main, main_row) {
	any(!ann$is_main & !is.na(ref_main) & ref_main == main_row & !is.na(ann$align_chars) & nzchar(ann$align_chars) &
			!(ann$align_mode %in% "point"))
}

# The part does not fit behind the start of its utterance: it would fit on
# one line, or less than half a line is left behind its start (measured
# 2026-12-06: without the second case about 100 parts of 208_005 and 406_002
# ran down the right edge one word per line).
.plain_part_wide <- function(text, col, limit, pad) {
	room <- limit - col + 1L
	is.finite(limit) && nchar(text) > room && (nchar(text) <= limit - pad || room < (limit - pad) / 2)
}

# The utterance may begin a new line: there is talk in front of it on its
# line, and it opens no overlap bracket.
.plain_may_break <- function(line_text, col, pad, content, skip, utterance, carries = FALSE) {
	# An utterance that opens with an overlap bracket stays on its line: its
	# place belongs to the overlap. Taken to a new line, "[SI?]" of 208_005
	# was printed nine lines down, behind the rows of the other speakers that
	# overlap the turn.
	if (utterance < 2L || stringr::str_detect(content, "^\\s*\\[")) return(FALSE)
	graphemes <- helper_text_graphemes_split(line_text)
	ahead <- if (col - 1L > pad) graphemes[(pad + 1L):(col - 1L)] else character(0)
	# the letters of the utterance's own head ("<<all> ") stand in front of its
	# first text character too, but they are no talk before it: counted,
	# "+<<all> (nos)_vamos" of 212_001 was broken off its "+" and the "+"
	# stood alone on a numbered line (measured 2026-12-07)
	own_head <- if (is.na(skip)) NA_character_ else stringr::str_extract(.mark_typed_text(content), skip)
	own_head_talk <- if (is.na(own_head)) 0L else .plain_talk_count(own_head)
	carries || .plain_talk_count(paste(ahead, collapse = "")) > own_head_talk
}

# A layer description opens and closes on `line` in front of `col`: the stretch
# in front holds no talk, but it carries a whole description ("+(2.3)+" of
# 212_001 carries "+accomodates blanket+").
.plain_description_ahead <- function(ann, cache, main_row, line, col, mm_matches, anchor_chars) {
	if (is.null(mm_matches) || nrow(mm_matches) == 0L || is.null(cache$positions)) return(FALSE)
	pos <- cache$positions[cache$positions$line == line & cache$positions$col < col, , drop = FALSE]
	if (nrow(pos) < 2L) return(FALSE)
	m <- mm_matches[mm_matches$main_row == main_row, , drop = FALSE]
	shown <- function(char, occurrence) {
		r <- occurrence
		# the column: two marks of one line are compared by where they stand, their numbers count per place
		if (!is.na(r) && any(pos$char == char & pos$occurrence == r)) pos$col[pos$char == char & pos$occurrence == r][1] else NA_integer_
	}
	for (k in seq_len(nrow(m))) {
		open <- shown(m$char[k], m$main_occurrence[k])
		if (is.na(open)) next
		if (!.layer_symbol_opens(ann, m$layer_row[k], m$char[k], m$layer_occurrence[k],
		                         anchor_chars)) next
		after <- .mark_neighbor(helper_text_graphemes_split(ann$content[m$layer_row[k]]), m$char[k], m$layer_occurrence[k], 1L)
		close <- m[m$layer_row == m$layer_row[k] & m$char == after$char &
		           m$layer_occurrence %in% after$occurrence, , drop = FALSE]
		# both ends on one printed mark (a mark typed twice, folded) carry nothing
		if (nrow(close) > 0L && isTRUE(shown(close$char[1], close$main_occurrence[1]) > open)) return(TRUE)
	}
	FALSE
}

# Letters and digits of a text, pauses left out: a pause is no talk. Counted,
# the digits of "(0.2)" let "apUnto" of 402_009 break off its pause, and the
# pause stood alone on a numbered line (user rule R1, 2026-12-09).
.plain_talk_count <- function(text) {
	text <- stringr::str_remove_all(text, "\\((?:[0-9.]+|[.\\-]{1,3})\\)")
	sum(stringr::str_detect(helper_text_graphemes_split(text), "^[\\p{L}\\p{N}]$"))
}

# Index in the text of a merged verbal row at which fragment `index`
# begins: in front of the marks and openers that lead its first text
# character. Found by counting letters and digits, like the starts in the
# rendered lines; NA when the text does not hold the fragment's talk.
.fragment_boundary_in_text <- function(graphemes, fragments, index) {
	talk <- function(x) stringr::str_detect(x, "^[\\p{L}\\p{N}]$")
	at <- which(talk(graphemes))
	counts <- vapply(fragments$content, function(content) {
		if (is.na(content)) 0L else sum(talk(helper_text_graphemes_split(content)))
	}, integer(1))
	before <- sum(counts[seq_len(index - 1L)])
	if (index < 2L || before < 1L || counts[index] < 1L || before + 1L > length(at)) return(NA_integer_)
	own <- helper_text_graphemes_split(stringr::str_trim(fragments$content[index]))
	head <- which(talk(own))[1] - 1L
	as.integer(max(at[before] + 1L, at[before + 1L] - head))
}

# A joined plain layer row (translation with style join): every part
# starts directly under the printed line on which ITS utterance begins, in
# the column of the first text character of that utterance; from there it
# runs on its own (user decision 2026-12-06: "the translation has to begin
# where the original begins, after that the two may be divided
# differently"). Before, the parts whose utterances ENDED on a line were
# joined with commas under that line with the indent of the first one, so
# "I loosen up" stood under the line below its "aFLO:jo".
# Parts of one printed line share a line while one blank stays between
# them (user 2026-12-07; until then two); a part that would meet the one
# before it takes a line of its own.
# A part longer than the room behind its start goes on below it in its
# column. `single`: also rows of one utterance. NULL when the row is no
# such row.
.plain_start_lines <- function(ann, i, ref_main, rendered_cache, width, single = FALSE,
                              rect_off = character(0)) {
	started <- .plain_start_lines_set(ann, i, ref_main, rendered_cache, width, single, rect_off)
	if (is.null(started)) return(NULL)
	separator <- if (is.null(ann$join_separator) || is.na(ann$join_separator[i])) "" else ann$join_separator[i]
	started$lines <- stringr::str_replace_all(started$lines, paste0(PART_BORDER_CHAR, "(?=\\s*$)"), "")
	started$lines <- stringr::str_replace_all(started$lines, stringr::fixed(PART_BORDER_CHAR), separator)
	started
}

.plain_start_lines_set <- function(ann, i, ref_main, rendered_cache, width, single = FALSE,
                                   rect_off = character(0), divide = TRUE) {
	if (isTRUE(ann$is_main[i]) || !isTRUE(ann$join[i]) || is.null(ann$fragments)) return(NULL)
	if (!.layer_is_plain(ann$align_chars[i], ann$align_mode[i])) return(NULL)
	parts <- ann$fragments[[i]]
	main_row <- ref_main[i]
	if (!is.data.frame(parts) || nrow(parts) < 1 || is.na(main_row)) return(NULL)
	utterances <- ann$fragments[[main_row]]
	cache <- rendered_cache[[main_row]]
	# a row of one utterance only where the lines are set under the line of
	# their target (Mondada); in GAT a row is one annotation and its
	# translation follows the whole of it
	if (!is.data.frame(utterances) || nrow(utterances) < (if (isTRUE(single)) 1L else 2L) ||
	    is.null(cache) || length(cache$lines) == 0) return(NULL)
	skip <- if (!is.null(ann$indent_skip)) ann$indent_skip[i] else NA_character_
	starts <- .fragment_text_starts(cache$lines, utterances,
	                                nchar(ann$prefix_cont[main_row]), skip)
	parts <- .plain_parts_closed(ann, i, parts, utterances, starts,
	                             .fragment_text_ends(cache$lines, utterances, nchar(ann$prefix_cont[main_row])))
	starts <- .plain_starts_shifted(starts, parts, utterances, cache$lines)
	prefix <- ann$prefix_cont[i]
	own_pad <- nchar(prefix)
	# `width` counts from the left edge of the line, prefix included
	limit <- if (is.finite(width)) width else Inf
	rect_rows <- .plain_rectangle_rows(ann, i)
	keep <- .row_has_descriptions(ann, ref_main, main_row)
	turn_off <- paste0(main_row, ":*") %in% rect_off | paste(main_row, seq_len(nrow(utterances)), sep = ":") %in% rect_off
	over <- rep(FALSE, nrow(utterances))
	# a turn or an utterance that runs free keeps the border of rule 6.8: a part
	# that would pass the next annotation is printed in its rectangle
	if (rect_rows > 0L && any(turn_off) && is.finite(limit)) {
		over <- .plain_parts_over(parts, utterances, cache$lines, starts,
		                          nchar(ann$prefix_cont[main_row]), limit)
	}
	drawn <- rect_rows > 0L && (!all(turn_off) || any(over))
	if (is.finite(limit) && (drawn || (isTRUE(single) && !keep))) {
		return(.plain_start_lines_rect(parts, utterances, cache$lines, starts, prefix, limit,
		                               nchar(ann$prefix_cont[main_row]),
		                               off = (turn_off & !over) | !drawn |
		                               	(.rect_sign_only(ann, i) & !(.rect_sign_lines(utterances) >= 2L) %in% TRUE),
		                               keep = keep,
		                               wordwise = stringr::str_detect(stringr::str_to_lower(ann$tierName[i]), "#gloss") %in% TRUE))
	}
	lines <- character(0)
	targets <- integer(0)
	# (turns with descriptions come here: the text of an annotation printed on several lines is divided like in
	# .plain_start_lines_rect_set(), user 28.12.2026)
	# (a tier of glosses is known by its name: the engine is told no kind of a plain layer)
	wordwise <- stringr::str_detect(stringr::str_to_lower(ann$tierName[i]), "#gloss") %in% TRUE
	line_spans <- if (isTRUE(divide) && isTRUE(single) && is.finite(limit))
		.utterance_spans(cache$lines, utterances, nchar(ann$prefix_cont[main_row]), starts) else NULL
	divided <- FALSE
	open_line <- NULL
	open_target <- NA_integer_
	close_line <- function() {
		if (!is.null(open_line)) {
			lines <<- c(lines, open_line)
			targets <<- c(targets, open_target)
		}
		open_line <<- NULL
	}
	for (f in seq_len(nrow(parts))) {
		text <- parts$content[f]
		if (is.na(text)) next
		text <- stringr::str_squish(text)
		if (!nzchar(text)) next
		utterance <- max(c(1L, which(utterances$startsec <= parts$startsec[f] + 0.01)))
		target <- starts$line[utterance]
		col <- starts$col[utterance]
		if (is.na(target) || is.na(col)) {
			target <- if (is.na(open_target)) 1L else open_target
			col <- own_pad + 1L
		}
		col <- max(col, own_pad + 1L)
		sp <- if (is.null(line_spans) || is.na(starts$line[utterance])) NULL else line_spans[[utterance]]
		if (!is.null(sp) && nrow(sp) > 1L) {
			v <- which(starts$line == sp$line[nrow(sp)] & starts$col > sp$first[nrow(sp)])
			v <- intersect(v, .parts_utterances(parts, utterances))
			by <- .plain_line_counts(text, cache$lines, sp, wordwise)
			set <- .plain_by_line_pieces(text, sp, if (length(v) > 0L) min(starts$col[v]) else NA_integer_, limit, own_pad,
			                             head_shift = starts$shift[utterance], counts = by$counts, exact = by$exact)
			if (set$over == 0L && length(set$pieces) > 1L) {
				divided <- TRUE
				for (piece in set$pieces) {
					if (!is.null(open_line) && (!identical(open_target, piece$line) || nchar(open_line) + 1L > piece$col - 1L)) close_line()
					if (is.null(open_line)) {
						open_line <- prefix
						open_target <- piece$line
					}
					open_line <- paste0(open_line, strrep(" ", piece$col - 1L - nchar(open_line)), piece$chunks[1])
					if (length(piece$chunks) > 1L) {
						close_line()
						lines <- c(lines, paste0(prefix, strrep(" ", piece$col - 1L - own_pad), piece$chunks[-1]))
						targets <- c(targets, rep(piece$line, length(piece$chunks) - 1L))
					}
				}
				next
			}
		}
		# An utterance that begins near the right edge (after an overlap
		# shift) and cannot begin a new line: with less than half a line
		# behind its start the part moves to the left until it fits, instead
		# of running down the edge one word per line. A word longer than the
		# room moves it too: no line may run past the width.
		flutter <- NULL
		rest_col <- col
		if (is.finite(limit)) {
			room <- limit - col + 1L
			first_word <- nchar(strsplit(text, " ", fixed = TRUE)[[1]][1])
			if (nchar(text) > room && room < (limit - own_pad) / 2 && first_word <= room) {
				# the part begins where its original begins and runs on in the next row; only that row moves to the left, as
				# far as it must (user 30.12.2026; until then the whole part moved left, 203_049 l.10)
				head <- .plain_part_chunks(text, room)[1]
				rest <- stringr::str_trim(stringr::str_sub(text, nchar(head) + 1L))
				rest_col <- max(own_pad + 1L, min(col, limit - nchar(rest) + 1L))
				flutter <- c(head, .plain_part_chunks(rest, limit - rest_col + 1L))
			} else if (nchar(text) > room && room < (limit - own_pad) / 2) {
				col <- max(own_pad + 1L, limit - nchar(text) + 1L)
			}
			longest <- max(nchar(strsplit(text, " ", fixed = TRUE)[[1]]))
			if (is.null(flutter) && col + longest - 1L > limit) col <- max(own_pad + 1L, limit - longest + 1L)
		}
		chunks <- if (!is.null(flutter)) flutter else .plain_part_chunks(text, if (is.finite(limit)) limit - col + 1L else Inf)
		if (is.null(flutter)) rest_col <- col
		if (!is.null(open_line) &&
		    (!identical(open_target, target) || nchar(open_line) + 1L > col - 1L)) close_line()
		if (is.null(open_line)) {
			open_line <- prefix
			open_target <- target
		}
		open_line <- paste0(open_line, strrep(" ", col - 1L - nchar(open_line)), chunks[1])
		if (length(chunks) > 1L) {
			close_line()
			lines <- c(lines, paste0(prefix, strrep(" ", rest_col - 1L - own_pad), chunks[-1]))
			targets <- c(targets, rep(target, length(chunks) - 1L))
		}
	}
	close_line()
	if (length(lines) == 0L) return(NULL)
	# (the rows before the division: .print_height())
	if (divided) attr(targets, "height") <- length(.plain_start_lines_set(ann, i, ref_main, rendered_cache, width, single, rect_off, divide = FALSE)$lines)
	list(lines = lines, targets = targets)
}

# The rows a joined plain part may take as a rectangle (profile field
# "rectangle" of its style, user 08.12.2026); 0: no rectangle.
.plain_rectangle_rows <- function(ann, i) {
	if (is.null(ann$plain_rectangle)) return(0L)
	rows <- suppressWarnings(as.integer(ann$plain_rectangle[i]))
	if (length(rows) != 1L || is.na(rows) || rows < 1L) 0L else rows
}

# The lines of a joined plain row with rectangles: every part is placed by
# .plain_rect_part(); row k of the parts of one printed line share a row, and
# a part starts as high as all its rows stay clear of the parts before it.
.plain_start_lines_rect <- function(parts, utterances, cache_lines, starts, prefix, limit, pad_main, off, keep = FALSE, wordwise = FALSE) {
	out <- .plain_start_lines_rect_set(parts, utterances, cache_lines, starts, prefix, limit, pad_main, off, keep = keep, wordwise = wordwise)
	if (is.null(out)) return(NULL)
	# the rows the row had with its lines filled: the searches compare the height of two prints with that number
	if (isTRUE(out$divided)) {
		filled <- .plain_start_lines_rect_set(parts, utterances, cache_lines, starts, prefix, limit, pad_main, off, keep = keep, divide = FALSE)
		attr(out$targets, "height") <- length(filled$lines)
	}
	out$divided <- NULL
	out
}

.plain_start_lines_rect_set <- function(parts, utterances, cache_lines, starts, prefix, limit,
                                    pad_main, off, keep = FALSE, divide = TRUE, wordwise = FALSE) {
	divided <- FALSE
	own_pad <- nchar(prefix)
	ends <- .fragment_text_ends(cache_lines, utterances, pad_main)
	edges <- .plain_part_edges(cache_lines, utterances, starts, pad_main, limit)
	spans <- .utterance_spans(cache_lines, utterances, pad_main, starts)
	# (a turn with descriptions keeps its texts in their rectangles; its gloss goes word by word under its lines all the same)
	by_words <- function(u, text) isTRUE(divide) && isTRUE(wordwise) && !is.na(starts$line[u]) && nrow(spans[[u]]) > 1L &&
		.plain_line_counts(text, cache_lines, spans[[u]], TRUE)$exact
	grid <- list()
	order_targets <- integer(0)
	open_target <- NA_integer_
	for (f in seq_len(nrow(parts))) {
		text <- parts$content[f]
		if (is.na(text)) next
		text <- stringr::str_squish(text)
		if (!nzchar(text)) next
		utterance <- max(c(1L, which(utterances$startsec <= parts$startsec[f] + 0.01)))
		target <- starts$line[utterance]
		col <- starts$col[utterance]
		bounded <- identical(ends[utterance], target) && !off[utterance]
		if (is.na(target) || is.na(col)) {
			target <- if (is.na(open_target)) 1L else open_target
			col <- own_pad + 1L
			bounded <- FALSE
		}
		col <- max(col, own_pad + 1L)
		open_target <- target
		right <- edges$right[utterance]
		asked <- .rect_sign_lines(utterances)[utterance]
		forced <- bounded && !is.na(asked) && asked >= 2L
		# With a sign the rectangle of the last utterance of a line ends with
		# the utterance, not at the width; wider only where its rows need it.
		if (forced && is.na(edges$next_utterance[utterance])) {
			right <- min(limit, max(.utterance_end_col(cache_lines, utterances, utterance, target, pad_main, col),
			                        col + .plain_rect_width(text, asked) - 1L))
		}
		if (!forced && (!keep || by_words(utterance, text)) && !is.na(starts$line[utterance]) && nrow(spans[[utterance]]) > 0L) {
			sp <- spans[[utterance]]
			last_line <- sp$line[nrow(sp)]
			v <- which(starts$line == last_line & starts$col > sp$first[nrow(sp)])
			v <- intersect(v, .parts_utterances(parts, utterances))
			follow_col <- if (length(v) > 0L) min(starts$col[v]) else NA_integer_
			by <- .plain_line_counts(text, cache_lines, sp, wordwise)
			set <- .plain_by_line_pieces(text, sp, follow_col, limit, own_pad, head_shift = starts$shift[utterance],
			                             counts = if (divide) by$counts else NULL, exact = divide && by$exact)
			# the last part would run under the next annotation: the lines are filled as far as they go instead
			if (set$over > 0L) set <- .plain_by_line_pieces(text, sp, follow_col, limit, own_pad, head_shift = starts$shift[utterance]) else if (divide) divided <- TRUE
			for (piece in set$pieces) {
				key <- as.character(piece$line)
				rows <- grid[[key]]
				if (is.null(rows)) {
					rows <- character(0)
					order_targets <- c(order_targets, piece$line)
				}
				free <- c(nchar(rows) <= piece$col - 2L, rep(TRUE, length(piece$chunks)))
				first_row <- 1L
				while (!all(free[first_row + seq_along(piece$chunks) - 1L])) first_row <- first_row + 1L
				for (chunk in seq_along(piece$chunks)) {
					row <- first_row + chunk - 1L
					if (length(rows) < row) rows <- c(rows, prefix)
					rows[row] <- paste0(rows[row], strrep(" ", piece$col - 1L - nchar(rows[row])), piece$chunks[chunk])
				}
				grid[[key]] <- rows
			}
			open_target <- last_line
			next
		}
		placed <- .plain_rect_part(text, col, right, bounded, limit, own_pad,
		                           first_words = if (forced && !is.null(parts$rect_word)) parts$rect_word[f] else 0L)
		key <- as.character(target)
		rows <- grid[[key]]
		if (is.null(rows)) {
			rows <- character(0)
			order_targets <- c(order_targets, target)
		}
		# a row is free for the part while one blank stays in front of it
		free <- c(nchar(rows) <= placed$col - 2L, rep(TRUE, length(placed$chunks)))
		first_row <- 1L
		while (!all(free[first_row + seq_along(placed$chunks) - 1L])) first_row <- first_row + 1L
		for (chunk in seq_along(placed$chunks)) {
			row <- first_row + chunk - 1L
			if (length(rows) < row) rows <- c(rows, prefix)
			rows[row] <- paste0(rows[row], strrep(" ", placed$col - 1L - nchar(rows[row])),
			                    placed$chunks[chunk])
		}
		grid[[key]] <- rows
	}
	if (length(order_targets) == 0L) return(NULL)
	order_targets <- sort(unique(order_targets))
	lines <- unlist(lapply(order_targets, function(t) grid[[as.character(t)]]), use.names = FALSE)
	targets <- unlist(lapply(order_targets, function(t) rep(t, length(grid[[as.character(t)]]))),
	                  use.names = FALSE)
	list(lines = lines, targets = targets, divided = divided)
}

# The fragment a row starts with: its times, its text and what a rectangle
# sign typed in it asks for (.rectangle_sign_asked()).
.fragment_of_row <- function(ann, i) {
	data.frame(startsec = ann$startsec[i], endsec = ann$endsec[i],
	           content = ann$content[i], sep_before = "",
	           seam_blank = FALSE,
	           rect_lines = if (is.null(ann$rect_sign_lines)) NA_integer_ else ann$rect_sign_lines[i],
	           rect_word = if (is.null(ann$rect_sign_word)) 0L else ann$rect_sign_word[i],
	           time_pad = if (is.null(ann$time_pad)) 0L else ann$time_pad[i],
	           time_blanks = if (is.null(ann$time_blanks)) "" else ann$time_blanks[i],
	           stringsAsFactors = FALSE)
}

# A rectangle sign counts for its whole utterance (user 14.12.2026): typed in
# a gloss or a translation it is noted at the utterance of the verbal row too,
# so every joined row below the utterance follows it.
.rect_sign_to_utterances <- function(ann, ref_main) {
	if (is.null(ann$fragments)) return(ann)
	for (j in which(!ann$is_main & ann$join %in% TRUE & !is.na(ref_main))) {
		parts <- ann$fragments[[j]]
		if (!is.data.frame(parts) || is.null(parts$rect_lines) || all(is.na(parts$rect_lines))) next
		utterances <- ann$fragments[[ref_main[j]]]
		if (!is.data.frame(utterances) || is.null(utterances$rect_lines)) next
		for (f in which(!is.na(parts$rect_lines))) {
			utterance <- max(c(1L, which(utterances$startsec <= parts$startsec[f] + 0.01)))
			if (is.na(utterances$rect_lines[utterance])) utterances$rect_lines[utterance] <- parts$rect_lines[f]
		}
		ann$fragments[[ref_main[j]]] <- utterances
	}
	ann
}

# Rows a sign asks for, for every utterance of a verbal row: NA without a
# sign, 0 = no rectangle.
.rect_sign_lines <- function(utterances) {
	if (is.null(utterances$rect_lines)) rep(NA_integer_, nrow(utterances)) else utterances$rect_lines
}

# A joined plain row whose profile gives it no rectangle gets one where a sign
# asks for it (user 14.12.2026: the sign works everywhere). `rect_sign_only`
# marks these rows: their utterances without a sign print as without a rectangle.
.rect_sign_rows <- function(ann, ref_main, rect_forced) {
	ann$rect_sign_only <- rep(FALSE, nrow(ann))
	if (length(rect_forced) == 0L) return(ann)
	if (is.null(ann$plain_rectangle)) ann$plain_rectangle <- rep(0L, nrow(ann))
	mains <- as.integer(unique(stringr::str_extract(rect_forced, "^[0-9]+")))
	rows <- which(!ann$is_main & ann$join %in% TRUE & ref_main %in% mains &
	              vapply(seq_len(nrow(ann)), function(j) .plain_rectangle_rows(ann, j) == 0L, logical(1)))
	ann$plain_rectangle[rows] <- RECTANGLE_SIGN_LINES
	ann$rect_sign_only[rows] <- TRUE
	ann
}

.rect_sign_only <- function(ann, i) {
	isTRUE(ann$rect_sign_only[i])
}

# "main row:utterance" of the utterances whose sign forbids the rectangle
# (`forced` FALSE) or asks for it.
.rect_sign_keys <- function(ann, forced) {
	if (is.null(ann$fragments)) return(character(0))
	unlist(lapply(which(ann$is_main %in% TRUE), function(row) {
		utterances <- ann$fragments[[row]]
		if (!is.data.frame(utterances)) return(character(0))
		lines <- .rect_sign_lines(utterances)
		hit <- which(!is.na(lines) & (lines >= 2L) == forced)
		if (length(hit) > 0L) paste(row, hit, sep = ":") else character(0)
	}), use.names = FALSE)
}

# The guard takes the rectangle from a whole turn ("main row:*"). In a turn
# with a rectangle a sign asks for, it is taken from every other utterance
# instead, so the sign holds and the rest of the turn prints as without it.
.rect_off_but_forced <- function(rect_off, rect_forced, ann) {
	rows <- unique(stringr::str_extract(rect_forced, "^[0-9]+"))
	whole <- rect_off %in% paste0(rows, ":*")
	if (!any(whole)) return(rect_off)
	single <- unlist(lapply(stringr::str_extract(rect_off[whole], "^[0-9]+"), function(row) {
		setdiff(paste(row, seq_len(nrow(ann$fragments[[as.integer(row)]])), sep = ":"), rect_forced)
	}), use.names = FALSE)
	c(rect_off[!whole], single)
}

# Column of the end of an utterance on its printed line: its last letter and
# the final signs directly behind it.
.utterance_end_col <- function(lines, utterances, utterance, line, pad, fallback) {
	found <- .line_talk_positions(lines, pad)
	last <- cumsum(vapply(.text_graphemes_talk(utterances$content)$talk, sum, integer(1)))[utterance]
	if (last < 1L || last > nrow(found) || found$line[last] != line) return(fallback)
	col <- found$col[last]
	graphemes <- helper_text_graphemes_split(lines[line])
	while (col < length(graphemes) && stringr::str_detect(graphemes[col + 1L], "^[.,;?!>:)=\\-]$")) col <- col + 1L
	col
}

# Place of one joined plain part. `bounded`: its utterance ends on the line
# where it begins, so the part is a rectangle from its column up to `right`
# (more rows than wanted where apply_plain_room() could not widen it).
# Otherwise the rule of today: it runs on to the width in its column, moved
# to the left near the right edge.
.plain_rect_part <- function(text, col, right, bounded, limit, own_pad, first_words = 0L) {
	words <- strsplit(text, " ", fixed = TRUE)[[1]]
	longest <- max(nchar(words))
	if (isTRUE(bounded) && !is.na(right)) {
		width <- max(right - col + 1L, longest)
		# a sign typed inside the text: the first row ends there
		if (first_words > 0L && first_words < length(words)) {
			head <- paste(words[seq_len(first_words)], collapse = " ")
			width <- max(width, nchar(head))
			if (col + width - 1L > limit) col <- max(own_pad + 1L, limit - width + 1L)
			return(list(col = col, chunks = c(.plain_part_chunks(head, width),
			                                  .plain_part_chunks(paste(words[-seq_len(first_words)], collapse = " "), width))))
		}
		if (col + width - 1L > limit) col <- max(own_pad + 1L, limit - width + 1L)
		return(list(col = col, chunks = .plain_part_chunks(text, width)))
	}
	room <- limit - col + 1L
	if (nchar(text) > room && room < (limit - own_pad) / 2) {
		col <- max(own_pad + 1L, limit - nchar(text) + 1L)
	}
	if (col + longest - 1L > limit) col <- max(own_pad + 1L, limit - longest + 1L)
	list(col = col, chunks = .plain_part_chunks(text, limit - col + 1L))
}

# Narrowest width at which `text` takes at most `rows` rows.
# Does the joined plain part of an utterance, set in one row, pass the first
# printed character of the next annotation of its line? (rule 6.8)
.plain_part_over <- function(text, col, edges, utterance) {
	!is.na(edges$next_utterance[utterance]) && nchar(text) > edges$right[utterance] - col + 1L
}

# The same per utterance of a verbal row, for the print: TRUE where a part
# of the layer passes the next annotation and its utterance ends on the line
# where it begins.
.plain_parts_over <- function(parts, utterances, cache_lines, starts, pad_main, limit) {
	over <- rep(FALSE, nrow(utterances))
	ends <- .fragment_text_ends(cache_lines, utterances, pad_main)
	edges <- .plain_part_edges(cache_lines, utterances, starts, pad_main, limit)
	for (f in seq_len(nrow(parts))) {
		text <- parts$content[f]
		if (is.na(text)) next
		text <- stringr::str_squish(text)
		if (!nzchar(text)) next
		utterance <- max(c(1L, which(utterances$startsec <= parts$startsec[f] + 0.01)))
		if (is.na(starts$line[utterance]) || is.na(starts$col[utterance]) ||
		    !identical(ends[utterance], starts$line[utterance])) next
		if (.plain_part_over(text, starts$col[utterance], edges, utterance)) over[utterance] <- TRUE
	}
	over
}

.plain_rect_width <- function(text, rows) {
	need <- max(nchar(strsplit(text, " ", fixed = TRUE)[[1]]))
	while (length(.plain_part_chunks(text, need)) > rows && need < nchar(text)) need <- need + 1L
	need
}

# Right edge for the joined plain part of every utterance: the column before
# the first printed character of the next utterance (its marks, "<<all>",
# a pause), when that begins on the line where the utterance begins; else
# the width, with `next_utterance` NA (user 08.12.2026: the next annotation
# is always the boundary). The head of the next utterance is matched back
# from its first text character; a blank of the head the print dropped is
# passed over.
.plain_part_edges <- function(lines, utterances, starts, pad, limit) {
	n <- nrow(utterances)
	out <- data.frame(right = rep(limit, n), next_utterance = rep(NA_integer_, n))
	blank <- c(" ", "\u00a0", KEEP_TOGETHER_CHAR)
	raw <- .fragment_text_starts(lines, utterances, pad)
	printed_lines <- .text_graphemes_talk(lines)
	heads <- .text_graphemes_talk(stringr::str_trim(utterances$content))
	for (utterance in seq_len(n)) {
		line <- starts$line[utterance]
		if (is.na(line)) next
		# an utterance of nothing but what a text indent skips (a pause, an
		# in-breath) is no boundary, as in the mockup the user approved
		# (mockup_gloss_room_v2.html, 08.12.2026)
		follow <- utterance + 1L
		while (follow <= n && is.na(starts$line[follow])) follow <- follow + 1L
		if (follow > n || !identical(starts$line[follow], line)) next
		column <- starts$col[follow]
		head <- character(0)
		if (identical(raw$line[follow], line)) {
			column <- raw$col[follow]
			head <- heads$graphemes[[follow]][seq_len(which(heads$talk[[follow]])[1] - 1L)]
		}
		graphemes <- printed_lines$graphemes[[line]]
		while (length(head) > 0L && column - 1L > pad) {
			printed <- graphemes[column - 1L]
			expected <- head[length(head)]
			if (printed_lines$talk[[line]][column - 1L] ||
			    (printed %in% blank && !expected %in% blank)) break
			if (printed %in% blank || !expected %in% blank) column <- column - 1L
			head <- head[-length(head)]
		}
		out$right[utterance] <- column - 1L
		out$next_utterance[utterance] <- follow
	}
	out
}

# Printed line of the last text character of every fragment (NA without
# one), found like the starts in .fragment_text_starts().
.fragment_text_ends <- function(lines, fragments, pad) {
	found <- .line_talk_positions(lines, pad)$line
	counts <- vapply(.text_graphemes_talk(fragments$content)$talk, sum, integer(1))
	last <- cumsum(counts)
	out <- rep(NA_integer_, nrow(fragments))
	ok <- counts > 0L & last <= length(found)
	out[ok] <- found[last[ok]]
	out
}

# Joined plain rows with rectangle rows.
.plain_rect_rows <- function(ann, ref_main) {
	which(!ann$is_main & ann$join %in% TRUE & !is.na(ref_main) &
	      vapply(seq_len(nrow(ann)), function(j) {
	      	.plain_rectangle_rows(ann, j) > 0L &&
	      		.layer_is_plain(ann$align_chars[j], ann$align_mode[j])
	      }, logical(1)))
}

# Turns where a rectangle can act: a joined plain row with rectangle rows
# under a wrapped verbal row of two or more utterances.
.plain_rect_turns <- function(ann, ref_main, text_body_width) {
	if (is.null(ann$plain_rectangle) || is.null(ann$fragments) || !is.finite(text_body_width)) return(integer(0))
	turns <- unique(ref_main[.plain_rect_rows(ann, ref_main)])
	turns[vapply(turns, function(m) {
		isTRUE(ann$wrap[m]) && is.data.frame(ann$fragments[[m]]) && nrow(ann$fragments[[m]]) >= 2L
	}, logical(1))]
}

# Layer descriptions of `turns` torn over two printed lines, as
# "main_row|layer_row|char|occurrence|text" (or "|fill") of the opening layer mark: the marks
# that open and close a description with letters or digits stand on two
# different printed lines of the same verbal row. "fill": only the fill runs
# on, the text fits behind its opening mark up to the room for "->".
.plain_rect_torn <- function(ann_base, rendered_cache, mm_matches, fold, turns, text_body_width) {
	if (length(turns) == 0L || is.null(mm_matches) || nrow(mm_matches) == 0L) return(character(0))
	matches <- mm_matches[mm_matches$main_row %in% turns & !is.na(mm_matches$layer_occurrence), , drop = FALSE]
	out <- character(0)
	for (layer_row in unique(matches$layer_row)) {
		if (identical(ann_base$align_mode[layer_row], "point")) next
		mine <- matches[matches$layer_row == layer_row, , drop = FALSE]
		layer <- .text_graphemes_talk(ann_base$content[layer_row])
		# a description runs from a mark to the next mark of its kind; the keys name kind and typed number
		layer_kinds <- .mark_kind(layer$graphemes[[1]])
		for (char in unique(.mark_kind(mine$char))) {
			at <- which(layer_kinds == char)
			for (k in seq_len(max(0L, length(at) - 1L))) {
				if (at[k + 1L] - at[k] < 2L || !any(layer$talk[[1]][(at[k] + 1L):(at[k + 1L] - 1L)])) next
				open <- mine[mine$char == layer$graphemes[[1]][at[k]] &
				             mine$layer_occurrence == .mark_number_at(layer$graphemes[[1]], at[k]), , drop = FALSE]
				close <- mine[mine$char == layer$graphemes[[1]][at[k + 1L]] &
				              mine$layer_occurrence == .mark_number_at(layer$graphemes[[1]], at[k + 1L]), , drop = FALSE]
				if (nrow(open) == 0L || nrow(close) == 0L || open$main_row[1] != close$main_row[1]) next
				row <- open$main_row[1]
				cache <- rendered_cache[[row]]
				if (is.null(cache)) next
				hit_open <- .seam_mark_hit(cache, fold, row, open$char[1], open$main_occurrence[1])
				hit_close <- .seam_mark_hit(cache, fold, row, close$char[1], close$main_occurrence[1])
				if (nrow(hit_open) == 0L || nrow(hit_close) == 0L) next
				if (hit_open$line[1] == hit_close$line[1]) next
				description <- layer$graphemes[[1]][(at[k] + 1L):(at[k + 1L] - 1L)]
				text_end <- hit_open$col[1] + as.integer(description[1] %in% c(" ", "\u00a0")) +
					length(helper_text_graphemes_split(stringr::str_squish(paste(description, collapse = ""))))
				kind <- if (is.finite(text_body_width) && text_end > text_body_width - 2L) "text" else "fill"
				out <- c(out, paste(row, layer_row, char, k, kind, sep = "|"))
			}
		}
	}
	out
}

# Utterances whose rectangle leaves a printed line of marks only below them,
# as "main_row:utterance". The rectangle kept text on a line where the rule
# of today would have begun a new line: a part that does not fit behind its
# start (its own rectangle), or a part the one before would have run into
# by more than 8 blanks (the rectangle of the one before). Taken is the last
# such place above the line of marks, over all plain rows of the turn
# (706_002 12-07b, 08.12.2026: "#no es" held on line 23 pushed "(0.4)" to
# line 24, and a star then stood alone). Lines of marks only without such a
# place stay as they are.
.plain_rect_lonely_parts <- function(ann, measured, ref_main, rect_off, text_body_width) {
	if (is.null(ann$plain_rectangle) || is.null(ann$fragments) || !is.finite(text_body_width)) return(character(0))
	rows <- .plain_rect_rows(ann, ref_main)
	blank <- c(" ", "\u00a0", KEEP_TOGETHER_CHAR)
	out <- character(0)
	for (main_row in unique(ref_main[rows])) {
		if (paste0(main_row, ":*") %in% rect_off) next
		utterances <- ann$fragments[[main_row]]
		lines <- measured[[main_row]]$lines
		if (!isTRUE(ann$wrap[main_row]) || !is.data.frame(utterances) || nrow(utterances) < 2L ||
		    length(lines) < 2L) next
		pad <- nchar(ann$prefix_cont[main_row])
		printed <- .text_graphemes_talk(lines)
		marks_only <- which(vapply(seq_along(lines), function(k) {
			body <- seq_along(printed$graphemes[[k]]) > pad
			any(!printed$graphemes[[k]][body] %in% blank) && !any(printed$talk[[k]][body])
		}, logical(1)))
		marks_only <- marks_only[marks_only > 1L]
		if (length(marks_only) == 0L) next
		ends <- .fragment_text_ends(lines, utterances, pad)
		held_line <- integer(0)
		held_utterance <- integer(0)
		for (j in rows[ref_main[rows] == main_row]) {
			parts <- ann$fragments[[j]]
			if (!is.data.frame(parts) || nrow(parts) == 0L) next
			skip <- if (!is.null(ann$indent_skip)) ann$indent_skip[j] else NA_character_
			starts <- .fragment_text_starts(lines, utterances, pad, skip)
			parts <- .plain_parts_closed(ann, j, parts, utterances, starts, ends)
			starts <- .plain_starts_shifted(starts, parts, utterances, lines)
			previous_line <- NA_integer_
			previous_end <- 0L
			previous_bounded <- NA_integer_
			for (f in seq_len(nrow(parts))) {
				text <- stringr::str_squish(parts$content[f])
				if (is.na(text) || !nzchar(text)) next
				utterance <- max(c(1L, which(utterances$startsec <= parts$startsec[f] + 0.01)))
				line <- starts$line[utterance]
				col <- starts$col[utterance]
				if (is.na(line) || is.na(col)) next
				bounded <- identical(ends[utterance], line) &&
					!paste(main_row, utterance, sep = ":") %in% rect_off
				opens_overlap <- stringr::str_detect(utterances$content[utterance], "^\\s*\\[")
				blame <- NA_integer_
				if (identical(previous_line, line) && previous_end + 1L - (col - 1L) > 8L && !opens_overlap) {
					blame <- previous_bounded
				} else if (bounded && .plain_part_wide(text, col, text_body_width, pad) &&
				           .plain_may_break(lines[line], col, pad, utterances$content[utterance], skip, utterance)) {
					blame <- utterance
				}
				if (!is.na(blame)) {
					held_line <- c(held_line, line)
					held_utterance <- c(held_utterance, blame)
				}
				previous_line <- line
				previous_end <- col + nchar(text) - 1L
				previous_bounded <- if (bounded) utterance else NA_integer_
			}
		}
		for (k in marks_only) {
			above <- held_line < k
			if (!any(above)) next
			nearest <- max(held_line[above])
			out <- c(out, paste(main_row, max(held_utterance[held_line == nearest]), sep = ":"))
		}
	}
	unique(out)
}

# Words of a part packed into lines of at most `room` characters; a word
# longer than the room stands alone.
.plain_part_chunks <- function(text, room) {
	if (!is.finite(room) || nchar(text) <= room) return(text)
	words <- strsplit(text, " ", fixed = TRUE)[[1]]
	chunks <- character(0)
	current <- ""
	for (word in words) {
		if (!nzchar(current)) {
			current <- word
		} else if (nchar(current) + 1L + nchar(word) <= room) {
			current <- paste(current, word)
		} else {
			chunks <- c(chunks, current)
			current <- word
		}
	}
	c(chunks, current)
}

# Printed line and column of the first text character of every fragment of
# a merged verbal row. The fragments are found in the rendered lines by
# counting letters and digits: marks are folded, moved inside their cluster
# and padded, blanks come and go, but no letter and no digit of the talk is
# ever added, dropped or moved. The head a text indent skips (marks, latch,
# "<<all> ", per `skip_regex`) is not the first text character.
.fragment_text_starts <- function(lines, fragments, pad, skip_regex = NA_character_) {
	out <- data.frame(line = rep(NA_integer_, nrow(fragments)),
	                  col = rep(NA_integer_, nrow(fragments)))
	found <- .line_talk_positions(lines, pad)
	if (nrow(found) == 0L) return(out)
	pieces <- .text_graphemes_talk(fragments$content)
	sizes <- lengths(pieces$graphemes)
	totals <- vapply(pieces$talk, sum, integer(1))
	in_head <- rep(0L, length(sizes))
	if (!is.na(skip_regex)) {
		skipped <- stringr::str_extract(.mark_typed_text(fragments$content), skip_regex)
		head <- vapply(skipped, function(text) length(helper_text_graphemes_split(text)), integer(1),
		               USE.NAMES = FALSE)
		in_head <- vapply(seq_along(sizes), function(f) sum(pieces$talk[[f]][seq_len(min(head[f], sizes[f]))]),
		                  integer(1))
	}
	before <- cumsum(c(0L, totals))[seq_along(totals)]
	at <- before + in_head + 1L
	ok <- sizes > 0L & totals > in_head & at <= nrow(found)
	out$line[ok] <- found$line[at[ok]]
	out$col[ok] <- found$col[at[ok]]
	out
}

# Printed line and column of every letter and digit behind the prefix.
.line_talk_positions <- function(lines, pad) {
	talk <- .text_graphemes_talk(lines)$talk
	at <- lapply(talk, function(flags) which(seq_along(flags) > pad & flags))
	data.frame(line = rep(seq_along(lines), lengths(at)),
	           col = as.integer(unlist(at, use.names = FALSE)))
}

# Graphemes of every text and which of them are letters or digits, with one
# regex call for all texts: one call per text took a quarter of the print
# time of 706_002 (measured 2026-12-08).
.text_graphemes_talk <- function(texts) {
	graphemes <- lapply(texts, helper_text_graphemes_split)
	sizes <- lengths(graphemes)
	flags <- stringr::str_detect(as.character(unlist(graphemes, use.names = FALSE)), "^[\\p{L}\\p{N}]$")
	first <- cumsum(sizes) - sizes
	list(graphemes = graphemes,
	     talk = lapply(seq_along(sizes), function(k) flags[first[k] + seq_len(sizes[k])]))
}

# The rest line of a description that begins behind the last letter of its verbal
# line, moved under the first letter of the description; NULL when no letter stands
# behind the mark or the rest does not fit.
.rest_under_description <- function(opening, rest, mark_col, verbal, pad, text_width) {
	verbal_g <- helper_text_graphemes_split(if (is.na(verbal)) "" else verbal)
	behind <- verbal_g[seq_along(verbal_g) > mark_col]
	if (any(stringr::str_detect(behind, "^[\\p{L}\\p{N}]$"))) return(NULL)
	opening_g <- helper_text_graphemes_split(opening)
	after <- which(seq_along(opening_g) > mark_col &
	               stringr::str_detect(opening_g, "^[\\p{L}\\p{N}]$"))
	if (length(after) == 0L) return(NULL)
	rest_g <- helper_text_graphemes_split(rest)
	body <- stringr::str_trim(paste(rest_g[seq_along(rest_g) > pad], collapse = ""))
	if (!nzchar(body)) return(NULL)
	if (is.finite(text_width) &&
	    after[1] - 1L + length(helper_text_graphemes_split(body)) > text_width) {
		# too long for one line under the first letter: it runs on there in further lines, never beyond
		# the right edge (206_003 gat, 71 columns; user 23.12.2026)
		room <- text_width - (after[1] - 1L)
		words <- stringr::str_split(body, " +")[[1]]
		sizes <- vapply(words, function(w) length(helper_text_graphemes_split(w)), integer(1))
		if (room < 10L || any(sizes > room)) return(NULL)
		folded <- character(0)
		current <- ""
		for (k in seq_along(words)) {
			if (!nzchar(current)) {
				current <- words[k]
			} else if (length(helper_text_graphemes_split(current)) + 1L + sizes[k] <= room) {
				current <- paste(current, words[k])
			} else {
				folded <- c(folded, current)
				current <- words[k]
			}
		}
		folded <- c(folded, current)
		return(paste0(paste(rest_g[seq_len(pad)], collapse = ""), strrep(" ", after[1] - 1L - pad), folded))
	}
	paste0(paste(rest_g[seq_len(pad)], collapse = ""),
	       strrep(" ", after[1] - 1L - pad), body)
}

# The rest line of a description whose closing mark stands on the same verbal line
# as its opening mark, moved to the right: under the first letter of the description
# and filled up to the closing mark, or, when it does not fit there, ending at the
# closing mark (user 14.12.2026). Returns the lines and where each rest went; NULL
# when no line moves.
.rest_under_start <- function(lines, positions, specs, pad, hang, stay, edge = Inf) {
	if (length(lines) < 2L) return(NULL)
	talk <- "^[\\p{L}\\p{N}]$"
	moves <- list()
	for (li in 2:length(lines)) {
		if (li %in% hang || li %in% stay) next
		up <- positions[positions$line == li - 1L, , drop = FALSE]
		here <- positions[positions$line == li, , drop = FALSE]
		# a description that runs on has no closing mark on its lines: its rest stands under its first letter,
		# or ends at the right edge when it does not fit there (user 23.12.2026, 204_004 "away and leaves->>")
		if (nrow(up) > 0L && nrow(here) == 0L && is.finite(edge) &&
		    (li == length(lines) || any(positions$line == li + 1L))) {
			open <- up[which.max(up$col), , drop = FALSE]
			up_g <- helper_text_graphemes_split(lines[li - 1L])
			rest_g <- helper_text_graphemes_split(lines[li])
			if (open$col >= length(up_g) || !stringr::str_detect(up_g[open$col + 1L], talk)) next
			body <- helper_text_graphemes_split(stringr::str_trim(paste(rest_g[seq_along(rest_g) > pad], collapse = "")))
			if (length(body) == 0L || !stringr::str_detect(body[1], talk)) next
			room <- if (body[length(body)] == ">") 0L else 2L
			start <- open$col + 1L
			if (start - 1L + length(body) + room > edge) start <- edge - room - length(body) + 1L
			if (start <= pad + 1L) next
			lines[li] <- paste(c(rest_g[seq_len(pad)], rep(" ", start - 1L - pad), body), collapse = "")
			moves[[length(moves) + 1L]] <- data.frame(li = li, start = start, open = open$col, close = start + length(body), running = TRUE)
			next
		}
		if (nrow(up) == 0L || nrow(here) == 0L) next
		open <- up[which.max(up$col), , drop = FALSE]
		close <- here[which.min(here$col), , drop = FALSE]
		spec_open <- specs[specs$char == open$char & specs$occurrence == open$occurrence, , drop = FALSE]
		spec_close <- specs[specs$char == close$char & specs$occurrence == close$occurrence, , drop = FALSE]
		if (nrow(spec_open) == 0L || nrow(spec_close) == 0L) next
		if (spec_open$source_row[1] != spec_close$source_row[1] ||
		    spec_open$target_line[1] != spec_close$target_line[1]) next
		up_g <- helper_text_graphemes_split(lines[li - 1L])
		rest_g <- helper_text_graphemes_split(lines[li])
		if (open$col >= length(up_g) || !stringr::str_detect(up_g[open$col + 1L], talk)) next
		if (close$col <= pad + 1L) next
		segment <- rest_g[(pad + 1L):(close$col - 1L)]
		fill_char <- "-"
		body <- segment
		last <- segment[length(segment)]
		if (last %in% c("-", ".", ",")) {
			fill_char <- last
			body <- segment[seq_len(max(c(0L, which(segment != last))))]
		}
		if (length(body) == 0L || !stringr::str_detect(body[1], talk)) next
		start <- open$col + 1L
		fill <- close$col - start - length(body)
		if (fill < 0L) {
			start <- close$col - length(body)
			fill <- 0L
			if (start <= pad) next
		}
		moved <- paste(c(rest_g[seq_len(pad)], rep(" ", start - 1L - pad), body,
		                 rep(fill_char, fill), rest_g[close$col:length(rest_g)]), collapse = "")
		if (identical(moved, lines[li])) next
		lines[li] <- moved
		moves[[length(moves) + 1L]] <- data.frame(li = li, start = start,
			open = open$col, close = close$col, running = FALSE)
	}
	if (length(moves) == 0L) return(NULL)
	list(lines = lines, moves = do.call(rbind, moves))
}

# The moved rests of the packed plan that stand above or below another annotation
# (user 14.12.2026: two annotations must not overlap in the two lines): a description
# follows the closing mark on the rest line, or the columns above the rest, left of
# its opening mark, hold more than blanks and the dots of the preparation. Marks
# directly in front of the opening mark open with it.
.rest_moved_overlaps <- function(plan, moves, anchor_chars) {
	talk <- "^[\\p{L}\\p{N}]$"
	overlaps <- rep(FALSE, nrow(moves))
	for (m in seq_len(nrow(moves))) {
		at <- which(plan$moved == m)
		if (length(at) != 1L || at < 2L) { overlaps[m] <- TRUE; next }
		# the rest of a running description moves only directly under its opening line (packed or not), in the same block
		if (isTRUE(moves$running[m]) && (plan$group[at - 1L] != plan$group[at] ||
		    !isTRUE(helper_text_graphemes_split(plan$line[at - 1L])[moves$open[m]] %in% anchor_chars))) { overlaps[m] <- TRUE; next }
		rest_g <- helper_text_graphemes_split(plan$line[at])
		up_g <- helper_text_graphemes_split(plan$line[at - 1L])
		if (any(stringr::str_detect(rest_g[seq_along(rest_g) > moves$close[m]], talk))) {
			overlaps[m] <- TRUE
			next
		}
		if (moves$start[m] > moves$open[m]) next
		open_from <- moves$open[m]
		while (open_from > 1L && up_g[open_from - 1L] %in% anchor_chars) open_from <- open_from - 1L
		above <- up_g[seq_along(up_g) >= moves$start[m] & seq_along(up_g) < open_from]
		overlaps[m] <- length(up_g) < moves$open[m] || any(!above %in% c(" ", "."))
	}
	overlaps
}

interleave_layer_lines <- function(result, max_span_blocks = Inf,
                                   text_width = Inf, embed_overlaps = FALSE,
                                   label_mode = "mondada",
                                   layer_order = NULL,
                                   wrap_marker = "mondada",
                                   layer_at_fragment_end = FALSE,
                                   layer_rows = "person",
                                   rest_stay = data.frame(row = integer(0), li = integer(0))) {
	result_given <- result
	rest_moves <- list()
	mm_chars <- unique(unlist(
		lapply(result$align_chars[!is.na(result$align_chars)],
		       function(x) strsplit(x, "")[[1]])))
	anchor_chars <- unique(c("[", mm_chars))
	n <- nrow(result)
	first_main <- .first_main_row(result)

	out <- list()
	emit <- function(row, lines, group) {
		if (length(lines) == 0) return(invisible(NULL))
		out[[length(out) + 1]] <<- data.frame(
			row = row, line = lines, group = group)
		invisible(NULL)
	}

	# ---- per-line homes: which main row and main line every rendered layer
	# line belongs to. A description that opens in one turn and closes in
	# the next distributes its lines over BOTH turns - the closing line
	# moves to the block whose verbal line carries its symbol (user
	# comments K7/K8/K9, 2026-08-16). ----
	homes <- vector("list", n)
	for (r in seq_len(n)) {
		if (isTRUE(result$is_main[r])) next
		lines_r <- result$rendered_lines[[r]]
		if (length(lines_r) == 0) next
		specs <- result$anchor_specs[[r]]
		if (is.null(specs) || nrow(specs) == 0) next
		specs <- specs[!is.na(specs$target_col) & !is.na(specs$target_line) &
		               !is.na(specs$source_row), , drop = FALSE]
		if (nrow(specs) == 0) next
		positions <- extract_anchor_positions(lines_r, anchor_chars)
		rest <- .rest_under_start(lines_r, positions, specs, nchar(result$prefix_cont[r]),
			if (!is.null(result$hang_lines)) result$hang_lines[[r]] else integer(0),
			rest_stay$li[rest_stay$row == r], text_width)
		if (!is.null(rest)) {
			lines_r <- rest$lines
			result$rendered_lines[[r]] <- lines_r
			positions <- extract_anchor_positions(lines_r, anchor_chars)
			rest_moves[[length(rest_moves) + 1L]] <- cbind(row = r, rest$moves,
				text = lines_r[rest$moves$li])
		}
		source <- rep(NA_integer_, length(lines_r))
		main_line <- rep(NA_integer_, length(lines_r))
		anchor_col <- rep(NA_integer_, length(lines_r))
		for (sp in seq_len(nrow(specs))) {
			hit <- positions[positions$char == specs$char[sp] &
			                 positions$occurrence == specs$occurrence[sp], , drop = FALSE]
			if (nrow(hit) == 0) next
			li <- hit$line[1]
			if (is.na(anchor_col[li]) || hit$col[1] < anchor_col[li]) {
				source[li] <- specs$source_row[sp]
				main_line[li] <- specs$target_line[sp]
				anchor_col[li] <- hit$col[1]
			}
		}
		if (all(is.na(source))) next
		lead <- if (!is.null(result$lead_lines)) result$lead_lines[[r]] else integer(0)
		first_known <- which(!is.na(source))[1]
		if (first_known > 1) {
			preceding <- seq_len(first_known - 1L)
			source[preceding] <- source[first_known]
			main_line[preceding] <- ifelse(preceding %in% lead, 0L,
			                               main_line[first_known])
			# the line above of a row that leads the transcript stands under
			# the first verbal line (decision E6, 2026-12-06)
			if (isTRUE(result$lead_first[r]) && !is.na(first_main)) {
				source[preceding[preceding %in% lead]] <- first_main
				main_line[preceding[preceding %in% lead]] <- 1L
			}
		}
		# A continuation line without an anchor of its own belongs to the
		# NEXT verbal line: the description keeps running while the talk
		# moves on (user rule 2026-08-14). When the description CLOSES in
		# a different block, the continuation joins that closing block
		# instead - the reader finds the rest where it ends (user comment
		# K4, 2026-08-17).
		hang <- if (!is.null(result$hang_lines)) result$hang_lines[[r]] else integer(0)
		li <- 0L
		while (li < length(source)) {
			li <- li + 1L
			if (!is.na(source[li])) next
			# the rest of a description in front of a mark at the start of a
			# line stays in the block above (decision A, 09.12.2026)
			if (li %in% hang && li > 1L) {
				source[li] <- source[li - 1L]
				main_line[li] <- main_line[li - 1L]
				next
			}
			next_anchor <- which(!is.na(source) & seq_along(source) > li)
			next_anchor <- if (length(next_anchor)) next_anchor[1] else NA_integer_
			# a description that begins behind the talk of its verbal line and
			# closes in another turn keeps a one-line rest in its own block,
			# under its first letter, as rule A does (203_047, user 09.12.2026)
			if (!is.na(next_anchor) && next_anchor == li + 1L && li > 1L &&
			    !is.na(anchor_col[li - 1L]) &&
			    source[next_anchor] != source[li - 1L]) {
				hung <- .rest_under_description(lines_r[li - 1L], lines_r[li],
					anchor_col[li - 1L],
					result$rendered_lines[[source[li - 1L]]][main_line[li - 1L]],
					nchar(result$prefix_cont[r]), text_width)
				if (!is.null(hung)) {
					result$rendered_lines[[r]][li] <- hung[1]
					more <- length(hung) - 1L
					if (more > 0L) {
						# further lines of the folded rest: every later line of the row moves down
						result$rendered_lines[[r]] <- append(result$rendered_lines[[r]], hung[-1], after = li)
						lines_r <- append(lines_r, hung[-1], after = li)
						source <- append(source, rep(source[li - 1L], more), after = li)
						main_line <- append(main_line, rep(main_line[li - 1L], more), after = li)
						anchor_col <- append(anchor_col, rep(NA_integer_, more), after = li)
						hang <- ifelse(hang > li, hang + more, hang)
						if (!is.null(result$hang_lines)) result$hang_lines[[r]] <- hang
						if (!is.null(result$lead_lines)) {
							result$lead_lines[[r]] <- ifelse(result$lead_lines[[r]] > li, result$lead_lines[[r]] + more, result$lead_lines[[r]])
						}
					}
					source[li] <- source[li - 1L]
					main_line[li] <- main_line[li - 1L]
					next
				}
			}
			# The middle lines of a description RECTANGLE (open and close
			# on the same main line) stay in that block as well
			# (user rule 2026-08-17).
			if (!is.na(next_anchor) &&
			    (source[next_anchor] != source[li - 1L] ||
			     main_line[next_anchor] == main_line[li - 1L])) {
				source[li] <- source[next_anchor]
				main_line[li] <- main_line[next_anchor]
			} else {
				source[li] <- source[li - 1L]
				main_line[li] <- main_line[li - 1L] + 1L
			}
		}
		homes[[r]] <- data.frame(line = seq_along(lines_r),
		                         source = source, main_line = main_line)
	}

	# ---- segments: loose rows and (main + following layer rows) groups ----
	segments <- list()
	i <- 1L
	while (i <= n) {
		if (!isTRUE(result$is_main[i])) {
			segments[[length(segments) + 1]] <- list(kind = "loose", row = i)
			i <- i + 1L
			next
		}
		group_rows <- integer(0)
		j <- i + 1L
		while (j <= n && !isTRUE(result$is_main[j])) {
			group_rows <- c(group_rows, j)
			j <- j + 1L
		}
		segments[[length(segments) + 1]] <- list(kind = "group", main = i,
		                                         rows = group_rows)
		i <- j
	}
	# A row that leads the transcript and has no mark in a verbal line
	# belongs to the first verbal block as well, not in front of it.
	if (!is.null(result$lead_first) && !is.na(first_main)) {
		block <- which(vapply(segments, function(seg) {
			identical(seg$kind, "group") && isTRUE(seg$main == first_main)
		}, logical(1)))
		leading <- which(vapply(segments, function(seg) {
			identical(seg$kind, "loose") && isTRUE(result$lead_first[seg$row])
		}, logical(1)))
		if (length(block) == 1L && length(leading) > 0L) {
			segments[[block]]$rows <- c(
				vapply(segments[leading], function(seg) seg$row, integer(1)),
				segments[[block]]$rows)
			segments <- segments[-leading]
		}
	}
	# ---- plain text layers (translation, gloss) of a MERGED turn belong to
	# the turn of their own speaker that holds them in time - row order alone
	# puts them under another speaker's block as soon as that speaker starts
	# in between ----
	plain_row <- vapply(seq_len(n), function(r) {
		!isTRUE(result$is_main[r]) && is.null(homes[[r]]) &&
			.layer_is_plain(result$align_chars[r], result$align_mode[r])
	}, logical(1))
	if (isTRUE(layer_at_fragment_end) && any(plain_row)) {
		main_rows <- which(result$is_main %in% TRUE)
		base_of <- function(r) tolower(sub("#.*$", "", result$tierName[r]))
		segment_of_main <- vapply(segments, function(seg) {
			if (identical(seg$kind, "group")) seg$main else NA_integer_
		}, integer(1))
		moved_loose <- logical(length(segments))
		for (s in seq_along(segments)) {
			seg <- segments[[s]]
			rows_s <- if (identical(seg$kind, "group")) seg$rows else seg$row
			for (r in rows_s[plain_row[rows_s]]) {
				mid <- (result$startsec[r] + result$endsec[r]) / 2
				owner <- main_rows[vapply(main_rows, base_of, "") == base_of(r) &
				                   result$startsec[main_rows] - 0.01 <= mid &
				                   result$endsec[main_rows] + 0.01 >= mid]
				if (length(owner) != 1) next
				current <- if (identical(seg$kind, "group")) seg$main else NA_integer_
				if (identical(owner, current)) next
				target <- which(segment_of_main == owner)
				segments[[target]]$rows <- c(segments[[target]]$rows, r)
				if (identical(seg$kind, "group")) {
					segments[[s]]$rows <- setdiff(segments[[s]]$rows, r)
				} else {
					moved_loose[s] <- TRUE
				}
			}
		}
		segments <- segments[!moved_loose]
	}
	adjacency_main <- rep(NA_integer_, n)
	for (s in seq_along(segments)) {
		seg <- segments[[s]]
		if (identical(seg$kind, "group") && length(seg$rows) > 0) {
			adjacency_main[seg$rows] <- seg$main
		}
	}

	# rows a main block has to consider: homed lines plus adjacency
	# fallback rows without any usable anchor
	homed_by_main <- list()
	for (r in seq_len(n)) {
		if (is.null(homes[[r]])) next
		for (m in unique(homes[[r]]$source[!is.na(homes[[r]]$source)])) {
			key <- as.character(m)
			homed_by_main[[key]] <- c(homed_by_main[[key]], r)
		}
	}
	no_home <- vapply(homes, is.null, logical(1))
	rows_for_main <- function(m) {
		homed <- homed_by_main[[as.character(m)]]
		if (is.null(homed)) homed <- integer(0)
		fallback <- which(adjacency_main == m & no_home)
		unique(c(homed, fallback))
	}

	# ---- overlap followers (score mode): a main row whose fragment starts
	# with "[" paired into an EARLIER main row is printed directly below the
	# parent line that carries its partner bracket (user comment 206_003
	# K1, 2026-08-15). ----
	child_parent <- integer(0)
	child_occurrence <- integer(0)
	pairs <- attr(result, "bracket_pairs")
	if (isTRUE(embed_overlaps) && !is.null(pairs) && nrow(pairs) > 0) {
		# A follower stands under the row with the partner of its FIRST bracket (its later
		# brackets may pair with other rows). Exception: a follower that has followers of its
		# own is not put between the printed lines of a parent - its whole chain would stand
		# there and push the rest of the parent's annotation far down. Such a follower keeps
		# the parent of the first pair in table order.
		parent_of <- function(order_p) {
			parent <- integer(0)
			occurrence <- integer(0)
			for (p in order_p) {
				ci <- pairs$j_row[p]
				pa <- pairs$i_row[p]
				if (ci == pa || pa > ci) next
				if (!isTRUE(result$is_main[ci]) || !isTRUE(result$is_main[pa])) next
				key <- as.character(ci)
				if (key %in% names(parent)) next
				parent[key] <- pa
				occurrence[key] <- pairs$i_occurrence[p]
			}
			list(parent = parent, occurrence = occurrence)
		}
		by_table <- parent_of(seq_len(nrow(pairs)))
		by_first <- parent_of(order(pairs$j_row, pairs$j_occurrence))
		for (key in names(by_table$parent)) {
			one_line <- length(result$rendered_lines[[by_first$parent[[key]]]]) == 1L
			from <- if (one_line || !(as.integer(key) %in% by_first$parent)) by_first else by_table
			child_parent[key] <- from$parent[[key]]
			child_occurrence[key] <- from$occurrence[[key]]
		}
	}
	seg_children <- list()
	is_child <- logical(length(segments))
	for (s in seq_along(segments)) {
		seg <- segments[[s]]
		if (!identical(seg$kind, "group")) next
		key <- as.character(seg$main)
		if (!(key %in% names(child_parent))) next
		pa_key <- as.character(child_parent[[key]])
		seg_children[[pa_key]] <- c(seg_children[[pa_key]], s)
		is_child[s] <- TRUE
	}

	order_block_rows <- function(rows, main_row) {
		.block_row_order(result, rows, tolower(sub("#.*$", "", result$tierName[main_row])),
		                 layer_order, layer_rows)
	}

	# `only`: the printed lines of the row to put out now (a follower whose
	# lines answer brackets on different lines of its parent)
	resumed <- list()
	# A follower stands between the printed lines of its parent row, and its own followers come with it. One of them
	# can be a later annotation of the parent's tier: it then stood in front of the rest of the parent row - talk of a
	# tier out of its order in time (208_005: 'preGUNta. ]' of 3305 s under '... esCUchen.' of 3308 s). Such a row is
	# held (`hold`: the tier of the parent that still has lines to come) and set behind the last line of the parent.
	held <- list()
	# The same order for a row that is no part of the chain: (a) a row of its own (no follower: it has no bracket, or
	# its bracket has no partner) that begins inside the turn of another speaker stood behind the whole chain of that
	# turn (cespla066_012: "['hm.]" of 2760 s behind "[((risas))]" of 2765 s) - it is set in front of the first row of
	# its tier in the chain that begins later; (b) of two followers under one line the one whose chain holds a later
	# row of the other's tier comes second (1803_001).
	chain_of <- function(main_row) {
		found <- integer(0)
		todo <- main_row
		while (length(todo) > 0L) {
			kids <- vapply(segments[seg_children[[as.character(todo[1])]]], function(seg) seg$main, integer(1))
			kids <- setdiff(kids, c(found, main_row))
			found <- c(found, kids)
			todo <- c(todo[-1], kids)
		}
		found
	}
	later_of_tier <- function(chain, row) chain[result$tierName[chain] == result$tierName[row] & result$startsec[chain] > result$startsec[row] + 0.001]
	early_before <- list()
	is_early <- logical(length(segments))
	top <- which(!is_child & vapply(segments, function(seg) identical(seg$kind, "group"), logical(1)))
	# A single line of another speaker without a partner bracket that begins inside a turn of several printed lines
	# stands at the first line break of the turn after its beginning (user 30.12.2026; nccsp08_018: '((risa)) ((risa))'
	# of 2598 s stood 20 s late, between a bracket and its partner). `loose_at`: the rows to set behind line k of a row.
	# A row of several lines or with followers is no single line and keeps its place behind the turn. The times known
	# inside a turn are the beginnings of its annotations: the line stands behind the printed line in which the first
	# annotation begins that begins with it or later; inside a single annotation no time is known, and an annotation
	# is not torn around another speaker on a guess.
	line_at <- function(time, row) {
		cache <- vector("list", nrow(result))
		cache[[row]] <- list(lines = result$rendered_lines[[row]])
		place <- tryCatch(.main_place_at_time(result, cache, time, row), error = function(e) NULL)
		if (is.null(place) || !isTRUE(place$row == row)) return(NULL)
		graphemes <- helper_text_graphemes_split(result$rendered_lines[[row]][place$line])
		talk <- which(seq_along(graphemes) > nchar(result$prefix_cont[row]) & stringr::str_detect(graphemes, "^[\\p{L}\\p{N}]$"))
		list(line = as.integer(place$line), first = length(talk) > 0L && isTRUE(place$col <= talk[1]))
	}
	# whether printed line `line` of a row begins with the beginning of one of its annotations
	next_begins <- function(row, line) {
		fragments <- .row_fragments(result, row)
		if (!is.data.frame(fragments) || nrow(fragments) < 2L) return(FALSE)
		for (start in fragments$startsec[-1]) {
			place <- line_at(start, row)
			if (!is.null(place) && place$line == line && place$first) return(TRUE)
		}
		FALSE
	}
	loose_at <- list()
	if (isTRUE(embed_overlaps)) for (s in top) {
		parent <- segments[[s]]$main
		n_parent <- length(result$rendered_lines[[parent]])
		if (n_parent < 2L || !isTRUE(result$show[parent])) next
		fragments <- .row_fragments(result, parent)
		if (!is.data.frame(fragments) || nrow(fragments) < 2L) next
		for (s2 in top[top > s]) {
			row <- segments[[s2]]$main
			if (is_early[s2] || length(seg_children[[as.character(row)]]) > 0L || !isTRUE(result$show[row])) next
			if (identical(as.character(result$tierName[row]), as.character(result$tierName[parent])) || isTRUE(result$pause_only[row])) next
			if (length(result$rendered_lines[[row]]) != 1L) next
			if (result$startsec[row] < result$startsec[parent] - 0.001 || result$startsec[row] >= result$endsec[parent] - 0.001) next
			later <- which(fragments$startsec >= result$startsec[row] - 0.001)
			if (length(later) == 0L) next
			# in front of the first printed line that begins an annotation of the turn which begins with the row or later.
			# Never inside an annotation (user 30.12.2026: 'Yam: ((laughs))' stood between the two lines of one annotation of
			# Gra, 1205_003; not to tear an annotation comes before the time of the line): without such a line the row
			# stands behind the turn.
			at <- NA_integer_
			for (one in later) {
				place <- line_at(fragments$startsec[one], parent)
				if (!is.null(place) && place$first && place$line >= 2L) {
					at <- place$line - 1L
					break
				}
			}
			if (is.na(at) || at >= n_parent) next
			loose_at[[paste(parent, at)]] <- c(loose_at[[paste(parent, at)]], s2)
			is_early[s2] <- TRUE
		}
	}
	emit_loose <- function(main_row, k, before, kids) {
		key <- paste(main_row, k)
		for (s2 in loose_at[[key]]) {
			# never between a bracket and its partner: behind the followers of the line; in front of the line where
			# their chain holds later talk of its own tier
			chains <- unlist(lapply(kids, function(kid) c(kid, chain_of(kid))))
			late <- length(later_of_tier(chains, segments[[s2]]$main)) > 0L
			if (late != before) next
			loose_at[[key]] <<- setdiff(loose_at[[key]], s2)
			emit_group(segments[[s2]]$main, segments[[s2]]$rows, segments[[s2]]$main)
		}
	}
	# The rest of a row whose follower brings a later row of the row's own tier: the rest is earlier than that row and
	# stood behind the whole follower, the later row behind the rest - away from its partner bracket (208_005 l.322-324).
	# One line of rest is set inside the follower, in front of the line with the bracket of the later row: the lines
	# stand in the order of their time and the later row under its partner. `inject`: by follower, what to set in front
	# of which of its lines; `skip_lines`: the lines of a row set that way.
	inject <- list()
	# (the row whose rest is being set inside its follower: this one call prints the line the row itself skips)
	injecting <- 0L
	skip_lines <- list()
	for (s in top) {
		chain <- chain_of(segments[[s]]$main)
		if (length(chain) == 0L) next
		for (s2 in top[top > s]) {
			row <- segments[[s2]]$main
			if (is_early[s2] || length(seg_children[[as.character(row)]]) > 0L) next
			later <- later_of_tier(chain, row)
			if (length(later) == 0L) next
			key <- as.character(later[which.min(result$startsec[later])])
			early_before[[key]] <- c(early_before[[key]], s2)
			is_early[s2] <- TRUE
		}
	}
	emit_early <- function(child_main, now) {
		if (!(1L %in% now)) return(invisible(NULL))
		for (s2 in early_before[[as.character(child_main)]]) emit_group(segments[[s2]]$main, segments[[s2]]$rows, segments[[s2]]$main)
		early_before[[as.character(child_main)]] <<- NULL
	}
	emit_group <- function(main_row, group_rows, out_group, only = NULL, hold = NULL) {
		main_lines <- result$rendered_lines[[main_row]]
		n_main <- length(main_lines)
		block_rows <- order_block_rows(union(group_rows, rows_for_main(main_row)),
		                               main_row)
		block_rows <- block_rows[!result$is_main[block_rows]]
		assignments <- lapply(block_rows, function(r) {
			if (!is.null(homes[[r]])) {
				h <- homes[[r]]
				assignment <- rep(NA_integer_, length(result$rendered_lines[[r]]))
				sel <- h$source == main_row
				assignment[h$line[sel]] <- pmin(pmax(h$main_line[sel], 0L), n_main)
				# Lines without an own anchor (middle lines of a wrapped
				# description rectangle) stay with the block of the
				# previous anchored line - but only BETWEEN this source's
				# first and last anchored line, and never a line that is
				# anchored to another source (user rule 2026-08-17).
				own_lines <- h$line[sel]
				foreign_lines <- h$line[!sel]
				if (length(own_lines) > 0 && anyNA(assignment)) {
					filled <- NA_integer_
					for (line_index in min(own_lines):max(own_lines)) {
						if (!is.na(assignment[line_index])) {
							filled <- assignment[line_index]
						} else if (!(line_index %in% foreign_lines)) {
							assignment[line_index] <- filled
						}
					}
				}
				return(assignment)
			}
			# no usable anchors anywhere: whole row under this block.
			# Unanchored picture rows go BELOW the complete annotation,
			# never between its wrapped lines (user decision Variante B,
			# 2026-08-17).
			lines_r <- result$rendered_lines[[r]]
			has_align <- !is.na(result$align_chars[r]) &&
				nchar(result$align_chars[r]) > 0
			if (identical(result$align_mode[r], "point")) {
				rep(n_main, length(lines_r))
			} else if (isTRUE(layer_at_fragment_end) && plain_row[r]) {
				targets <- if (is.null(result$plain_line_targets)) NULL else result$plain_line_targets[[r]]
				if (length(targets) == length(lines_r)) pmin(as.integer(targets), n_main)
				else rep(.layout_fragment_end_line(result, main_row, result$endsec[r]), length(lines_r))
			} else {
				rep(if (has_align) 1L else n_main, length(lines_r))
			}
		})
		# Mondada (example 7): a description running over many lines is cut
		# short with an arrow naming the line where it continues; lines
		# carrying nothing but fill are dropped. The line NUMBER is not
		# known yet (numbering runs on the interleaved plan), so a
		# placeholder names the target main row and line; it is resolved by
		# apply_mondada_line_numbers().
		if (is.finite(max_span_blocks) && max_span_blocks > 0) {
			for (g in seq_along(block_rows)) {
				row <- block_rows[g]
				if (identical(result$align_mode[row], "point")) next
				span <- assignments[[g]]
				if (length(span) < 3) next
				lines_row <- result$rendered_lines[[row]]
				pad <- nchar(result$prefix_cont[row])
				fill_only <- vapply(lines_row, function(line) {
					if (is.na(line)) return(FALSE)
					body <- substr(line, pad + 1L, nchar(line))
					body <- stringr::str_trim(body)
					# a line that holds a mark ends or starts a description there
					# and is no fill ("--------+.........+", 706_002, 08.12.2026)
					nzchar(body) && !stringr::str_detect(body, "[\\p{L}\\p{N}\\ue000]") &&
						!any(helper_text_graphemes_split(body) %in% anchor_chars)
				}, logical(1), USE.NAMES = FALSE)
				in_block <- !is.na(span)
				runs <- rle(fill_only & in_block)
				stop_index <- cumsum(runs$lengths)
				start_index <- stop_index - runs$lengths + 1L
				for (rr in which(runs$values)) {
					from <- start_index[rr]
					to <- stop_index[rr]
					if (from < 2L || to >= length(span)) next
					if (is.na(span[from - 1L]) || is.na(span[to + 1L])) next
					# Dropping the run is only allowed when the line after
					# it RESUMES the same description (it starts with fill
					# the resume arrow can replace). Otherwise the run may
					# carry a closing symbol of its own and must stay
					# (user comment 320_001 K0, 2026-08-17).
					resume_body <- substr(lines_row[to + 1L], pad + 1L,
					                      nchar(lines_row[to + 1L]))
					if (!stringr::str_detect(resume_body, "^[-=.,]{2}")) next
					distance <- span[to + 1L] - span[from - 1L]
					target <- if (distance >= max_span_blocks) {
						sprintf("@%d.%d@", main_row, span[to + 1L])
					} else {
						NA_character_
					}
					lines_row[from - 1L] <- .with_span_reference(
						lines_row[from - 1L], target, pad, pad + text_width)
					lines_row[to + 1L] <- .with_span_resume(
						lines_row[to + 1L], pad)
					span[from:to] <- NA_integer_
				}
				result$rendered_lines[[row]] <- lines_row
				assignments[[g]] <- span
			}
		}
		# A continuation line followed by the pure-fill closing line of
		# its description (same block) merges into ONE line: the fill
		# runs from the end of the text to the closing symbol ("holds
		# it------|", user comment K4, 2026-08-17). A remaining fill line
		# that starts with spaces gets its leading gap filled as well
		# (user comment 206_010 K0, 2026-08-17).
		for (g in seq_along(block_rows)) {
			row <- block_rows[g]
			asg <- assignments[[g]]
			lines_row <- result$rendered_lines[[row]]
			pad <- nchar(result$prefix_cont[row])
			changed_row <- FALSE
			for (li in seq_along(asg)) {
				if (li >= length(asg)) next
				if (is.na(asg[li]) || is.na(asg[li + 1L])) next
				if (asg[li] != asg[li + 1L]) next
				body_next <- substr(lines_row[li + 1L], pad + 1L,
				                    nchar(lines_row[li + 1L]))
				fill_match <- stringr::str_match(body_next,
					"^([ ]*)([-=]{2,})([^\\p{L}\\p{N}]?)$")
				if (is.na(fill_match[1, 1])) next
				text_line <- sub("->$", "", lines_row[li])
				text_line <- sub("[ ]+$", "", text_line)
				close_col <- nchar(lines_row[li + 1L])
				# str_match: column 1 is the FULL match, groups start at 2
				if (nchar(text_line) >= pad + nchar(fill_match[1, 2]) +
				    1L && nchar(text_line) < close_col) {
					fill_char <- substr(fill_match[1, 3], 1, 1)
					symbol <- fill_match[1, 4]
					merged <- paste0(text_line,
						strrep(fill_char, close_col - nchar(text_line) -
						       nchar(symbol)), symbol)
					lines_row[li] <- merged
					lines_row[li + 1L] <- NA_character_
					asg[li + 1L] <- NA_integer_
					changed_row <- TRUE
				}
			}
			# Rectangle fill (user mock-up 2026-08-17): the middle lines
			# of a description broken inside ONE block run out in fill
			# characters to the closing column, so the block reads as one
			# body of text ending at its symbol.
			run_start_i <- NA_integer_
			for (li in seq_len(length(asg) + 1L)) {
				same_run <- li <= length(asg) && !is.na(asg[li]) &&
					!is.na(lines_row[li]) &&
					(is.na(run_start_i) || asg[li] == asg[run_start_i])
				if (same_run) {
					if (is.na(run_start_i)) run_start_i <- li
					next
				}
				if (!is.na(run_start_i) && li - run_start_i >= 3L) {
					last_i <- li - 1L
					tail_match <- stringr::str_match(lines_row[last_i],
						"([-=.,])\\1*([^\\p{L}\\p{N} ])$")
					if (!is.na(tail_match[1, 1])) {
						fill_char <- tail_match[1, 2]
						close_col <- nchar(lines_row[last_i])
						for (mid in (run_start_i + 1L):(last_i - 1L)) {
							body_end <- nchar(lines_row[mid])
							if (body_end >= close_col) next
							if (!stringr::str_detect(lines_row[mid],
							                         "[\\p{L}\\p{N}\\ue000]$")) next
							lines_row[mid] <- paste0(lines_row[mid],
								strrep(fill_char, close_col - body_end))
							changed_row <- TRUE
						}
					}
				}
				run_start_i <- if (li <= length(asg) && !is.na(asg[li]) &&
				                   !is.na(lines_row[li])) li else NA_integer_
			}
			# leading gap of pure fill continuation lines
			for (li in seq_along(asg)) {
				if (li == 1L || is.na(asg[li]) || is.na(lines_row[li])) next
				body <- substr(lines_row[li], pad + 1L, nchar(lines_row[li]))
				gap_match <- stringr::str_match(body,
					"^([ ]+)([-=]{2,})")
				if (is.na(gap_match[1, 1])) next
				fill_char <- substr(gap_match[1, 3], 1, 1)
				lines_row[li] <- paste0(
					substr(lines_row[li], 1, pad),
					strrep(fill_char, nchar(gap_match[1, 2])),
					substr(lines_row[li], pad + nchar(gap_match[1, 2]) + 1L,
					       nchar(lines_row[li])))
				changed_row <- TRUE
			}
			if (changed_row) {
				keep_lines <- !is.na(lines_row)
				result$rendered_lines[[row]] <- lines_row
				assignments[[g]] <- asg
			}
		}
		# Mondada strict: a description wrapping WITHIN one block just
		# breaks - no arrow. "->" stays only when the description resumes
		# in a LATER block, where the reader has to search for it
		# (user comment K2, 2026-08-17; wrap_marker = "arrow" keeps the
		# old behaviour).
		if (identical(wrap_marker, "mondada")) {
			for (g in seq_along(block_rows)) {
				row <- block_rows[g]
				asg <- assignments[[g]]
				if (length(asg) < 2) next
				lines_row <- result$rendered_lines[[row]]
				for (li in seq_len(length(asg) - 1L)) {
					if (is.na(lines_row[li])) next
					if (is.na(asg[li]) || is.na(asg[li + 1L])) next
					if (asg[li] != asg[li + 1L]) next
					if (stringr::str_detect(lines_row[li], ">>$")) next
					lines_row[li] <- sub("->$", "", lines_row[li])
					# the next action of the tier begins the row below with the mark the two share: a shared boundary at
					# a break stands on both sides ('|.....|' above '|points ...|', 205_016, user 25.12.2026)
					below <- stringr::str_trim(lines_row[li + 1L]); mark <- stringr::str_sub(below, 1L, 1L)
					if (!is.na(mark) && !is.na(result$align_chars[row]) && stringr::str_detect(result$align_chars[row], stringr::fixed(mark)) &&
					    stringr::str_detect(below, "^.[\\p{L}\\p{N}]") && !stringr::str_detect(lines_row[li], "->$") &&
					    !identical(stringr::str_sub(lines_row[li], -1L, -1L), mark) &&
					    stringr::str_detect(lines_row[li], "[.,]$")) {
						# the mark stands in the column of its verbal mark: where the fill already reaches that column, the last
						# fill sign gives way (205_016: 'tro.|' and '.....' ended in one column)
						at <- nchar(lines_row[li]); above <- if (asg[li] >= 1L && asg[li] <= length(main_lines)) main_lines[asg[li]] else ""
						lines_row[li] <- if (identical(stringr::str_sub(above, at, at), mark)) {
							paste0(stringr::str_sub(lines_row[li], 1L, at - 1L), mark)
						} else {
							paste0(lines_row[li], mark)
						}
					}
				}
				result$rendered_lines[[row]] <- lines_row
			}
		}
		child_segs <- seg_children[[as.character(main_row)]]
		child_line <- list()
		if (length(child_segs) > 0) {
			positions <- extract_anchor_positions(main_lines, "[")
			line_of <- function(found, occ) {
				hit <- found[found$char == "[" & found$occurrence == occ, , drop = FALSE]
				if (nrow(hit) > 0) hit$line[1] else NA_integer_
			}
			# Every printed line of a follower stands below the line of the parent
			# that carries the partner of its bracket (user 15.12.2026, B1:
			# "[CLA:]ro." stood above the line with "[JER;]" in 208_005); a line
			# without a bracket of its own stays with the line before it.
			child_line <- lapply(child_segs, function(s) {
				child <- segments[[s]]$main
				first <- line_of(positions, child_occurrence[[as.character(child)]])
				if (is.na(first)) first <- n_main
				at <- rep(NA_integer_, length(result$rendered_lines[[child]]))
				if (length(at) == 0L) return(at)
				own <- extract_anchor_positions(result$rendered_lines[[child]], "[")
				for (p in which(pairs$j_row == child & pairs$i_row == main_row)) {
					line <- line_of(own, pairs$j_occurrence[p])
					parent_line <- line_of(positions, pairs$i_occurrence[p])
					if (!is.na(line) && !is.na(parent_line) && is.na(at[line])) at[line] <- parent_line
				}
				if (is.na(at[1])) at[1] <- first
				for (line in seq_along(at)[-1]) if (is.na(at[line])) at[line] <- at[line - 1L]
				cummax(at)
			})
		}
		# the followers under line k, in their order; one whose chain holds a later row of the tier of another comes behind it
		child_order <- function(k) {
			at <- which(vapply(child_line, function(lines) any(lines == k), logical(1)))
			if (length(at) < 2L) return(at)
			mains <- vapply(segments[child_segs[at]], function(seg) seg$main, integer(1))
			for (i in seq_along(at)[-1]) {
				j <- i
				while (j > 1L && length(later_of_tier(chain_of(mains[j - 1L]), mains[j])) > 0L) {
					at[c(j - 1L, j)] <- at[c(j, j - 1L)]
					mains[c(j - 1L, j)] <- mains[c(j, j - 1L)]
					j <- j - 1L
				}
			}
			at
		}
		point_buffer <- list()
		flush_points <- function() {
			if (length(point_buffer) == 0) return(invisible(NULL))
			anchored_entries <- Filter(function(b) isTRUE(b$anchored),
			                           point_buffer)
			loose_entries <- Filter(function(b) !isTRUE(b$anchored),
			                        point_buffer)
			if (length(anchored_entries) > 0) {
				# one row per image tier where two tiers meet at a mark
				# (203_047: "15#" was two tiers overlaid in one row)
				anchored_entries <- anchored_entries[order(vapply(anchored_entries,
					function(b) enc2utf8(as.character(result$tierName[b$row])),
					character(1)), method = "radix")]
				first_row <- anchored_entries[[1]]$row
				pad <- nchar(result$prefix_cont[first_row])
				merged <- .merge_point_lines(
					vapply(anchored_entries, function(b) b$line,
					       character(1)), pad,
					timed = vapply(anchored_entries, function(b) isTRUE(b$timed),
					               logical(1)),
					limit = pad + text_width, edge = text_width)
				for (ml in merged) {
					emit(first_row,
					     .with_row_label(ml, result$prefix_first[first_row],
					                     result$prefix_cont[first_row]),
					     out_group)
				}
			}
			if (length(loose_entries) > 0) {
				# Pictures without a "#" anchor in the verbal line share
				# ONE row in temporal order - their columns carry no
				# alignment anyway (user comment 207_024 K2, 2026-08-17).
				first_row <- loose_entries[[1]]$row
				pad <- nchar(result$prefix_cont[first_row])
				joined <- paste(vapply(loose_entries, function(b) {
					stringr::str_trim(substr(b$line, pad + 1L,
					                         nchar(b$line)))
				}, character(1)), collapse = " ")
				emit(first_row,
				     .with_row_label(paste0(strrep(" ", pad), joined),
				                     result$prefix_first[first_row],
				                     result$prefix_cont[first_row]),
				     out_group)
			}
			point_buffer <<- list()
		}
		emit_layer_lines <- function(row, selected, talk_above = TRUE) {
			lines_row <- result$rendered_lines[[row]][selected]
			# Mondada (Conventions for multimodal transcription, examples
			# 10, 12, 19): the label is DROPPED when the actor is the
			# speaker of the verbal line above. label_mode = "always"
			# keeps it on every layer line instead.
			# A printed line of pauses only names no speaker, so nobody
			# "is the speaker" there: every layer line below it keeps its
			# label (user rule 2026-12-01).
			actor <- tolower(sub("#.*$", "", result$tierName[row]))
			speaker <- tolower(sub("#.*$", "", result$tierName[main_row]))
			needs_label <- identical(label_mode, "always") ||
				identical(result$align_mode[row], "point") ||
				!identical(actor, speaker) || !isTRUE(talk_above)
			lines_row <- vapply(lines_row, function(line) {
				if (needs_label) {
					.with_row_label(line, result$prefix_first[row],
					                result$prefix_cont[row])
				} else {
					.with_row_label(line, result$prefix_cont[row],
					                result$prefix_cont[row])
				}
			}, character(1), USE.NAMES = FALSE)
			emit(row, lines_row, out_group)
		}
		for (g in seq_along(block_rows)) {
			selected <- which(assignments[[g]] == 0L)
			if (length(selected) > 0 && (is.null(only) || 1L %in% only)) emit_layer_lines(block_rows[g], selected)
		}
		main_talk <- .main_lines_have_talk(main_lines,
			nchar(result$prefix_cont[main_row]), mm_chars)
		for (k in if (is.null(only)) seq_len(n_main) else only) {
			if (!identical(injecting, main_row) && k %in% skip_lines[[as.character(main_row)]]) next
			inside <- inject[[as.character(main_row)]]
			if (!is.null(inside) && k == inside$line) {
				inject[[as.character(main_row)]] <<- NULL
				was <- injecting
				injecting <<- inside$row
				emit_group(inside$row, inside$rows, inside$group, only = inside$only)
				injecting <<- was
			}
			kids_here <- vapply(segments[child_segs[vapply(child_line, function(lines) any(lines == k), logical(1))]], function(seg) seg$main, integer(1))
			if (is.null(only)) emit_loose(main_row, k, before = TRUE, kids = kids_here)
			# lines of the parent stand between this line and the one before it:
			# it names its speaker again
			if (!is.null(only) && k == only[1] && k > 1L) {
				resumed[[length(resumed) + 1L]] <<- paste(main_row, stringr::str_sub(main_lines[k], nchar(result$prefix_cont[main_row]) + 1L))
			}
			emit(main_row, main_lines[k], out_group)
			for (g in seq_along(block_rows)) {
				selected <- which(assignments[[g]] == k)
				if (length(selected) == 0) next
				row <- block_rows[g]
				if (identical(result$align_mode[row], "point") &&
				    length(selected) == 1L) {
					point_buffer[[length(point_buffer) + 1]] <- list(
						row = row,
						line = result$rendered_lines[[row]][selected],
						anchored = !is.null(homes[[row]]),
						timed = !any(result$anchor_specs[[row]]$status %in% "placed"))
					next
				}
				emit_layer_lines(row, selected, talk_above = main_talk[k])
			}
			flush_points()
			set_inside <- integer(0)
			for (c_idx in child_order(k)) {
				now <- which(child_line[[c_idx]] == k)
				if (length(now) == 0L) next
				if (c_idx %in% set_inside) next
				child <- segments[[child_segs[c_idx]]]
				if (!is.null(hold) && identical(as.character(result$tierName[child$main]), hold)) {
					held[[length(held) + 1L]] <<- list(child = child, now = now)
					next
				}
				emit_early(child$main, now)
				hold_child <- if (!is.null(hold)) hold else if (k < (if (is.null(only)) n_main else max(only))) as.character(result$tierName[main_row]) else NULL
				if (is.null(hold) && (is.null(only) || max(only) == n_main) && !identical(injecting, main_row) && !is.null(hold_child) && k == n_main - 1L &&
				    all(child_line[[c_idx]] == k) && !any(unlist(child_line) > k)) {
					later <- later_of_tier(chain_of(child$main), main_row)
					first <- if (length(later) > 0L) later[which.min(result$startsec[later])] else NA_integer_
					if (!is.na(first) && isTRUE(child_parent[[as.character(first)]] == child$main)) {
						found <- extract_anchor_positions(result$rendered_lines[[child$main]], "[")
						hit <- found[found$char == "[" & found$occurrence == child_occurrence[[as.character(first)]], , drop = FALSE]
						if (nrow(hit) > 0L && hit$line[1] >= 2L) {
							inject[[as.character(child$main)]] <<- list(line = hit$line[1], row = main_row, rows = group_rows, group = out_group, only = n_main)
							skip_lines[[as.character(main_row)]] <<- n_main
							# (a later row of several lines under a line inside the follower would tear the follower: it waits for its end,
							# 'ser YO.> ...' stood four lines behind its row, nccsp06_002 l.45-51)
							# (where the next line of the follower begins an annotation nothing is torn: the later row stands under its
							# partner, '[contentinuam]os' stood behind '[((whistles))]' of the follower, 204_003 l.206-208)
							if (length(result$rendered_lines[[first]]) <= 1L || hit$line[1] == length(result$rendered_lines[[child$main]]) || next_begins(child$main, hit$line[1] + 1L)) hold_child <- NULL
						}
					}
				}
				# A further follower of the line that begins before the second line of this follower stands in front of that
				# line, under its bracket: the lines stand in the order of their time (1805_002: '[(no (.) no] me parece-)' stood
				# behind two later lines, three lines from its partner). Only where the second line begins an annotation: an
				# annotation is not torn around another speaker.
				if (is.null(hold) && is.null(only) && is.null(hold_child) && length(now) >= 2L && is.null(inject[[as.character(child$main)]])) {
					fragments <- .row_fragments(result, child$main)
					second <- NA_real_
					if (is.data.frame(fragments)) for (start in fragments$startsec[-1]) {
						place <- line_at(start, child$main)
						if (!is.null(place) && place$line == now[2] && place$first) second <- start
					}
					rest <- child_order(k)
					rest <- rest[seq_along(rest) > match(c_idx, rest)]
					for (c2 in rest) {
						other <- segments[[child_segs[c2]]]
						if (is.na(second) || !all(child_line[[c2]] == k) || result$startsec[other$main] >= second - 0.001) next
						if (identical(as.character(result$tierName[other$main]), as.character(result$tierName[child$main]))) next
						inject[[as.character(child$main)]] <<- list(line = now[2], row = other$main, rows = other$rows, group = out_group, only = NULL)
						set_inside <- c(set_inside, c2)
						break
					}
				}
				emit_group(child$main, child$rows, out_group, only = now, hold = hold_child)
			}
			if (is.null(only)) emit_loose(main_row, k, before = FALSE, kids = kids_here)
		}
		# (a rest that found no line of the follower to stand in front of is not lost)
		if (!identical(injecting, main_row)) for (key in names(inject)) if (isTRUE(inject[[key]]$row == main_row)) {
			inside <- inject[[key]]
			inject[[key]] <<- NULL
			was <- injecting
			injecting <<- inside$row
			emit_group(inside$row, inside$rows, inside$group, only = inside$only)
			injecting <<- was
		}
		if (is.null(hold) && length(held) > 0L) {
			later <- held
			held <<- list()
			for (h in later) { emit_early(h$child$main, h$now); emit_group(h$child$main, h$child$rows, out_group, only = h$now) }
		}
	}

	# gat: a row marked by .third_speaker_behind_partner() stands behind the row that follows it
	segment_order <- seq_along(segments)
	if (!isTRUE(embed_overlaps) && !is.null(result$behind_partner) && any(result$behind_partner)) {
		groups <- which(vapply(segments, function(seg) identical(seg$kind, "group"), logical(1)))
		g <- 1L
		while (g < length(groups)) {
			if (isTRUE(result$behind_partner[segments[[groups[g]]]$main])) {
				segment_order[match(groups[c(g, g + 1L)], segment_order)] <- groups[c(g + 1L, g)]
				g <- g + 2L
			} else {
				g <- g + 1L
			}
		}
	}
	for (s in segment_order) {
		if (is_child[s] || is_early[s]) next
		seg <- segments[[s]]
		if (identical(seg$kind, "loose")) {
			r <- seg$row
			if (is.null(homes[[r]]) && is.na(adjacency_main[r])) {
				emit(r, result$rendered_lines[[r]], NA_integer_)
			}
		} else {
			emit_group(seg$main, seg$rows, seg$main)
		}
	}
	if (length(out) == 0) {
		return(data.frame(row = integer(0), line = character(0),
		                  group = integer(0)))
	}
	plan <- do.call(rbind, out)
	rest_moves <- if (length(rest_moves)) do.call(rbind, rest_moves) else NULL
	if (!is.null(rest_moves)) {
		# the label of a row differs from line to line, what follows it does not
		beyond_label <- function(rows, lines) {
			paste(rows, stringr::str_sub(lines, nchar(result$prefix_cont[rows]) + 1L))
		}
		plan$moved <- match(beyond_label(plan$row, plan$line),
		                    beyond_label(rest_moves$row, rest_moves$text))
	}
	plan <- .pack_disjoint_layer_lines(plan, result, anchor_chars)
	if (!is.null(rest_moves)) {
		overlaps <- .rest_moved_overlaps(plan, rest_moves, anchor_chars)
		# a rest that would overlap stays where it was: the lines are laid out again
		# without it, because the packing of the block depends on where it stands
		if (any(overlaps)) {
			return(interleave_layer_lines(result_given, max_span_blocks, text_width,
				embed_overlaps, label_mode, layer_order, wrap_marker,
				layer_at_fragment_end, layer_rows,
				rbind(rest_stay, rest_moves[overlaps, c("row", "li")])))
		}
		plan$moved <- NULL
	}
	plan <- .dedupe_tier_labels(plan, result)
	attr(plan, "resumed") <- unlist(resumed)
	plan
}

# The tier label appears ONCE per block for the lines of the speaker of the
# verbal line above and for pictures: further printed lines inside one block
# drop it and carry plain spaces instead (user rule 2026-08-17). The lines
# of any other person drop it only directly below a line of the same person;
# after a line of someone else it stands again (user decisions 08.12.2026).
.dedupe_tier_labels <- function(plan, result) {
	if (nrow(plan) < 2) return(plan)
	seen <- character(0)
	speaker <- NA_character_
	previous <- NA_character_
	for (i in seq_len(nrow(plan))) {
		r <- plan$row[i]
		# every printed MAIN line starts a new visual block - the labels
		# reappear there so no layer line sits far from its attribution
		if (isTRUE(result$is_main[r])) {
			seen <- character(0)
			speaker <- tolower(sub("#.*$", "", result$tierName[r]))
			previous <- NA_character_
			next
		}
		# Keyed on the person, not the tier: different layers of the same
		# actor (teaf#mm-part, teaf#mm-gaze) share one sigle, and adjacent
		# groups without a main line in between form ONE visual block for
		# the reader. Never on the printed label (user decision 08.12.2026):
		# two persons with the same acronym are two persons. The seen set
		# resets at every printed main line.
		key <- tolower(sub("#.*$", "", result$tierName[r]))
		once_per_block <- identical(result$align_mode[r], "point") ||
			identical(key, speaker)
		repeated <- if (once_per_block) key %in% seen else identical(key, previous)
		label <- result$prefix_first[r]
		if (!nzchar(stringr::str_trim(label))) {
			# a row without a label shows no one: it starts no run, and a row
			# of someone else ends one (translation above "|nods head|")
			if (!identical(key, previous)) previous <- NA_character_
			next
		}
		previous <- key
		if (!startsWith(plan$line[i], label)) next
		if (repeated) {
			plan$line[i] <- paste0(result$prefix_cont[r],
				substr(plan$line[i], nchar(label) + 1L,
				       nchar(plan$line[i])))
		} else if (once_per_block) {
			seen <- c(seen, key)
		}
	}
	plan
}

# Which printed verbal lines carry talk: a line of pauses and annotation
# symbols only does not (the same test that joins pause runs). The overlap
# bracket is no such symbol here: a line holding a lone "[" keeps its sigle.
.main_lines_have_talk <- function(lines, pad, mm_chars) {
	vapply(lines, function(line) {
		!is.na(line) &&
			!.is_pause_only_content(substr(line, pad + 1L, nchar(line)), mm_chars)
	}, logical(1), USE.NAMES = FALSE)
}

# The sigle of a verbal row stands on its first printed line WITH talk; a
# printed line of pauses only carries none (Mondada: a pause belongs to no
# speaker). The renderer writes the sigle on the first printed line of the
# row, whatever that line holds - a turn broken after its opening pause
# showed "TeaL: (0.4)" and left the talk below without a speaker (user rule
# 2026-12-01). Runs on the plan: only there the printed lines are final.
.apply_main_sigles <- function(plan, result) {
	if (is.null(result$sigle) || is.null(result$sigle_start) || nrow(plan) == 0) {
		return(plan)
	}
	mm_chars <- unique(unlist(
		lapply(result$align_chars[!is.na(result$align_chars)],
		       function(x) strsplit(x, "")[[1]])))
	main_rows <- unique(plan$row[result$is_main[plan$row] %in% TRUE])
	positions_of <- split(seq_len(nrow(plan)), plan$row)
	for (r in main_rows) {
		sigle <- result$sigle[r]
		if (is.na(sigle) || !nzchar(stringr::str_trim(sigle))) next
		from <- result$sigle_start[r]
		to <- from + nchar(sigle) - 1L
		pad <- nchar(result$prefix_cont[r])
		if (is.na(from) || to > pad) next
		positions <- positions_of[[as.character(r)]]
		talk <- .main_lines_have_talk(plan$line[positions], pad, mm_chars)
		target <- if (any(talk)) positions[which(talk)[1]] else NA_integer_
		for (p in positions) {
			line <- plan$line[p]
			if (is.na(line) || nchar(line) < to) next
			here <- substr(line, from, to)
			# a follower that goes on below a line of its parent names its speaker again
			again <- paste(r, stringr::str_sub(line, pad + 1L)) %in% attr(plan, "resumed")
			field <- if ((!is.na(target) && p == target) || again) {
				sigle
			} else if (identical(here, sigle)) {
				strrep(" ", nchar(sigle))
			} else {
				here
			}
			plan$line[p] <- paste0(substr(line, 1L, from - 1L), field,
			                       substr(line, to + 1L, nchar(line)))
		}
	}
	.name_speaker_after_other(plan, result, mm_chars)
}

# A bracket set below its counterpart far to the right and widened to its
# length ran over the margin ("[SI,              ]", 208_005). It closes at
# the margin instead: blanks before its "]" go, as many as the line is too
# long. Not where an annotation mark follows - a layer line hangs on its column.
.close_brackets_at_margin <- function(plan, result, width) {
	if (!is.finite(width) || nrow(plan) == 0) return(plan)
	mm_chars <- unique(unlist(lapply(result$align_chars[!is.na(result$align_chars)],
	                                 function(x) strsplit(x, "")[[1]])))
	for (p in which(result$is_main[plan$row] %in% TRUE)) {
		line <- plan$line[p]
		if (is.na(line)) next
		over <- stringr::str_width(line) - (nchar(result$prefix_cont[plan$row[p]]) + width)
		while (over > 0L) {
			gaps <- stringr::str_locate_all(line, " {2,}(?=\\])")[[1]]
			if (nrow(gaps) == 0) break
			gap <- gaps[nrow(gaps), ]
			rest <- helper_text_graphemes_split(substr(line, gap[["end"]] + 1L, nchar(line)))
			if (any(rest %in% mm_chars)) break
			take <- min(over, gap[["end"]] - gap[["start"]])
			line <- paste0(substr(line, 1L, gap[["end"]] - take), substr(line, gap[["end"]] + 1L, nchar(line)))
			over <- over - take
			if (take == 0L) break
		}
		plan$line[p] <- line
	}
	plan
}

# A printed verbal line with talk that stands below talk of someone else names
# its speaker (user 15.12.2026, 208_032): the turn that goes on below a line of
# an overlapping speaker read as that speaker's, a line without a sigle being
# the continuation of the line above. A row whose own sigle was dropped as
# repeated takes the one its tier shows elsewhere.
.name_speaker_after_other <- function(plan, result, mm_chars) {
	shown <- which(!is.na(result$sigle) & nzchar(stringr::str_trim(result$sigle)) & !is.na(result$sigle_start))
	if (length(shown) == 0) return(plan)
	last <- NA_character_
	for (p in seq_len(nrow(plan))) {
		r <- plan$row[p]
		if (!isTRUE(result$is_main[r])) next
		# after the pause between two speakers the next line names its speaker ('3 (0.3)+' / '4 CUS' in Mondada 2018)
		if (isTRUE(result$turn_pause[r])) { last <- ""; next }
		line <- plan$line[p]
		pad <- nchar(result$prefix_cont[r])
		if (is.na(line) || !.main_lines_have_talk(line, pad, mm_chars)) next
		who <- result$tierName[r]
		source <- shown[result$tierName[shown] == who]
		if (!is.na(last) && !identical(who, last) && length(source) > 0) {
			sigle <- result$sigle[source[1]]
			from <- result$sigle_start[source[1]]
			to <- from + nchar(sigle) - 1L
			if (to <= pad && nchar(line) >= to && !nzchar(stringr::str_trim(substr(line, from, to)))) {
				plan$line[p] <- paste0(substr(line, 1L, from - 1L), sigle, substr(line, to + 1L, nchar(line)))
			}
		}
		last <- who
	}
	plan
}

# An entry of the layer order stands for its layer and for every layer that
# continues it after a separator: the caller hands over "trans", the tier is
# "teal#trans-en". Compared word for word such a layer took the last rank and
# was printed behind the speaker's own multimodal lines (user report
# 2026-12-01). A layer named exactly keeps its rank; otherwise the longest
# entry it starts with counts ("mm-body-left" follows "mm-body", not "mm"),
# and a letter or digit after the entry is no continuation ("transfer" is
# not "trans").
.layer_order_rank <- function(layers, layer_order) {
	layer_order <- as.character(unlist(layer_order))
	rank <- match(layers, layer_order)
	entry_length <- nchar(layer_order)
	for (i in which(is.na(rank))) {
		layer <- layers[i]
		if (is.na(layer)) next
		next_char <- substr(rep(layer, length(layer_order)), entry_length + 1L,
		                    entry_length + 1L)
		continues <- nzchar(layer_order) & startsWith(layer, layer_order) &
			!stringr::str_detect(next_char, "^[\\p{L}\\p{N}]")
		continues[is.na(continues)] <- FALSE
		if (any(continues)) {
			hits <- which(continues)
			rank[i] <- hits[which.max(entry_length[hits])]
		}
	}
	rank[is.na(rank)] <- length(layer_order) + 1L
	rank
}

# Two printed layer lines of the same tier share one line when their
# bodies occupy disjoint columns: the closing line of one annotation and
# the opening line of the next then read as one flow (user comments
# 205_005 GAT K2/K3, 2026-08-17). Only the FIRST printed line of a row
# may dock onto the line above - a wrapped description must stay below
# its own first line. A shared boundary mark (same anchor char in the
# same column) overlays into ONE mark, mirroring the seam rule of the
# score mode (user comment 206_010 K0).
.pack_disjoint_layer_lines <- function(plan, result, anchor_chars) {
	if (nrow(plan) < 2) return(plan)
	# A row that ends at a mark in the first columns has no room for its arrow and prints the mark alone. Where the
	# next description of the tier begins at this very mark, in the same block, its line shows the mark already
	# ("tea: +" above "+...->" under a pause line that begins at the left edge, 706_002).
	lone <- rep(FALSE, nrow(plan))
	for (i in seq_len(nrow(plan) - 1L)) {
		row <- plan$row[i]
		if (isTRUE(result$is_main[row]) || identical(result$align_mode[row], "point") || is.na(plan$group[i])) next
		pad <- nchar(result$prefix_cont[row])
		g <- helper_text_graphemes_split(plan$line[i])
		body <- which(seq_along(g) > pad & g != " ")
		if (length(body) != 1L || !(g[body] %in% anchor_chars)) next
		for (j in which(seq_len(nrow(plan)) > i & plan$group %in% plan$group[i])) {
			other <- plan$row[j]
			if (other == row || isTRUE(result$is_main[other]) || !identical(result$tierName[other], result$tierName[row])) next
			h <- helper_text_graphemes_split(plan$line[j])
			first <- which(seq_along(h) > pad & h != " ")[1]
			if (!is.na(first) && first == body && identical(h[first], g[body])) {
				lone[i] <- TRUE
				# the label of the tier stands on the first line of the block
				if (stringr::str_detect(stringr::str_sub(plan$line[i], 1L, pad), "\\S") && !stringr::str_detect(stringr::str_sub(plan$line[j], 1L, pad), "\\S")) {
					plan$line[j] <- paste0(stringr::str_sub(plan$line[i], 1L, pad), stringr::str_sub(plan$line[j], pad + 1L))
				}
			}
			break
		}
	}
	plan <- plan[!lone, , drop = FALSE]
	if (nrow(plan) < 2) return(plan)
	# A description typed without an opening mark that begins where the description before it ends (the mark of that
	# end is its beginning) is a row of its own where a pause line lies between the two: it begins behind that mark,
	# not at the left edge ("->#" above "pivots on RL-----#", 208_034). Its fill gives the columns.
	if (!is.null(result$content) && !is.null(result$startsec) && !is.null(result$endsec)) {
		gone <- rep(FALSE, nrow(plan))
		for (i in seq_len(nrow(plan) - 1L)) {
			row <- plan$row[i]
			if (isTRUE(result$is_main[row]) || identical(result$align_mode[row], "point") || is.na(plan$group[i])) next
			pad <- nchar(result$prefix_cont[row])
			g <- helper_text_graphemes_split(plan$line[i])
			body <- which(seq_along(g) > pad & g != " ")
			count <- length(body)
			if (count < 1L || !(g[body[count]] %in% anchor_chars) || body[count] != length(g) || any(diff(body) != 1L)) next
			lead <- g[body[-count]]
			if (!(all(lead == "-") || identical(lead, c("-", ">")))) next
			# the mark alone is the end of a description that began in an earlier block: the arrow of that end is
			# written here, the line is no longer the row's own when the arrows are set
			earlier <- which(plan$row == row & seq_len(nrow(plan)) < i)
			if (count == 1L) {
				if (length(earlier) == 0L || plan$group[earlier[length(earlier)]] %in% plan$group[i] || body[1] - pad < 3L) next
				g[body[1] - 2:1] <- c("-", ">")
			}
			for (j in which(seq_len(nrow(plan)) > i & plan$group %in% plan$group[i])) {
				other <- plan$row[j]
				if (other == row || isTRUE(result$is_main[other]) || !identical(result$tierName[other], result$tierName[row])) next
				typed <- stringr::str_trim(result$content[other])
				if (is.na(typed) || stringr::str_sub(typed, 1L, 1L) %in% anchor_chars ||
				    abs(result$startsec[other] - result$endsec[row]) > 0.05 || match(j, which(plan$row == other)) != 1L) break
				h <- helper_text_graphemes_split(plan$line[j])
				first <- which(seq_along(h) > pad & h != " ")[1]
				shift <- body[count] - pad
				if (is.na(first) || first != pad + 1L) break
				fill <- which(seq_along(h) > pad & h == "-")
				runs <- split(fill, cumsum(c(1L, diff(fill) != 1L)))
				run <- if (length(fill) == 0L) integer(0) else runs[[1]]
				# the text, a run of fill long enough to take the shift, then the rest of the line
				if (length(run) <= shift || any(h[seq(pad + 1L, run[1] - 1L)] %in% anchor_chars)) break
				plan$line[j] <- paste(c(g, h[seq(pad + 1L, run[1] - 1L)], h[-seq_len(run[1] - 1L + shift)]), collapse = "")
				gone[i] <- TRUE
				break
			}
		}
		plan <- plan[!gone, , drop = FALSE]
		if (nrow(plan) < 2) return(plan)
	}
	keep <- rep(TRUE, nrow(plan))
	seen <- character(0)
	previous <- 1L
	seen <- paste(plan$group[1], plan$row[1])
	for (i in 2:nrow(plan)) {
		a_row <- plan$row[previous]
		b_row <- plan$row[i]
		b_key <- paste(plan$group[i], b_row)
		first_of_row <- !(b_key %in% seen)
		seen <- c(seen, b_key)
		mergeable <- first_of_row &&
			!is.na(plan$group[previous]) && !is.na(plan$group[i]) &&
			plan$group[previous] == plan$group[i] &&
			a_row != b_row &&
			!isTRUE(result$is_main[a_row]) && !isTRUE(result$is_main[b_row]) &&
			!identical(result$align_mode[a_row], "point") &&
			!identical(result$align_mode[b_row], "point") &&
			identical(result$tierName[a_row], result$tierName[b_row]) &&
			!stringr::str_detect(plan$line[previous], "->>?$")
		combo <- NULL
		if (mergeable) {
			combo <- .overlay_disjoint_lines(plan$line[previous], plan$line[i],
				nchar(result$prefix_cont[b_row]), anchor_chars)
		}
		if (!is.null(combo)) {
			plan$line[previous] <- combo
			if (!is.null(plan$moved) && is.na(plan$moved[previous])) plan$moved[previous] <- plan$moved[i]
			keep[i] <- FALSE
		} else {
			previous <- i
		}
	}
	plan[keep, , drop = FALSE]
}

.overlay_disjoint_lines <- function(base, incoming, pad, anchor_chars) {
	width <- max(nchar(base), nchar(incoming))
	base_g <- c(helper_text_graphemes_split(base), rep(" ", width - nchar(base)))
	in_g <- c(helper_text_graphemes_split(incoming), rep(" ", width - nchar(incoming)))
	beyond <- seq_len(width) > pad
	conflict <- base_g != " " & in_g != " " & beyond
	shared_mark <- conflict & base_g == in_g & base_g %in% anchor_chars
	if (any(conflict & !shared_mark)) return(NULL)
	out <- ifelse(beyond & base_g == " ", in_g, base_g)
	sub("\\s+$", "", paste(out, collapse = ""))
}

# Numbers the printed verbal lines of the interleaved plan. Runs on the
# PLAN so the numbers follow the visual order (overlap followers are
# embedded mid-turn) and so the slot width comes from the FINAL number of
# printed lines - a third column only from 100 lines up (user comment K16,
# 2026-08-15). Also resolves the "->l.@row.k@" placeholders left by the
# span-reference rule, now that the numbers exist.
apply_mondada_line_numbers <- function(plan, result, offset = 0L,
                                       slot_width = 2L) {
	if (is.null(result$number_lines) || nrow(plan) == 0) return(plan)
	numbered <- vapply(plan$row, function(r) {
		isTRUE(result$number_lines[r])
	}, logical(1))
	# the slot grows with the highest number, the numbers themselves keep two
	# digits and are filled with spaces BEHIND them ("99 ", "100"; user
	# decision 2026-10-05, replaces the three-digit rule K16)
	attr(plan, "number_digits") <- max(2L, nchar(as.character(sum(numbered))))
	counter <- 0L
	numbers <- rep(NA_character_, nrow(plan))
	for (p in which(numbered)) {
		counter <- counter + 1L
		number <- formatC(counter, width = 2L, flag = "0")
		numbers[p] <- number
		field <- stringr::str_pad(number, slot_width, side = "right")
		line <- plan$line[p]
		if (nchar(line) >= offset + slot_width) {
			plan$line[p] <- paste0(
				substr(line, 1, offset), field,
				substr(line, offset + slot_width + 1, nchar(line)))
		}
	}
	# ---- resolve span-reference placeholders ----
	ph <- stringr::str_match(plan$line, "->l\\.@(\\d+)\\.(\\d+)@")
	for (p in which(!is.na(ph[, 1]))) {
		main_row <- as.integer(ph[p, 2])
		k <- as.integer(ph[p, 3])
		main_positions <- which(plan$row == main_row)
		replacement <- if (k >= 1L && k <= length(main_positions) &&
		                   !is.na(numbers[main_positions[k]])) {
			paste0("->l.", numbers[main_positions[k]])
		} else {
			"->"
		}
		plan$line[p] <- sub("->l\\.@\\d+\\.\\d+@", replacement, plan$line[p])
	}
	plan
}

# ===== SPEAKER CONTINUATION =====
# A main annotation that seamlessly continues the same speaker's previous
# annotation (start == previous end) and has no anchor of its own starts
# its content right after the previous annotation's rendered text - the
# turn reads as one continuous stretch. (User rule 2026-08-10.)

apply_speaker_continuation <- function(ann, i, rendered_lines, width = Inf) {
	text <- ann$text[i]
	if (!stringr::str_detect(stringr::str_trim(text), "^\\[")) return(text)
	candidates <- which(ann$is_main & seq_len(nrow(ann)) < i &
	                    ann$tierName == ann$tierName[i] &
	                    abs(ann$endsec - ann$startsec[i]) < 0.02)
	if (length(candidates) == 0) return(text)
	previous_row <- max(candidates)
	previous_content <- stringr::str_trim(ann$content[previous_row])
	if (stringr::str_detect(previous_content,
	                        "\\((\\.|-{1,3}|[0-9]+(\\.[0-9]+)?)\\)$")) {
		return(text)
	}
	lines <- rendered_lines[[previous_row]]
	if (is.null(lines) || length(lines) == 0) return(text)

	last_line <- lines[length(lines)]
	graphemes <- helper_text_graphemes_split(last_line)
	non_space <- which(!stringr::str_detect(graphemes, "^\\s$"))
	if (length(non_space) == 0) return(text)
	last_col <- max(non_space)

	prefix_len <- nchar(ann$prefix_cont[i])
	lead <- last_col + 1L - (prefix_len + 1L)
	if (lead <= 0) return(text)
	# no room behind the row before for the bracket and what it holds: the row begins at the line start
	# instead of running beyond the right edge (user 23.12.2026, cespla009_003 gat: 86 columns)
	if (is.finite(width)) {
		text_g <- helper_text_graphemes_split(stringr::str_trim(text))
		close_at <- match("]", text_g)
		if (!is.na(close_at) && last_col + close_at > width) return(text)
	}
	paste0(strrep(" ", lead), text)
}

# ===== TEXT INDENT FOR LAYER ROWS (content.indent = "text") =====
# Indents translation/glossing rows so their text starts under the first
# actual text character of the RENDERED main line (leading padding and
# skip-regex matches like =, [, <<...> are skipped).

apply_text_indent <- function(ann, i, rendered_cache, ref_main) {
	text <- ann$text[i]
	main_row <- ref_main[i]
	if (is.na(main_row) || main_row == i) return(text)
	cache <- rendered_cache[[main_row]]
	if (is.null(cache) || length(cache$lines) == 0) return(text)

	first_line <- cache$lines[1]
	prefix_len <- nchar(ann$prefix_cont[main_row])
	body <- substr(first_line, prefix_len + 1L, nchar(first_line))
	leading <- stringr::str_extract(body, "^\\s*")
	leading_n <- if (is.na(leading)) 0L else nchar(leading)

	skip_len <- 0L
	skip_regex <- if (!is.null(ann$indent_skip)) ann$indent_skip[i] else NA_character_
	if (!is.na(skip_regex)) {
		rest <- substr(body, leading_n + 1L, nchar(body))
		skip_match <- stringr::str_extract(.mark_typed_text(rest), skip_regex)
		if (!is.na(skip_match)) skip_len <- nchar(skip_match)
	}
	total <- leading_n + skip_len
	# under the first letter or digit, as the joined rows (.fragment_text_starts):
	# "(nos)" starts at "n" (P18b, 212_001 line 05, 08.12.2026)
	first_talk <- stringr::str_locate(substr(body, total + 1L, nchar(body)), "[\\p{L}\\p{N}]")[1, 1]
	if (!is.na(first_talk)) total <- total + first_talk - 1L
	if (total > 0) paste0(strrep(" ", total), text) else text
}

# ===== GRAPHEMES AND TOKENIZATION =====

# Cache for grapheme splits: the engine re-splits the same contents and
# rendered lines many times per run (rounds, anchors, span pass). Pure
# function, so a global memo cannot change results; the cap only bounds
# memory in long sessions.
.GRAPHEME_CACHE <- new.env(parent = emptyenv(), hash = TRUE)

# R refuses a name over 10000 bytes, in every locale (measured 04.11.2026), and a
# joined Mondada row of a whole recording is longer. Such a text stays out of the
# memo: nothing may ask an environment for it, not even to read.
.memo_key_fits <- function(key) nchar(key, type = "bytes") <= 10000L

#' Helper: Split a text into graphemes
#'
#' Splits a character string into its user-perceived characters (grapheme
#' clusters): a base letter with combining accents counts as one element. The
#' layout engine measures and aligns text with this split.
#'
#' @param text Character string.
#'
#' @return Character vector, one element per grapheme; empty for \code{NA} or
#'   an empty string.
#'
#' @export
#'
#' @examples
#' act::helper_text_graphemes_split("ca\u0301fe")
helper_text_graphemes_split <- function(text) {
	if (length(text) != 1L) cli::cli_abort("{.arg text} must be a single character string.")
	if (is.na(text) || nchar(text) == 0) return(character(0))
	if (!.memo_key_fits(text)) return(stringi::stri_split_boundaries(text, type = "character")[[1]])
	cached <- .GRAPHEME_CACHE[[text]]
	if (!is.null(cached)) return(cached)
	result <- stringi::stri_split_boundaries(text, type = "character")[[1]]
	if (length(.GRAPHEME_CACHE) > 100000L) {
		rm(list = ls(.GRAPHEME_CACHE, all.names = TRUE),
		   envir = .GRAPHEME_CACHE)
	}
	.GRAPHEME_CACHE[[text]] <- result
	result
}

tokenize_content <- function(text, whole = Inf, first_room = whole, mondada = FALSE, lead_latch_whole = FALSE) {
	# no printed line begins with '_': it stays with the element before the break (user 25.12.2026)
	text <- stringr::str_replace_all(text, paste0(HARD_BREAK_CHAR, "(_+)"), paste0("\\1", HARD_BREAK_CHAR))
	graphemes <- helper_text_graphemes_split(text)
	if (length(graphemes) == 0) return(list())
	kind <- ifelse(graphemes == HARD_BREAK_CHAR, "break",
	        ifelse(stringr::str_detect(graphemes, "^\\s$"), "space", "word"))
	# a comment '((...))' stays on one line like a word (user 30.12.2026: '((TeaL and ES2 join as a couple and start' /
	# 'dancing))', 206_003): its blanks are no break points, as long as the comment fits a line. Only a comment that
	# stands free: one typed against an overlap bracket or the next comment ('[((claps 0.2))][((claps' / '0.6))]') stands
	# in the columns of its partners and breaks where it must (measured: such a row kept whole ran to column 71, 207_021)
	opens <- which(graphemes == "(" & c(graphemes[-1], "") == "(")
	closes <- which(graphemes == ")" & c(graphemes[-1], "") == ")")
	done <- 0L
	for (open in opens) {
		if (open <= done) next
		close <- closes[closes > open + 1L][1]
		if (is.na(close)) break
		done <- close + 1L
		if (done - open + 1L > whole || any(kind[open:done] == "break")) next
		if (open > 1L && kind[open - 1L] != "space") next
		# (nor one behind the opening of a stretch, '<<all> ((eso xxx aSI));>': the opening stays with what it holds, 210_006)
		if (open > 2L && graphemes[open - 2L] == ">") next
		if (done < length(graphemes) && graphemes[done + 1L] %in% c("[", "]", "(", ")")) next
		kind[open:done][kind[open:done] == "space"] <- "word"
	}
	run_id <- cumsum(c(TRUE, kind[-1] != kind[-length(kind)] |
	                          kind[-1] == "break"))
	tokens <- list()
	for (r in unique(run_id)) {
		idx <- which(run_id == r)
		tokens[[length(tokens) + 1]] <- list(
			type      = kind[idx[1]],
			graphemes = graphemes[idx]
		)
	}
	# An overlap bracket stays on one line with what it holds (user 15.12.2026,
	# 208_032): broken inside, its halves had no counterpart - "]" began a line,
	# "s]er" stood below nothing. From the word with "[" to the word with its
	# "]" the blanks are no break points, as long as the whole fits a line.
	joined <- list()
	k <- 1L
	while (k <= length(tokens)) {
		token <- tokens[[k]]
		depth <- if (identical(token$type, "word")) sum(token$graphemes == "[") - sum(token$graphemes == "]") else 0L
		if (depth > 0L) {
			run <- token$graphemes
			m <- k
			while (depth > 0L && m < length(tokens) && !identical(tokens[[m + 1L]]$type, "break")) {
				m <- m + 1L
				run <- c(run, tokens[[m]]$graphemes)
				depth <- depth + sum(tokens[[m]]$graphemes == "[") - sum(tokens[[m]]$graphemes == "]")
			}
			# a bracket that begins the row at a column given by its counterpart
			# has less room: widened beyond the margin it closes at the margin
			room <- if (k == 1L) first_room else whole
			close <- length(run) - match("]", rev(run)) + 1L
			while (depth <= 0L && length(run) > room && close > 2L && run[close - 1L] == " ") {
				run <- run[-(close - 1L)]
				close <- close - 1L
			}
			if (depth <= 0L && length(run) <= room) {
				joined[[length(joined) + 1L]] <- list(type = "word", graphemes = run)
				k <- m + 1L
				next
			}
		}
		joined[[length(joined) + 1L]] <- token
		k <- k + 1L
	}
	tokens <- joined
	# no printed line begins with a closing bracket (user 23.12.2026): where the bracket did not fit a line as a
	# whole, the word in front of a "]" goes down with it (208_005 gat "[que uno" / "]:=V[ISte;")
	glued <- list()
	for (token in tokens) {
		count <- length(glued)
		if (identical(token$type, "word") && identical(token$graphemes[1], "]") && count >= 2L &&
		    identical(glued[[count]]$type, "space") && identical(glued[[count - 1L]]$type, "word") &&
		    length(glued[[count - 1L]]$graphemes) + length(glued[[count]]$graphemes) + length(token$graphemes) <= whole) {
			glued[[count - 1L]] <- list(type = "word", graphemes = c(glued[[count - 1L]]$graphemes, glued[[count]]$graphemes, token$graphemes))
			glued[[count]] <- NULL
		} else {
			glued[[count + 1L]] <- token
		}
	}
	tokens <- glued
	# the pause typed at the end of the talk stays in its line: alone on the last printed line it read as a pause
	# between two turns ('iba LENto.' / '(0.5)', 307_016); the word in front of it goes down with it
	count <- length(tokens)
	# (mondada only: there a line of nothing but a pause is the row of a pause. In gat the second line of an annotation has
	# no number, the pause alone reads as its end, and the word taken down tore 'primEr' / 'MUNdo;> (.)')
	if (isTRUE(mondada) && count >= 3L && identical(tokens[[count]]$type, "word") && identical(tokens[[count - 1L]]$type, "space") &&
	    identical(tokens[[count - 2L]]$type, "word") &&
	    stringr::str_detect(paste(tokens[[count]]$graphemes, collapse = ""),
		    "^[^\\p{L}\\p{N}(\\[\\]]*\\((?:\\.|-{1,3}|[0-9]+(?:[.,][0-9]+)?)\\)[^\\p{L}\\p{N}(\\[\\]]*$") &&
	    any(stringr::str_detect(tokens[[count - 2L]]$graphemes, "^\\p{L}$")) &&
	    length(tokens[[count - 2L]]$graphemes) + length(tokens[[count - 1L]]$graphemes) + length(tokens[[count]]$graphemes) <= whole) {
		tokens[[count - 2L]] <- list(type = "word", graphemes = c(tokens[[count - 2L]]$graphemes, tokens[[count - 1L]]$graphemes, tokens[[count]]$graphemes))
		tokens[[count]] <- NULL
		tokens[[count - 1L]] <- NULL
	}
	# GAT latching "=" is a legal break point: the line may end on "=" and
	# the next one starts with the matching "=" (user rule 2026-08-14).
	# The "=" stays with the left part, so no space appears at the break.
	split_tokens <- list()
	row_begun <- FALSE
	for (token in tokens) {
		if (!identical(token$type, "word")) {
			if (!identical(token$type, "space")) row_begun <- TRUE
			split_tokens[[length(split_tokens) + 1]] <- token
			next
		}
		# Break points inside a word: the GAT latching "=" and the
		# underscore of compound forms ("segui_seGUI"). Both stay with the
		# left part, so no space appears at the break (user rule 2026-08-14).
		cuts <- which(token$graphemes %in% c("=", "_"))
		cuts <- cuts[cuts < length(token$graphemes)]
		if (lead_latch_whole && !row_begun) cuts <- cuts[vapply(cuts, function(cut) any(stringr::str_detect(token$graphemes[seq_len(cut)], "^[\\p{L}\\p{N}(]$")), logical(1))]
		row_begun <- TRUE
		# the word that opens an overlap bracket kept whole above is not broken at its underscore: "[no_" / "no_no, ]"
		# tore the bracket inside its first word (1706_001). A later word of the bracket breaks as before: the torn
		# bracket is what makes its row ask for room (nccsp05_005 "[SAbes; \u00b0h_\u00b0h ]"), and at a latch the bracket
		# breaks with its counterpart
		open_at <- cummax(ifelse(token$graphemes == "[", seq_along(token$graphemes), 0L))
		blank_at <- cummax(ifelse(token$graphemes == " ", seq_along(token$graphemes), 0L))
		inside <- cumsum(token$graphemes == "[") - cumsum(token$graphemes == "]") > 0L & token$graphemes == "_" & blank_at < open_at
		if (any(token$graphemes == "]")) cuts <- cuts[!inside[cuts]]
		# a breath joined with '_' is no word of a compound: 'des_h\u00b0' and '\u00b0hh_\u00b0t_\u00b0h' stay whole (201_002, nccsp06_002)
		if (length(cuts) > 0L) {
			piece <- cumsum(c(0L, utils::head(token$graphemes == "_", -1L)))
			breath <- vapply(split(token$graphemes, piece), function(g) {
				letters <- g[stringr::str_detect(g, "^\\p{L}$")]
				"\u00b0" %in% g && length(letters) > 0L && all(letters %in% c("h", "t", "m"))
			}, logical(1))
			at_underscore <- token$graphemes[cuts] == "_"
			beside <- breath[piece[cuts] + 1L] | breath[pmin(piece[cuts] + 2L, length(breath))]
			cuts <- cuts[!(at_underscore & beside)]
		}
		if (length(cuts) == 0) {
			split_tokens[[length(split_tokens) + 1]] <- token
			next
		}
		starts <- c(1L, cuts + 1L)
		ends <- c(cuts, length(token$graphemes))
		for (k in seq_along(starts)) {
			split_tokens[[length(split_tokens) + 1]] <- list(
				type = "word",
				graphemes = token$graphemes[starts[k]:ends[k]]
			)
		}
	}
	split_tokens
}

# After wrapping: two latch marks that ended up NEXT TO EACH OTHER on the
# same line denote one latch and collapse to a single "=" ("==" -> "=",
# "=#=" -> "#="). Across a line break both are kept.
# A space between a mark and the word behind it is only needed when the
# mark hangs on the PREVIOUS word ("hI<U+25CA>ce| fue"). Where the mark itself
# starts a word - because a space or the line start precedes it - the
# space behind it is dropped: "| |fue", "<U+25CA>TAC,#" (user rule 2026-08-14).
.drop_space_after_leading_mark <- function(lines, anchor_chars, prefix_width, width = Inf) {
	for (k in seq_along(lines)) {
		graphemes <- helper_text_graphemes_split(lines[k])
		drop <- integer(0)
		for (idx in seq_along(graphemes)) {
			if (!(graphemes[idx] %in% anchor_chars)) next
			# not behind an opening overlap bracket: a blank there is the fill that brings the closing bracket under the closing
			# bracket of the partner where the word runs on behind the bracket ('[ S]I.' under 'S[I.]', 203_049; user 30.12.2026:
			# the opening and the closing brackets of a pair stand in one column each). Not in a line that the fill makes wider
			# than the print (203_023).
			if (graphemes[idx] == "[" && length(graphemes) <= width) next
			if (idx >= length(graphemes) - 1L) next
			if (!stringr::str_detect(graphemes[idx + 1L], "^ $")) next
			# the word must really follow, not another space or mark
			following <- graphemes[idx + 2L]
			if (stringr::str_detect(following, "^\\s$") ||
			    following %in% anchor_chars) next
			# a blank between a mark and a pause is typed or set by the print (talk, closing mark, pause: 'comparTIR;+ (-)')
			# and stays: the fill in front of the closing mark made the mark look like the start of a word (not at the line start)
			if (identical(following, "(") && idx > prefix_width + 1L) next
			starts_word <- idx <= prefix_width + 1L ||
				stringr::str_detect(graphemes[idx - 1L], "^\\s$")
			if (starts_word) drop <- c(drop, idx + 1L)
		}
		if (length(drop) > 0) {
			lines[k] <- paste(graphemes[-drop], collapse = "")
		}
	}
	lines
}

# A mark typed at the end of a word hangs on that word ("que+ es": the way
# Mondada writes a closing or shared symbol, conventions 6.0.1, examples 13
# to 15). The widening puts its blanks between word and mark, and the rule
# above then glued the freed mark to the NEXT word: "que   +es" - the mark
# had changed its word (user decision 2026-12-01). In the wrapped line the
# blanks move in front of the word instead: "   que+ es". Nothing else
# moves, so every mark keeps its column and no line breaks differently -
# done in the widening itself, the blanks fell into line breaks and tore
# overlap brackets (measured on 211_002 and 206_003). Only where text
# follows on the line (at the line end the mark cannot change its word and
# the talk stays in one piece) and only for a word without marks or
# brackets of its own (their columns must not move).
.keep_marks_on_words <- function(lines, mark_chars, prefix_width, hanging) {
	if (length(hanging) == 0 || length(lines) == 0) return(lines)
	split_lines <- lapply(lines, helper_text_graphemes_split)
	in_body <- function(graphemes) {
		seq_along(graphemes) > prefix_width & graphemes %in% mark_chars
	}
	# the occurrences are counted over the row; a row whose printed marks
	# differ from the recorded ones (a fold, a doubled mark) is left alone
	printed <- .mark_kind(unlist(lapply(split_lines, function(g) g[in_body(g)])))
	if (!identical(as.integer(table(printed)[names(attr(hanging, "totals"))]),
	               as.integer(attr(hanging, "totals")))) {
		return(lines)
	}
	kinds <- unique(.mark_kind(mark_chars))
	seen <- stats::setNames(integer(length(kinds)), kinds)
	for (k in seq_along(split_lines)) {
		graphemes <- split_lines[[k]]
		n <- length(graphemes)
		is_mark <- in_body(graphemes)
		changed <- FALSE
		for (at in which(is_mark)) {
			of_kind <- .mark_kind(graphemes[at])
			seen[of_kind] <- seen[of_kind] + 1L
			if (at > 1L && is_mark[at - 1L]) next
			if (!(paste(of_kind, seen[of_kind]) %in% hanging)) next
			if (at - 1L <= prefix_width || graphemes[at - 1L] != " ") next
			blank_start <- at - 1L
			while (blank_start - 1L > prefix_width &&
			       graphemes[blank_start - 1L] == " ") {
				blank_start <- blank_start - 1L
			}
			word_end <- blank_start - 1L
			if (word_end <= prefix_width) next
			word_start <- word_end
			while (word_start - 1L > prefix_width &&
			       graphemes[word_start - 1L] != " ") {
				word_start <- word_start - 1L
			}
			word <- graphemes[word_start:word_end]
			if (any(word %in% c(mark_chars, "[", "]"))) next
			cluster_end <- at
			while (cluster_end < n && is_mark[cluster_end + 1L]) {
				cluster_end <- cluster_end + 1L
			}
			# (also at the end of the line: a typed mark never leaves its word, user 27.12.2026 - 'aMIga;|=')
			graphemes[word_start:(at - 1L)] <- c(
				rep(" ", at - blank_start), word)
			changed <- TRUE
		}
		if (changed) lines[k] <- paste(graphemes, collapse = "")
	}
	lines
}

# Which marks of a verbal row hang on a word, read from the text BEFORE the
# widening: the first mark of a cluster that follows talk directly - no
# blank, no pause bracket, no line break mark. Keys "char occurrence".
.main_hanging_marks <- function(ann, mark_chars) {
	lapply(seq_len(nrow(ann)), function(i) {
		if (!isTRUE(ann$is_main[i]) || is.na(ann$text[i])) return(NULL)
		graphemes <- helper_text_graphemes_split(ann$text[i])
		is_mark <- graphemes %in% mark_chars
		if (!any(is_mark)) return(NULL)
		# counted by kind: a mark keeps its key when the row prints another place of its kind in front of it
		marks <- .mark_kind(graphemes[is_mark])
		occurrence <- .running_occurrence(marks)
		position <- which(is_mark)
		first_of_cluster <- position == 1L | !is_mark[pmax(position - 1L, 1L)]
		before <- ifelse(position > 1L, graphemes[pmax(position - 1L, 1L)], " ")
		hangs <- first_of_cluster & position > 1L &
			!stringr::str_detect(before, "^\\s$") &
			!(before %in% c(")", HARD_BREAK_CHAR))
		keys <- paste(marks, occurrence)[hangs]
		attr(keys, "totals") <- table(marks)
		keys
	})
}

# GAT latching across a line break is written on BOTH sides: the line ends
# on "=" and the next one starts with "=" again. The annotation itself
# carries only one, so the second is added here (user rule 2026-08-14).
.duplicate_latch_at_break <- function(lines, prefix_width, width) {
	if (length(lines) < 2L) return(lines)
	for (k in seq_len(length(lines) - 1L)) {
		if (!stringr::str_detect(lines[k], "=$")) next
		body <- substr(lines[k + 1L], prefix_width + 1L, nchar(lines[k + 1L]))
		# Already latched at the start - either directly ("=con") or behind
		# a mark ("#=con"): nothing to add, otherwise "=#=" would grow back
		# after the in-line reduction.
		if (stringr::str_detect(body, "^.?=")) next
		if (is.finite(width) &&
		    length(helper_text_graphemes_split(lines[k + 1L])) >= width) next
		lines[k + 1L] <- paste0(substr(lines[k + 1L], 1L, prefix_width),
		                        "=", body)
	}
	lines
}

# The reserved column becomes the second latch sign; it goes where the line
# begins with a latch sign of its own (directly or behind one mark).
.latch_reserve_resolve <- function(lines, prefix_width) {
	for (k in which(stringr::str_detect(lines, stringr::fixed(LATCH_RESERVE_CHAR)))) {
		body <- substr(lines[k], prefix_width + 2L, nchar(lines[k]))
		lines[k] <- paste0(substr(lines[k], 1L, prefix_width),
		                   if (stringr::str_detect(body, "^.?=")) "" else "=", body)
	}
	stringr::str_remove_all(lines, stringr::fixed(LATCH_RESERVE_CHAR))
}

# The reserved column must not cost more than a word: a row is set without it
# when it leaves a line of nothing but marks (402_009 line 10, a closing mark
# alone) or splits a pause or a comment over two lines (208_005 line 138).
.latch_reserve_harms <- function(lines, prefix_width, marks) {
	if (!any(stringr::str_detect(lines, stringr::fixed(LATCH_RESERVE_CHAR)))) return(FALSE)
	bodies <- stringr::str_remove_all(substring(lines, prefix_width + 1L),
	                                 stringr::fixed(LATCH_RESERVE_CHAR))
	lone <- nzchar(stringr::str_trim(bodies)) & vapply(bodies, function(body) {
		all(helper_text_graphemes_split(body) %in% c(marks, " ", "]"))
	}, logical(1), USE.NAMES = FALSE)
	torn <- stringr::str_count(bodies, stringr::fixed("(")) >
		stringr::str_count(bodies, stringr::fixed(")"))
	any(lone) || any(torn)
}

.collapse_latch_in_lines <- function(lines, anchor_chars) {
	for (k in seq_along(lines)) {
		graphemes <- helper_text_graphemes_split(lines[k])
		drop <- integer(0)
		for (idx in seq_along(graphemes)) {
			if (graphemes[idx] != "=") next
			j <- idx + 1L
			while (j <= length(graphemes) && graphemes[j] %in% anchor_chars) {
				j <- j + 1L
			}
			if (j <= length(graphemes) && graphemes[j] == "=") {
				drop <- c(drop, idx)
			}
		}
		if (length(drop) > 0) {
			lines[k] <- paste(graphemes[-drop], collapse = "")
		}
	}
	lines
}

# ===== RENDERER =====

.layout_empty_placements <- data.frame(char = character(0), occurrence = integer(0),
                                        target_col = integer(0), placed_col = integer(0),
                                        degraded = logical(0), note = character(0))

# Every pass of a call prints all rows again, most of them from the same text and anchors (the last step of a
# pass took a sixth of the time of 58 prints, 28.12.2026). The work reads its arguments, the mode the tokens end
# by and one option, which does not change within a call.
render_annotation_tokens <- function(text, anchors, width, prefix_first,
                                     prefix_cont, arrow_mode, pair_mode,
                                     start_col = NULL, lead_allowed = FALSE,
                                     lead_force = FALSE,
                                     min_description = 10L,
                                     continuation_arrow = 2L,
                                     rect_directives = NULL,
                                     latch_reserve = FALSE, mondada = FALSE) {
	work <- function() {
		.render_annotation_tokens_work(text, anchors, width, prefix_first, prefix_cont, arrow_mode, pair_mode,
			start_col = start_col, lead_allowed = lead_allowed, lead_force = lead_force,
			min_description = min_description, continuation_arrow = continuation_arrow,
			rect_directives = rect_directives, latch_reserve = latch_reserve, mondada = mondada)
	}
	memo <- .PASS$memo
	if (is.null(memo)) return(work())
	key <- paste0("tokens", digest::digest(list(text, anchors, width, prefix_first, prefix_cont, arrow_mode, pair_mode,
		start_col, lead_allowed, lead_force, min_description, continuation_arrow, rect_directives, latch_reserve,
		mondada), algo = "md5"))
	kept <- memo[[key]]
	if (!is.null(kept)) return(kept)
	kept <- work()
	assign(key, kept, envir = memo)
	kept
}

# A row whose first line came out as its latch sign alone ('=' / '=[<<whispering> ah\u00ed esT\u00c1.>]', 5 places at the
# 228, in act of today as well) is set again without the break behind that sign: the bracket then begins at its
# column, and the row above takes the column of the sign.
.render_annotation_tokens_work <- function(text, anchors, width, prefix_first, prefix_cont, ...) {
	result <- .render_annotation_tokens_once(text, anchors, width, prefix_first, prefix_cont, ...)
	if (length(result$lines) > 1L && identical(stringr::str_trim(stringr::str_sub(result$lines[1], nchar(prefix_first) + 1L)), "=")) {
		result <- .render_annotation_tokens_once(text, anchors, width, prefix_first, prefix_cont, ..., lead_latch_whole = TRUE)
	}
	result
}

.render_annotation_tokens_once <- function(text, anchors, width, prefix_first,
                                     prefix_cont, arrow_mode, pair_mode,
                                     start_col = NULL, lead_allowed = FALSE,
                                     lead_force = FALSE,
                                     min_description = 10L,
                                     continuation_arrow = 2L,
                                     rect_directives = NULL,
                                     latch_reserve = FALSE, mondada = FALSE, lead_latch_whole = FALSE) {
	rect_option <- as.integer(getOption("act.layout.rectangle.max.lines", 1L))
	# the first bracket of a row set below its counterpart begins at that column
	bracket_at <- if (!is.null(anchors) && nrow(anchors) > 0 && all(c("char", "target_col") %in% names(anchors))) {
		anchors$target_col[anchors$char == "[" & !is.na(anchors$target_col)]
	} else {
		numeric(0)
	}
	tokens <- tokenize_content(text, whole = width - nchar(prefix_cont),
	                           first_room = if (length(bracket_at) > 0) width - bracket_at[1] + 2L else if (!is.null(start_col)) width - start_col + 1L else width - nchar(prefix_cont), mondada = mondada, lead_latch_whole = lead_latch_whole)
	prefix_first_g <- helper_text_graphemes_split(prefix_first)
	if (!is.null(start_col) && start_col > length(prefix_first_g) + 1L) {
		prefix_first_g <- c(prefix_first_g,
		                    rep(" ", start_col - 1L - length(prefix_first_g)))
	}
	prefix_cont_g  <- helper_text_graphemes_split(prefix_cont)
	prefix_len     <- length(prefix_cont_g)

	state <- new.env(parent = emptyenv())
	state$lines        <- character(0)
	state$line_g       <- prefix_first_g
	state$pending_g    <- character(0)
	state$open_fill    <- NA_character_
	state$open_line    <- NA_integer_
	state$last_anchor_source <- NA_integer_
	state$close_target <- NA_integer_
	state$mm_edge      <- NA_integer_
	state$mm_fill      <- NA_character_
	state$last_anchor_line <- NA_integer_
	state$has_placed_anchor <- FALSE
	state$lead_lines <- integer(0)
	state$hang_lines <- integer(0)
	state$wrap_lines <- integer(0)
	state$pair_rline <- NA_integer_
	state$pair_source <- NA_integer_
	state$pair_tline <- NA_integer_
	state$anchor_rline <- NA_integer_
	state$open_rline <- NA_integer_
	state$desc_col <- NA_integer_
	state$moved_anchors <- list()
	state$has_more <- FALSE
	state$anchor_on_line <- FALSE
	state$at_start     <- TRUE
	state$occ_counter  <- list()
	state$placements   <- list()

	cur_col <- function() length(state$line_g) + 1L

	# While a pair is open and more text follows, the last columns are kept
	# free for the continuation arrow - otherwise a full line has no room
	# left for it (user rule 2026-08-14).
	effective_width <- function() {
		if (!is.finite(width)) return(width)
		# Reserve the FULL arrow ("->"), not just its head: a line ending
		# in a bare ">" reads as if the gesture stopped there (user rule
		# 2026-08-14).
		if (!is.na(state$open_fill) && isTRUE(state$has_more)) {
			return(width - continuation_arrow)
		}
		width
	}

	line_has_content <- function() {
		base_len <- if (length(state$lines) == 0) length(prefix_first_g) else prefix_len
		length(state$line_g) > base_len &&
			!(length(state$line_g) == base_len + 1L &&
			  state$line_g[base_len + 1L] == LATCH_RESERVE_CHAR)
	}

	finalize_line <- function(continued, restart_prefix = FALSE) {
		# Inside a span whose closing mark sits on the SAME line, every
		# wrapped line is filled up to the closing column - the
		# description forms a rectangle whose right edge is the closing
		# mark, and no continuation arrow is added (user rule 2026-08-17).
		mm_filled <- FALSE
		if (continued && !is.na(state$mm_edge) && !is.na(state$mm_fill) &&
		    is.finite(width)) {
			room <- state$mm_edge - length(state$line_g)
			if (room > 0) {
				state$line_g <- c(state$line_g, rep(state$mm_fill, room))
			}
			mm_filled <- TRUE
		}
		if (!mm_filled &&
		    continued && !is.na(state$open_fill) && is.finite(width)) {
			room <- width - length(state$line_g)
			if (room >= 2) {
				last_g <- if (length(state$line_g) > 0) state$line_g[length(state$line_g)] else ""
				if (last_g != ">") {
					# Mondada writes the continuation arrow with a single
					# dash ("->"), never built from the pair fill - a fill of
					# spaces would leave a bare ">" (user comment K0,
					# 2026-08-15).
					state$line_g <- c(state$line_g, "-", ">")
				}
			} else {
				# a row of dots or dashes that fills the line gives its last columns to the arrow: without it the row
				# reads as ended at the edge ("+........" under "; +#(0.5)", 208_032)
				count <- length(state$line_g)
				# (a row of dots longer than the room is cut at the width further down: the arrow has to end there)
				give <- 2L - room
				if (count > give + 1L && state$line_g[count] %in% c(".", ",", "-", "=") &&
				    all(state$line_g[(count - give):count] == state$line_g[count])) {
					state$line_g <- c(state$line_g[seq_len(count - give)], "-", ">")
				}
			}
		}
		latched <- latch_reserve && continued && is.finite(width) &&
			length(state$line_g) > 0L && state$line_g[length(state$line_g)] == "="
		state$lines <- c(state$lines, paste(state$line_g, collapse = ""))
		state$anchor_on_line <- FALSE
		# A layer row that is distributed over several main lines repeats
		# its tier label on every new main line - otherwise the continuation
		# lines lose their speaker/tier attribution once interleaved
		# (F7, 2026-08-13).
		state$line_g <- if (restart_prefix) {
			c(prefix_first_g[seq_len(min(length(prefix_first_g),
			                             length(prefix_cont_g)))],
			  rep(" ", max(0L, length(prefix_cont_g) - length(prefix_first_g))))
		} else {
			prefix_cont_g
		}
		# the wrap counts the column of the second latch sign: added afterwards it
		# found no room in a full line and was left out (13 places in 114 prints)
		if (latched) state$line_g <- c(state$line_g, LATCH_RESERVE_CHAR)
		state$pending_g <- character(0)
	}

	write_graphemes <- function(g) {
		state$line_g <- c(state$line_g, g)
	}

	next_occurrence <- function(char) {
		n <- state$occ_counter[[char]]
		if (is.null(n)) n <- 0L
		state$occ_counter[[char]] <- n + 1L
		n + 1L
	}

	anchor_lookup <- function(char, occurrence) {
		if (is.null(anchors) || nrow(anchors) == 0) return(NULL)
		hit <- which(anchors$char == char & anchors$occurrence == occurrence)
		if (length(hit) == 0) return(NULL)
		anchors[hit[1], , drop = FALSE]
	}

	record_placement <- function(anchor, placed_col, degraded, note) {
		state$placements[[length(state$placements) + 1]] <- data.frame(
			char = anchor$char, occurrence = anchor$occurrence,
			target_col = anchor$target_col, placed_col = placed_col,
			degraded = degraded, note = note
		)
	}

	# The rendered line of the last placed mark and, for an opening mark, the
	# column of the first letter of its description: a rest hangs under it.
	note_anchor_line <- function(anchor, placed_col, last_in_token) {
		# A description that opened under this printed verbal line and closes under it one row further down stands
		# on two rows (rule i asks the verbal line about it). A description that began without a verbal mark of its
		# own, or under another verbal line, is not counted.
		if (pair_mode && anchor$type %in% c("close", "both") && !is.na(state$pair_rline) &&
		    length(state$lines) + 1L > state$pair_rline &&
		    isTRUE(anchor$source_row == state$pair_source) && isTRUE(anchor$target_line == state$pair_tline)) {
			state$wrap_lines <- c(state$wrap_lines, length(state$lines) + 1L)
		}
		if (anchor$type %in% c("close", "both")) state$pair_rline <- NA_integer_
		if (anchor$type %in% c("open", "both")) {
			state$pair_rline <- length(state$lines) + 1L
			state$pair_source <- anchor$source_row
			state$pair_tline <- anchor$target_line
		}
		state$anchor_rline <- length(state$lines) + 1L
		if (anchor$type %in% c("open", "both")) {
			state$open_rline <- state$anchor_rline
			state$desc_col <- placed_col + 1L + as.integer(isTRUE(last_in_token))
		}
	}

	# Decision A (user 09.12.2026, replaces the room in front of the mark,
	# rule 5.4): the rest of a description whose closing mark begins its
	# printed verbal line stays in the block above, on rows right below the
	# description under its first letter, the last one ending in "->"; the
	# mark then stands at its column with nothing in front of it. 5.4 moved
	# the verbal line right instead, and a block began with blanks (402_009).
	# TRUE when the token was written that way.
	hang_rest <- function(token_g, offsets, token_anchors, primary_idx) {
		primary <- token_anchors[primary_idx, , drop = FALSE]
		split_at <- offsets[primary_idx]
		if (is.na(state$anchor_rline) || is.na(state$last_anchor_line) ||
		    is.na(primary$target_line) || is.na(primary$source_row) ||
		    any(!is.na(token_anchors$target_col) & offsets < split_at)) {
			return(FALSE)
		}
		same_source <- isTRUE(primary$source_row == state$last_anchor_source)
		steps <- if (same_source) primary$target_line - state$last_anchor_line else 1L
		if (steps < 1L) return(FALSE)
		# the lines the interleaver gives the block of the mark: each line
		# without a mark one block further, a description from another row
		# all of them (K4)
		first_rest <- state$anchor_rline + steps
		n_done <- length(state$lines)
		rest_rows <- if (first_rest <= n_done) {
			setdiff(first_rest:n_done, state$hang_lines)
		} else {
			integer(0)
		}
		current_rest <- n_done + 1L >= first_rest && line_has_content()
		head_g <- token_g[seq_len(split_at - 1L)]
		if (length(rest_rows) == 0L && !current_rest) {
			# only the text glued to the mark: it stays up behind the
			# description, or in front of the mark where it fits there
			if (length(head_g) == 0L) return(FALSE)
			up <- line_has_content() && cur_col() + length(state$pending_g) +
				length(head_g) - 1L + continuation_arrow <= width
			front <- prefix_len + length(head_g) < primary$target_col
			if (up || front) return(FALSE)
		}
		body_of <- function(line_g) {
			body <- paste(line_g[seq_along(line_g) > prefix_len], collapse = "")
			stringr::str_trim(sub("->$", "", sub("\\s+$", "", body)))
		}
		pieces <- vapply(state$lines[rest_rows], function(line) {
			body_of(helper_text_graphemes_split(line))
		}, character(1), USE.NAMES = FALSE)
		if (current_rest) pieces <- c(pieces, body_of(state$line_g))
		if (length(head_g) > 0L) pieces <- c(pieces, paste(head_g, collapse = ""))
		words <- stringr::str_split(stringr::str_squish(paste(pieces, collapse = " ")), " ")[[1]]
		words <- words[nzchar(words)]
		# dots or commas are a fill the print squeezes, never a rest (208_032)
		if (length(words) == 0L ||
		    !stringr::str_detect(paste(words, collapse = ""), "[\\p{L}\\p{N}]")) {
			return(FALSE)
		}
		kept <- if (length(rest_rows) > 0L) {
			rest_rows[1] - 1L
		} else if (current_rest || !line_has_content()) {
			n_done
		} else {
			n_done + 1L
		}
		if (kept < 1L) return(FALSE)
		word_lengths <- vapply(words, function(w) length(helper_text_graphemes_split(w)),
		                       integer(1), USE.NAMES = FALSE)
		hang_col <- if (identical(kept, state$open_rline) && !is.na(state$desc_col)) {
			state$desc_col
		} else {
			prefix_len + 1L
		}
		# a rest of more than one row under a description far right stood as a
		# column of single words (206_003): it wraps from the left edge
		if (hang_col + sum(word_lengths) + length(word_lengths) - 2L >
		    width - continuation_arrow) {
			hang_col <- prefix_len + 1L
		}
		if (kept <= n_done) {
			state$lines <- state$lines[seq_len(kept)]
			state$lead_lines <- state$lead_lines[state$lead_lines <= kept]
			state$pending_g <- character(0)
			state$anchor_on_line <- FALSE
		} else {
			finalize_line(continued = TRUE)
		}
		hang_start <- c(prefix_cont_g, rep(" ", max(0L, hang_col - 1L - prefix_len)))
		state$line_g <- hang_start
		row_empty <- TRUE
		for (w in seq_along(words)) {
			if (!row_empty && length(state$line_g) + 1L + word_lengths[w] >
			    width - continuation_arrow) {
				state$hang_lines <- c(state$hang_lines, length(state$lines) + 1L)
				finalize_line(continued = TRUE)
				state$line_g <- hang_start
				row_empty <- TRUE
			}
			write_graphemes(c(if (!row_empty) " ", helper_text_graphemes_split(words[w])))
			row_empty <- FALSE
		}
		state$hang_lines <- c(state$hang_lines, length(state$lines) + 1L)
		finalize_line(continued = TRUE, restart_prefix = TRUE)
		state$at_start <- FALSE
		tail_keep <- offsets >= split_at
		tail_anchors <- token_anchors[tail_keep, , drop = FALSE]
		tail_anchors$offset <- offsets[tail_keep] - split_at + 1L
		emit_anchor_token(token_g[split_at:length(token_g)], tail_anchors)
		TRUE
	}

	update_pair_state <- function(anchor_type, occurrence_after = NA,
	                              char_after = NA) {
		if (!pair_mode) return(invisible(NULL))
		if (anchor_type %in% c("open", "both")) {
			state$open_fill <- state$pair_fill
			state$open_line <- length(state$lines) + 1L
			# Column of the NEXT closing anchor ON THE SAME target line:
			# while the pair is open the plain text must not run past it -
			# the description breaks there and every wrapped line is
			# filled up to that column, so the description forms a
			# rectangle whose right edge is the closing mark
			# (user rules 2026-08-17).
			state$close_target <- NA_integer_
			state$mm_edge <- NA_integer_
			state$mm_fill <- NA_character_
			if (!is.null(anchors) && nrow(anchors) > 0 && !is.na(occurrence_after)) {
				own <- which(anchors$char == char_after &
				             anchors$occurrence == occurrence_after)
				if (length(own) == 0) {
					own <- which(anchors$occurrence == occurrence_after)
				}
				own_line <- if (length(own) > 0) anchors$target_line[own[1]] else NA
				own_col <- if (length(own) > 0) anchors$target_col[own[1]] else NA
				later <- if (length(own) > 0) {
					seq_len(nrow(anchors)) > own[1]
				} else {
					anchors$occurrence > occurrence_after
				}
				nxt <- which(later & anchors$type == "close" &
				             !is.na(anchors$target_col) &
				             (is.na(own_line) | is.na(anchors$target_line) |
				              anchors$target_line == own_line))
				# The rectangle is an EMERGENCY layout and stays flat: it
				# forms only when the description fits into the allowed
				# line count (opening line plus full lines; the closing
				# line carries the last word). The cap comes from a manual
				# directive for THIS segment, otherwise from the option
				# act.layout.rectangle.max.lines (0 and 1 = automatic
				# off, N = automatic up to N lines; a sign holds with every value). Manual directives skip
				# the min_description threshold; longer descriptions keep
				# the full line width (user decisions 2026-08-17 and
				# 2026-08-19, PLAN_rectangle).
				directive_cap <- NA_integer_
				if (!is.null(rect_directives) && length(nxt) > 0 &&
				    nrow(rect_directives) > 0) {
					hit_directive <- which(
						rect_directives$char == anchors$char[nxt[1]] &
						rect_directives$occurrence == anchors$occurrence[nxt[1]])
					if (length(hit_directive) > 0) {
						directive_cap <- rect_directives$max_lines[
							hit_directive[length(hit_directive)]]
					}
				}
				rect_cap <- if (!is.na(directive_cap)) {
					directive_cap
				} else if (rect_option >= 2L) {
					rect_option
				} else {
					0L
				}
				if (length(nxt) > 0 && rect_cap >= 2L &&
				    (!is.na(directive_cap) ||
				     anchors$target_col[nxt[1]] - prefix_len >=
				    	min_description)) {
					close_col <- anchors$target_col[nxt[1]]
					graphemes_text <- helper_text_graphemes_split(text)
					open_index <- .mark_place(graphemes_text,
						anchors$char[own[1]], anchors$occurrence[own[1]])
					close_index <- .mark_place(graphemes_text,
						anchors$char[nxt[1]], anchors$occurrence[nxt[1]])
					description_length <- if (!is.na(open_index) &&
					                          !is.na(close_index)) {
						close_index - open_index - 1L
					} else {
						NA_integer_
					}
					room_first <- close_col -
						(if (!is.na(own_col)) own_col else prefix_len) - 1L
					room_full <- close_col - prefix_len - 1L
					if (!is.na(description_length) &&
					    description_length <=
					    	room_first + (rect_cap - 1L) * room_full) {
						state$close_target <- close_col
						state$mm_edge <- close_col
						state$mm_fill <- state$pair_fill
					}
				}
			}
		} else if (anchor_type == "close") {
			state$open_fill <- NA_character_
			state$open_line <- NA_integer_
			state$close_target <- NA_integer_
			state$mm_edge <- NA_integer_
			state$mm_fill <- NA_character_
		}
		invisible(NULL)
	}

	state$pair_fill <- if (!is.null(anchors) && nrow(anchors) > 0 &&
	                       !is.null(anchors$pair_fill)) {
		anchors$pair_fill[1]
	} else {
		"-"
	}

	anchor_chars <- if (!is.null(anchors) && nrow(anchors) > 0) {
		unique(anchors$char)
	} else {
		character(0)
	}

	emit_plain <- function(token_g) {
		if (!state$at_start && !line_has_content()) {
			state$pending_g <- character(0)
		}
		p <- length(state$pending_g)
		w <- length(token_g)
		if (state$at_start) {
			write_graphemes(state$pending_g)
			state$pending_g <- character(0)
			write_graphemes(token_g)
		} else if ((cur_col() + p + w - 1L <= effective_width() ||
		            !line_has_content()) &&
		           !(line_has_content() &&
		             !is.na(state$open_fill) && !is.na(state$close_target) &&
		             cur_col() + p + w - 1L >= state$close_target &&
		             prefix_len + w < state$close_target)) {
			write_graphemes(state$pending_g)
			state$pending_g <- character(0)
			write_graphemes(token_g)
		} else {
			finalize_line(continued = TRUE)
			write_graphemes(token_g)
		}
		state$at_start <- FALSE
	}

	emit_anchor_token <- function(token_g, token_anchors) {
		if (!state$at_start && !line_has_content()) {
			state$pending_g <- character(0)
		}
		primary_idx <- which(!is.na(token_anchors$target_col))[1]
		if (is.na(primary_idx)) {
			# A description whose start has no verbal mark (the seam of two actions that the talk does not mark) and
			# that does not fit in front of its closing mark on this row begins a row of its own, where it ends at
			# that mark: begun here, it broke after two words and its rest stood left of its start (205_016).
			if (pair_mode && is.finite(width) && line_has_content() && isTRUE(state$anchor_on_line) &&
			    nrow(token_anchors) == 1L && token_anchors$type[1] %in% c("open", "both") && token_anchors$offset[1] == 1L) {
				own <- which(anchors$char == token_anchors$char[1] & anchors$occurrence == token_anchors$occurrence[1])[1]
				nxt <- if (is.na(own) || own >= nrow(anchors)) NA_integer_ else own + 1L
				if (!is.na(nxt) && identical(anchors$type[nxt], "close") && !is.na(anchors$target_col[nxt]) &&
				    isTRUE(anchors$source_row[nxt] == state$last_anchor_source) &&
				    isTRUE(anchors$target_line[nxt] == state$last_anchor_line)) {
					graphemes_text <- helper_text_graphemes_split(text)
					from <- .mark_place(graphemes_text, anchors$char[own], anchors$occurrence[own])
					to <- .mark_place(graphemes_text, anchors$char[nxt], anchors$occurrence[nxt])
					needed <- if (is.na(from) || is.na(to)) NA_integer_ else to - from
					if (!is.na(needed) && cur_col() + length(state$pending_g) + needed > anchors$target_col[nxt] &&
					    prefix_len + 1L + needed <= anchors$target_col[nxt]) {
						finalize_line(continued = TRUE)
					}
				}
			}
			# what such a mark opens or closes has no place in the verbal line to be measured from
			if (pair_mode) state$pair_rline <- NA_integer_
			for (k in seq_len(nrow(token_anchors))) {
				update_pair_state(token_anchors$type[k],
				                  token_anchors$occurrence[k],
				                  token_anchors$char[k])
			}
			emit_plain(token_g)
			return(invisible(NULL))
		}
		primary <- token_anchors[primary_idx, , drop = FALSE]

		token_str <- paste(token_g, collapse = "")
		arrow_match <- stringr::str_match(token_str, "^([-=]*)(>+)")
		arrow_lead <- !is.na(arrow_match[1, 1]) &&
			primary$offset == (nchar(arrow_match[1, 2]) +
			                   nchar(arrow_match[1, 3]) + 1L)
		fill_char <- if (arrow_lead) {
			if (identical(arrow_mode, "space")) " " else {
				if (nchar(arrow_match[1, 2]) > 0) substr(arrow_match[1, 2], 1, 1) else "-"
			}
		} else {
			primary$fill_before
		}
		if (is.na(fill_char) || fill_char == "") fill_char <- " "

		expansion <- expand_token_internally(token_g, token_anchors, primary_idx)
		token_g   <- expansion$graphemes
		offsets   <- expansion$offsets

		phase_inside <- !arrow_lead && !identical(fill_char, " ")

		assemble <- function(start_col) {
			tg <- token_g
			off <- offsets
			if (phase_inside) {
				n_insert <- primary$target_col - (start_col + off[primary_idx] - 1L)
				if (n_insert < 0) return(NULL)
				if (n_insert > 0) {
					# Pure fill, never an arrowhead: in front of a closing
					# symbol the line ends in fill characters - ">" belongs
					# only to a line-end continuation arrow (user comment K3,
					# 2026-08-15).
					run <- rep(fill_char, n_insert)
					insert_at <- off[primary_idx] - 1L
					tg <- append(tg, run, after = insert_at)
					shift <- off >= off[primary_idx]
					off[shift] <- off[shift] + n_insert
				}
				list(tg = tg, off = off, pad = 0L)
			} else {
				pad <- primary$target_col - (off[primary_idx] - 1L) - start_col
				if (pad < 0) return(NULL)
				list(tg = tg, off = off, pad = pad)
			}
		}

		p <- length(state$pending_g)
		placed_plan <- assemble(cur_col() + p)
		# a closing mark ends the description on this line: it needs no room
		# for "->" ("%arms bd%" in the last column, 706_002, 08.12.2026)
		limit <- if (identical(primary$type, "close")) width else effective_width()
		fits <- !is.null(placed_plan) && (!is.finite(width) ||
			(cur_col() + p + placed_plan$pad + length(placed_plan$tg) - 1L) <=
				limit)
		# F6 (2026-08-13): a rendered layer line must belong to exactly ONE
		# line of its main - that is what the interleaver distributes. When
		# the targeted main line changes, force the line-break path (which
		# also runs the F4 split when the anchor sits left of the text).
		# Only break when this line already carries a symbol of the previous
		# main line. A line holding nothing but continuation text belongs to
		# the new block anyway, so breaking would strand a word on its own
		# ("the" / "left..." instead of "the left...", user rule 2026-08-14).
		line_changed <- identical(primary$domain, "multimodal") &&
			!is.na(primary$target_line) && !is.na(state$last_anchor_line) &&
			primary$target_line != state$last_anchor_line &&
			isTRUE(state$anchor_on_line)
		# The line of another verbal ROW is another line as well (gat: one
		# row per annotation, each with a line 1). Without this the closing
		# mark of an action that ends in a later annotation was printed in
		# the opening line, at the column of its partner further down, and
		# no arrow said that the action goes on (user rule 2026-12-01).
		if (!line_changed && identical(primary$domain, "multimodal") &&
		    isTRUE(state$anchor_on_line) && !is.na(primary$source_row) &&
		    !is.na(state$last_anchor_source) &&
		    primary$source_row != state$last_anchor_source) {
			line_changed <- TRUE
		}
		# F8: description of a gesture that started before this verbal
		# annotation goes on a line ABOVE it - so the first anchor of such
		# a row must take the split path, not the degrade path.
		lead_split <- lead_allowed && length(state$lines) == 0L &&
			!state$has_placed_anchor && offsets[primary_idx] > 1L

		if (pair_mode && isTRUE(primary$line_start) && !is.na(state$open_fill) &&
		    is.finite(width) && !lead_split &&
		    !(!is.null(placed_plan) && fits && !line_changed) &&
		    hang_rest(token_g, offsets, token_anchors, primary_idx)) {
			return(invisible(NULL))
		}

		if (!is.null(placed_plan) && fits && !line_changed &&
		    !(lead_split && lead_force)) {
			# When the anchor sits so close to the right edge that hardly any
			# description fits behind it, only the symbol stays on this line
			# and the description starts in the next block (user rule
			# 2026-08-14).
			# A gap in front of the symbol continues a preceding fill run
			# of dots or commas instead of falling back to spaces (user
			# comments K10/K15, 2026-08-15).
			pad_char <- fill_char
			if (identical(pad_char, " ")) {
				tail_g <- c(state$line_g, state$pending_g)
				tail_g <- tail_g[tail_g != " "]
				last <- if (length(tail_g)) tail_g[length(tail_g)] else ""
				if (last %in% c(".", ",") && length(tail_g) >= 2 &&
				    tail_g[length(tail_g) - 1L] == last) {
					pad_char <- last
					state$pending_g[state$pending_g == " "] <- pad_char
				}
			}
			write_graphemes(state$pending_g)
			state$pending_g <- character(0)
			if (placed_plan$pad > 0) {
				write_graphemes(rep(pad_char, placed_plan$pad))
			}
		} else if (is.null(placed_plan) && primary$domain == "multimodal" &&
		           !lead_split &&
		           (is.na(primary$source_row) ||
		            is.na(state$last_anchor_source) ||
		            primary$source_row == state$last_anchor_source) &&
		           (is.na(primary$target_line) ||
		            is.na(state$last_anchor_line) ||
		            primary$target_line == state$last_anchor_line) &&
		           is.null(assemble(prefix_len + 1L))) {
			# Degrading is the LAST resort: only when the target column is
			# unreachable even on a fresh line (description denser than
			# its span, e.g. marks two columns apart). Otherwise the token
			# splits below so the symbol reaches its column exactly
			# (user mock-up 2026-08-17).
			record_placement(primary, cur_col() + p + offsets[primary_idx] - 1L,
			                 TRUE, "target_before_current_col")
			for (k in seq_len(nrow(token_anchors))) {
				update_pair_state(token_anchors$type[k],
				                  token_anchors$occurrence[k],
				                  token_anchors$char[k])
			}
			emit_plain(token_g)
			return(invisible(NULL))
		} else {
			# The description is longer than its span: it wraps early so
			# the closing symbol still reaches its column. Always noted in
			# the report (user decision 2026-08-17).
			if (is.null(placed_plan) && !line_changed &&
			    identical(primary$domain, "multimodal")) {
				record_placement(primary, primary$target_col, FALSE,
				                 "wrapped_to_span")
			}
			# F4 (user GO 2026-08-13): the anchor may be unreachable on a
			# fresh line because token text precedes it (e.g. "RL|" whose
			# "|" must sit left of column 3). Split the token at the anchor:
			# the leading text stays on the current line, the new line then
			# starts with fill up to the target column.
			split_at <- offsets[primary_idx]
			leading_anchor <- any(!is.na(token_anchors$target_col) &
			                      offsets < split_at)
			# Split also when the break is forced by a BLOCK change: the text
			# in front of the symbol stays up here if it still fits together
			# with the continuation arrow (user rule 2026-08-14).
			# Split whenever the whole token would have to move down but the
			# text IN FRONT of the anchor still fits up here (with room for
			# the continuation arrow). Keeps the description together
			# instead of spreading it over an extra line - user comment K1
			# on 702, 2026-08-14.
			split_for_block <- line_has_content() && split_at > 1L &&
				(!is.finite(width) ||
				 (cur_col() + length(state$pending_g) + (split_at - 1L) - 1L +
				  continuation_arrow) <= width)
			if (split_at > 1L && !leading_anchor &&
			    (is.null(assemble(prefix_len + 1L)) || split_for_block) &&
			    (line_has_content() || lead_split)) {
				head_g <- token_g[seq_len(split_at - 1L)]
				tail_g <- token_g[split_at:length(token_g)]
				# The text staying up here must leave room for the
				# continuation arrow as well - and inside a description
				# rectangle it must not cross the closing column either
				# (user rule 2026-08-17).
				room <- !is.finite(width) ||
					(cur_col() + length(state$pending_g) +
					 length(head_g) - 1L) <= effective_width()
				if (room && !is.na(state$mm_edge) &&
				    (cur_col() + length(state$pending_g) +
				     length(head_g) - 1L) > state$mm_edge) {
					room <- FALSE
				}
				if (room) {
					write_graphemes(state$pending_g)
					state$pending_g <- character(0)
					write_graphemes(head_g)
					state$at_start <- FALSE
					if (lead_split) {
						state$lead_lines <- c(state$lead_lines,
						                      length(state$lines) + 1L)
						# The gesture continues into the verbal line below,
						# so the lead line ends with a continuation arrow.
						if (is.finite(width)) {
							room <- width - length(state$line_g)
							if (room >= 2L) {
								write_graphemes(c(rep(fill_char, room - 2L),
								                  "-", ">"))
							}
						}
					}
					tail_keep <- offsets >= split_at
					tail_anchors <- token_anchors[tail_keep, , drop = FALSE]
					tail_anchors$offset <- offsets[tail_keep] - split_at + 1L
					finalize_line(continued = TRUE,
					              restart_prefix = line_changed || lead_split)
					emit_anchor_token(tail_g, tail_anchors)
					return(invisible(NULL))
				}
			}
			if (line_has_content()) {
				finalize_line(continued = TRUE, restart_prefix = line_changed)
			}
			state$pending_g <- character(0)
			# (the column of the second latch sign stands on the new line already: the bracket under its partner stood one
			# column right of it, 204_008 '=     [llegamos re temPR]Ano;' under '[gamos temPRAno-  ]')
			reserved <- as.integer(length(state$line_g) > 0L && state$line_g[length(state$line_g)] == LATCH_RESERVE_CHAR)
			placed_plan <- assemble(prefix_len + 1L + reserved)
			if (is.null(placed_plan)) {
				placed_plan <- list(tg = token_g, off = offsets, pad = 0L)
				record_placement(primary,
				                 prefix_len + offsets[primary_idx],
				                 TRUE, "target_within_prefix")
			}
			if (placed_plan$pad > 0) {
				write_graphemes(rep(fill_char, placed_plan$pad))
			}
		}

		token_g <- placed_plan$tg
		offsets <- placed_plan$off
		token_start <- cur_col()

		# When the anchor sits so close to the right edge that hardly any
		# description fits behind it, only the symbol stays on this line and
		# the description starts in the next block (user rule 2026-08-14).
		anchor_col <- token_start + offsets[primary_idx] - 1L
		tail_length <- length(token_g) - offsets[primary_idx]
		# The layer keeps its normal word wrap: symbol stays at its column,
		# the description runs on into the next block. Room is made in the
		# VERBAL line instead (see apply_main_break_hints), so nothing has
		# to be pushed around here. Only a symbol with literally no space
		# behind it takes the whole annotation along (user decision C,
		# 2026-08-14).
		if (identical(primary$domain, "multimodal") && tail_length > 0 &&
		    !identical(primary$type, "point") &&
		    is.finite(width) && ((width - anchor_col) < 2L || isTRUE(state$break_typed)) &&
		    all(is.na(token_anchors$target_col) |
		        offsets <= offsets[primary_idx])) {
			if (isTRUE(state$break_typed) && offsets[primary_idx] > 1L && all(token_g[seq_len(offsets[primary_idx] - 1L)] == fill_char)) {
				drop <- offsets[primary_idx] - 1L; token_g <- token_g[-seq_len(drop)]; offsets <- offsets - drop
			}
			if (line_has_content()) {
				finalize_line(continued = FALSE, restart_prefix = TRUE)
			}
			for (k in seq_len(nrow(token_anchors))) {
				anchor_k <- token_anchors[k, , drop = FALSE]
				if (!is.na(anchor_k$target_col)) {
					state$moved_anchors[[length(state$moved_anchors) + 1]] <-
						data.frame(char = anchor_k$char,
						           occurrence = anchor_k$occurrence)
					record_placement(anchor_k,
					                 cur_col() + offsets[k] - 1L,
					                 FALSE, "moved_to_next_line")
					state$has_placed_anchor <- TRUE
				state$anchor_on_line <- TRUE
					note_anchor_line(anchor_k, cur_col() + offsets[k] - 1L,
					                 offsets[k] == length(token_g))
					if (!is.na(anchor_k$source_row)) {
						state$last_anchor_source <- anchor_k$source_row
					}
					if (!is.na(anchor_k$target_line)) {
						state$last_anchor_line <- anchor_k$target_line + 1L
					}
				}
				update_pair_state(anchor_k$type, anchor_k$occurrence,
				                  anchor_k$char)
			}
			emit_plain(token_g)
			return(invisible(NULL))
		}

		write_graphemes(token_g)
		state$at_start <- FALSE

		for (k in seq_len(nrow(token_anchors))) {
			anchor_k <- token_anchors[k, , drop = FALSE]
			placed <- token_start + offsets[k] - 1L
			if (!is.na(anchor_k$target_col)) {
				already <- vapply(state$placements, function(pl) {
					pl$char == anchor_k$char && pl$occurrence == anchor_k$occurrence
				}, logical(1))
				if (!any(already)) {
					degraded <- placed != anchor_k$target_col
					record_placement(anchor_k, placed, degraded,
					                 if (degraded) "not_at_target" else "")
				}
				state$has_placed_anchor <- TRUE
				state$anchor_on_line <- TRUE
				note_anchor_line(anchor_k, placed, offsets[k] == length(token_g))
				if (!is.na(anchor_k$source_row)) {
					state$last_anchor_source <- anchor_k$source_row
				}
				if (!is.na(anchor_k$target_line)) {
					state$last_anchor_line <- anchor_k$target_line
				}
			}
			update_pair_state(anchor_k$type, anchor_k$occurrence,
			                  anchor_k$char)
		}
		invisible(NULL)
	}

	for (token_index in seq_along(tokens)) {
		token <- tokens[[token_index]]
		state$has_more <- token_index < length(tokens)
		if (token$type == "break") {
			state$break_typed <- TRUE
			if (line_has_content() || length(state$lines) > 0) {
				finalize_line(continued = TRUE)
			}
			state$at_start <- FALSE
		} else if (token$type == "space") {
			state$pending_g <- c(state$pending_g, token$graphemes)
		} else {
			token_anchor_rows <- list()
			offsets <- integer(0)
			for (g_idx in seq_along(token$graphemes)) {
				g <- token$graphemes[g_idx]
				if (g %in% anchor_chars) {
					occ <- next_occurrence(g)
					hit <- anchor_lookup(g, occ)
					if (!is.null(hit)) {
						hit$offset <- g_idx
						token_anchor_rows[[length(token_anchor_rows) + 1]] <- hit
					}
				}
			}
			if (length(token_anchor_rows) > 0) {
				token_anchors <- do.call(rbind, token_anchors_list <- token_anchor_rows)
				targeted <- !is.na(token_anchors$target_col)
				sources <- unique(paste(token_anchors$source_row[targeted],
				                        token_anchors$target_line[targeted]))
				sources <- sources[!is.na(sources)]
				if (nrow(token_anchors) > 1 && length(sources) > 1) {
					segment_start <- 1L
					ordered <- order(token_anchors$offset)
					for (a_idx in seq_along(ordered)) {
						anchor_row <- token_anchors[ordered[a_idx], , drop = FALSE]
						next_anchor <- if (a_idx < length(ordered)) {
							token_anchors[ordered[a_idx + 1L], , drop = FALSE]
						} else {
							NULL
						}
						split_here <- !is.null(next_anchor) &&
							!is.na(anchor_row$source_row) &&
							!is.na(next_anchor$source_row) &&
							(anchor_row$source_row != next_anchor$source_row ||
							 (!is.na(anchor_row$target_line) &&
							  !is.na(next_anchor$target_line) &&
							  anchor_row$target_line != next_anchor$target_line))
						if (split_here || is.null(next_anchor)) {
							segment_end <- if (is.null(next_anchor)) {
								length(token$graphemes)
							} else {
								anchor_row$offset
							}
							seg_graphemes <- token$graphemes[segment_start:segment_end]
							seg_anchors <- token_anchors[
								token_anchors$offset >= segment_start &
								token_anchors$offset <= segment_end, , drop = FALSE]
							seg_anchors$offset <- seg_anchors$offset - segment_start + 1L
							emit_anchor_token(seg_graphemes, seg_anchors)
							segment_start <- segment_end + 1L
							if (is.null(next_anchor)) break
						}
					}
				} else {
					emit_anchor_token(token$graphemes, token_anchors)
				}
			} else {
				emit_plain(token$graphemes)
			}
			state$break_typed <- FALSE
		}
	}
	finalize_line(continued = FALSE)

	lines <- sub("\\s+$", "", state$lines)
	# A line counts as empty when nothing but the prefix is on it - the
	# prefix itself (tier label) is not content.
	bodies <- substr(lines, prefix_len + 1L, nchar(lines))
	keep <- !stringr::str_detect(bodies, "^\\s*$")
	if (!any(keep)) keep[1] <- TRUE
	if (!keep[1] && length(lines) > 1) {
		first_keep <- which(keep)[1]
		body <- substr(lines[first_keep], prefix_len + 1L, nchar(lines[first_keep]))
		lines[first_keep] <- paste0(prefix_first, body)
	}
	lead_lines <- if (length(state$lead_lines) > 0) {
		match(state$lead_lines[keep[state$lead_lines]], which(keep))
	} else {
		integer(0)
	}
	hang_lines <- if (length(state$hang_lines) > 0) {
		match(state$hang_lines[keep[state$hang_lines]], which(keep))
	} else {
		integer(0)
	}
	wrap_lines <- if (length(state$wrap_lines) > 0) {
		in_range <- state$wrap_lines[state$wrap_lines <= length(keep)]
		match(in_range[keep[in_range]], which(keep))
	} else {
		integer(0)
	}
	lines <- lines[keep]

	placements <- if (length(state$placements) > 0) {
		do.call(rbind, state$placements)
	} else {
		.layout_empty_placements
	}
	list(lines = lines, placements = placements, lead_lines = lead_lines,
	     hang_lines = hang_lines, wrap_lines = wrap_lines[!is.na(wrap_lines)],
	     moved_anchors = if (length(state$moved_anchors) > 0) do.call(rbind, state$moved_anchors) else NULL)
}

# ===== INTERNAL TOKEN EXPANSION (multi-anchor tokens) =====

expand_token_internally <- function(token_g, token_anchors, primary_idx) {
	offsets <- token_anchors$offset
	if (nrow(token_anchors) <= 1) {
		return(list(graphemes = token_g, offsets = offsets))
	}
	primary <- token_anchors[primary_idx, , drop = FALSE]
	base_col_of_offset1 <- NA_integer_
	if (!is.na(primary$target_col)) {
		base_col_of_offset1 <- primary$target_col - (offsets[primary_idx] - 1L)
	}
	if (is.na(base_col_of_offset1)) {
		return(list(graphemes = token_g, offsets = offsets))
	}
	k_order <- order(offsets)
	for (k in k_order) {
		if (k == primary_idx) next
		target_k <- token_anchors$target_col[k]
		if (is.na(target_k)) next
		projected <- base_col_of_offset1 + offsets[k] - 1L
		if (target_k > projected) {
			n_insert <- target_k - projected
			fill_k <- token_anchors$fill_before[k]
			if (is.na(fill_k) || fill_k == "") fill_k <- " "
			insert_at <- offsets[k] - 1L
			token_g <- append(token_g, rep(fill_k, n_insert), after = insert_at)
			shift <- offsets >= offsets[k]
			offsets[shift] <- offsets[shift] + n_insert
		}
	}
	list(graphemes = token_g, offsets = offsets)
}

# ===== CLOSE-BRACKET POST-PASS (verbal pairs) =====
# After wrapping, equal segment lengths no longer guarantee equal closing
# columns. Three ways to move a "]" into its partner column: a "]" alone on
# its continuation line shifts freely; interna fill directly in front of a
# trailing "]" can shrink; a continuation line whose only bracket is this
# "]" can be indented as a whole. The smallest column every member can
# reach wins (user comment 205_005 K1, 2026-08-16).

align_close_bracket_lines <- function(ann, rendered_lines, pairs,
                                      text_body_width = Inf) {
	if (nrow(pairs) == 0) return(rendered_lines)

	node_i <- paste(pairs$i_row, pairs$i_occurrence)
	node_j <- paste(pairs$j_row, pairs$j_occurrence)
	nodes <- unique(c(node_i, node_j))
	label <- stats::setNames(seq_along(nodes), nodes)
	changed <- TRUE
	while (changed) {
		changed <- FALSE
		for (p in seq_len(nrow(pairs))) {
			a <- label[[node_i[p]]]
			b <- label[[node_j[p]]]
			if (a != b) {
				label[label == max(a, b)] <- min(a, b)
				changed <- TRUE
			}
		}
	}

	for (component in unique(label)) {
		component_nodes <- names(label)[label == component]
		members <- list()
		for (node in component_nodes) {
			parts <- strsplit(node, " ")[[1]]
			row <- as.integer(parts[1])
			occurrence <- as.integer(parts[2])
			if (is.null(rendered_lines[[row]])) next
			pos <- close_bracket_position(ann$text[row], occurrence,
			                              rendered_lines[[row]])
			if (!is.null(pos)) {
				members[[length(members) + 1]] <- c(list(row = row), pos)
			}
		}
		if (length(members) < 2) next

		cols  <- vapply(members, function(m) m$col, integer(1))
		if (length(unique(cols)) == 1) next

		# reachable column range per member
		ranges <- lapply(members, function(m) {
			line <- rendered_lines[[m$row]][m$line]
			prefix_len <- nchar(ann$prefix_cont[m$row])
			if (isTRUE(m$alone)) {
				return(c(prefix_len + 1L, Inf))
			}
			if (isTRUE(m$at_end) && (m$trail_fill > 0L || m$line > 1L)) {
				return(c(m$col - m$trail_fill, if (m$line > 1L && is.finite(text_body_width)) m$col + max(0L, text_body_width - nchar(line)) else m$col))
			}
			if (m$line > 1L && isTRUE(m$only_bracket)) {
				room <- if (is.finite(text_body_width)) {
					max(0L, text_body_width - nchar(line))
				} else {
					0L
				}
				return(c(m$col, m$col + room))
			}
			c(m$col, m$col)
		})
		lo <- max(vapply(ranges, function(r) r[1], numeric(1)))
		hi <- min(vapply(ranges, function(r) r[2], numeric(1)))
		if (lo > hi) next
		target <- as.integer(lo)

		for (m_idx in seq_along(members)) {
			member <- members[[m_idx]]
			if (member$col == target) next
			row <- member$row
			line <- rendered_lines[[row]][member$line]
			prefix_len <- nchar(ann$prefix_cont[row])
			if (isTRUE(member$alone)) {
				rendered_lines[[row]] <- shift_lone_bracket_line(
					rendered_lines[[row]], member$line,
					ann$prefix_cont[row], target)
				next
			}
			if (isTRUE(member$at_end) && member$col < target) {
				rendered_lines[[row]][member$line] <- paste0(substr(line, 1L, member$col - 1L), strrep(" ", target - member$col), "]")
				next
			}
			if (isTRUE(member$at_end) && member$col > target) {
				drop_n <- member$col - target
				head <- substr(line, 1L, member$col - 1L - drop_n)
				rendered_lines[[row]][member$line] <- paste0(head, "]")
				next
			}
			if (member$line > 1L && isTRUE(member$only_bracket) &&
			    member$col < target) {
				indent <- target - member$col
				body <- substr(line, prefix_len + 1L, nchar(line))
				rendered_lines[[row]][member$line] <- paste0(
					substr(line, 1L, prefix_len),
					strrep(" ", indent), body)
			}
		}
	}
	rendered_lines
}

close_bracket_position <- function(text, open_occurrence, lines) {
	seg <- extract_bracket_segment(text, open_occurrence)
	if (is.null(seg)) return(NULL)
	close_occurrence <- stringr::str_count(substr(text, 1, seg$end),
	                                       stringr::fixed("]"))
	count <- 0L
	for (line_index in seq_along(lines)) {
		graphemes <- helper_text_graphemes_split(lines[line_index])
		hits <- which(graphemes == "]")
		for (h in hits) {
			count <- count + 1L
			if (count == close_occurrence) {
				alone <- identical(stringr::str_trim(lines[line_index]), "]")
				trail <- 0L
				k <- h - 1L
				while (k >= 1L && graphemes[k] == " ") {
					trail <- trail + 1L
					k <- k - 1L
				}
				only_bracket <- sum(graphemes %in% c("[", "]")) == 1L
				return(list(line = line_index, col = h, alone = alone,
				            at_end = h == length(graphemes),
				            trail_fill = trail,
				            only_bracket = only_bracket))
			}
		}
	}
	NULL
}

# A bracket whose counterpart above breaks inside breaks as well: its first line runs no further than the
# first line of the counterpart, the rest begins at the left text edge (user 23.12.2026, MeryGaby2 lines 09/10).
.bracket_break_with_partner <- function(text, anchors, rendered_lines) {
	hit <- which(anchors$char == "[" & anchors$occurrence == 1L & !is.na(anchors$target_col) & !is.na(anchors$source_row))
	if (length(hit) != 1L) return(text)
	graphemes <- helper_text_graphemes_split(text)
	first <- which(graphemes != " ")[1]
	if (is.na(first) || graphemes[first] != "[" || any(graphemes == HARD_BREAK_CHAR)) return(text)
	matching <- function(g, from) {
		depth <- 0L
		for (k in from:length(g)) {
			if (g[k] == "[") depth <- depth + 1L
			if (g[k] == "]") { depth <- depth - 1L; if (depth == 0L) return(k) }
		}
		NA_integer_
	}
	column <- anchors$target_col[hit]
	lines <- rendered_lines[[anchors$source_row[hit]]]
	if (is.null(lines)) return(text)
	line_at <- which(substr(lines, column, column) == "[")[1]
	if (is.na(line_at) || line_at >= length(lines)) return(text)
	above <- helper_text_graphemes_split(lines[line_at])
	if (!is.na(matching(above, column))) return(text)
	close <- matching(graphemes, first)
	if (is.na(close) || column + (close - first) <= length(above)) return(text)
	blanks <- which(graphemes == " " & seq_along(graphemes) > first & seq_along(graphemes) < close)
	blanks <- blanks[column + (blanks - first) <= length(above) + 1L]
	blanks <- blanks[vapply(blanks, function(b) any(graphemes[(b + 1L):(close - 1L)] != " "), TRUE)]
	if (length(blanks) == 0L) return(text)
	paste(append(graphemes, HARD_BREAK_CHAR, after = max(blanks)), collapse = "")
}

# The first description that runs beyond the edge on the finished layout: where the verbal line breaks so that
# its mark begins a new line. In front of the marks standing with it, in front of the word a mark stands in, and
# in front of the word before a run of pauses when only pauses and marks follow up to the end of the line (a
# line of nothing but pauses and marks is not made). NULL when there is none or every place was tried.
.description_edge_break <- function(ann, layer_order, rendered_lines, rendered_cache, specs, text_given, width, tried, marks) {
	pause <- "\\((\\d+[.,]\\d+|\\.|-+)\\)"
	for (r in layer_order) {
		anchors <- specs[[r]]
		if (is.null(anchors) || nrow(anchors) == 0L) next
		for (line in rendered_lines[[r]][nchar(rendered_lines[[r]]) > width]) {
			line_g <- helper_text_graphemes_split(line)
			for (at in rev(which(line_g %in% marks & seq_along(line_g) < length(line_g)))) {
				if (!stringr::str_detect(paste(line_g[(at + 1L):length(line_g)], collapse = ""), "[\\p{L}\\p{N}]")) next
				# a figure number is no description
				if (identical(.mark_kind(line_g[at]), getOption("act.layout.figure.char", "#"))) next
				for (main_row in unique(anchors$source_row[anchors$char == line_g[at] & !is.na(anchors$source_row)])) {
					cache <- rendered_cache[[main_row]]
					if (is.null(cache) || is.null(cache$positions) || !isTRUE(ann$is_main[main_row])) next
					hit <- cache$positions[cache$positions$char == line_g[at] & cache$positions$col == at, , drop = FALSE]
					for (h in rev(seq_len(nrow(hit)))) {
						graphemes <- helper_text_graphemes_split(text_given[main_row])
						index <- .mark_place(graphemes, hit$char[h], hit$occurrence[h])
						if (is.na(index) || index <= 1L) next
						start <- index
						while (start > 1L && graphemes[start - 1L] %in% marks) start <- start - 1L
						main_line <- cache$lines[hit$line[h]]
						behind <- stringr::str_remove_all(stringr::str_sub(main_line, at + 1L), pause)
						last <- index
						while (last < length(graphemes) && graphemes[last + 1L] %in% marks) last <- last + 1L
						in_word <- last < length(graphemes) && !stringr::str_detect(graphemes[last + 1L], "^\\s$")
						if (all(helper_text_graphemes_split(behind) %in% c(marks, " "))) {
							before <- paste(graphemes[seq_len(start - 1L)], collapse = "")
							run <- stringr::str_extract(before, paste0("(", pause, "|\\s)*$"))
							start <- start - length(helper_text_graphemes_split(run))
							while (start > 1L && graphemes[start] %in% marks) start <- start - 1L
							in_word <- TRUE
						}
						while (in_word && start > 1L && !stringr::str_detect(graphemes[start - 1L], "^\\s$") &&
						       graphemes[start - 1L] != HARD_BREAK_CHAR) start <- start - 1L
						if (start <= 1L || graphemes[start - 1L] == HARD_BREAK_CHAR) next
						before <- graphemes[seq_len(start - 1L)]
						if (!any(before != " ") || sum(before == "[") > sum(before == "]")) next
						key <- paste(main_row, start)
						if (key %in% tried) next
						return(list(row = main_row, key = key,
						            text = paste(append(graphemes, HARD_BREAK_CHAR, after = start - 1L), collapse = "")))
					}
				}
			}
		}
	}
	NULL
}

.bracket_torn <- function(lines) {
	length(lines) > 1L && any(stringr::str_detect(lines[-length(lines)], "\\[\\s*$"))
}

.partner_room_break <- function(ann, i, specs, rendered_lines, text_given, width, tried, forced = FALSE, depth = 0L,
                                marks = character(0), bracket = NA_integer_, mondada = FALSE) {
	anchors <- specs[[i]]
	if (!is.finite(width) || is.null(anchors) || nrow(anchors) == 0L) return(NULL)
	text <- stringr::str_trim(ann$text[i])
	# The row asks with its first bracket, then with the bracket that heads its line beyond the edge: in a merged
	# turn that one is not the first of its row (208_006 line 31, nccsp05_005 line 12). A row asked to give way
	# is taken by its first bracket.
	if (forced) bracket <- 1L
	if (is.na(bracket)) {
		lines_own <- rendered_lines[[i]]
		wide_line <- which(nchar(lines_own) > width)[1]
		torn_line <- if (is.na(wide_line)) which(stringr::str_detect(lines_own, "\\[\\s*$"))[1] else NA_integer_
		if (is.na(wide_line) && !is.na(torn_line)) {
			return(.partner_room_break(ann, i, specs, rendered_lines, text_given, width, tried, marks = marks,
				bracket = sum(stringr::str_count(lines_own[seq_len(torn_line)], stringr::fixed("["))), mondada = mondada))
		}
		if (is.na(wide_line)) return(NULL)
		heading <- if (startsWith(stringr::str_trim(substring(lines_own[wide_line], nchar(ann$prefix_cont[i]) + 1L)), "[")) {
			sum(stringr::str_count(lines_own[seq_len(wide_line - 1L)], stringr::fixed("["))) + 1L
		} else {
			integer(0)
		}
		for (candidate in unique(c(1L, heading))) {
			back <- .partner_room_break(ann, i, specs, rendered_lines, text_given, width, tried, marks = marks, bracket = candidate, mondada = mondada)
			if (!is.null(back)) return(back)
		}
		return(NULL)
	}
	if (!forced) {
		own <- helper_text_graphemes_split(text)
		from <- which(own == "[")[bracket]
		if (is.na(from) || (bracket == 1L && from > 1L && !startsWith(stringr::str_trim(paste(own, collapse = "")), "[") && !.bracket_torn(rendered_lines[[i]]) &&
		    !any(nchar(rendered_lines[[i]]) > width))) return(NULL)
		text <- paste(own[from:length(own)], collapse = "")
	}
	if (!startsWith(text, "[")) return(NULL)
	hit <- which(anchors$char == "[" & anchors$occurrence == bracket & !is.na(anchors$target_col) & !is.na(anchors$source_row))
	if (length(hit) != 1L) return(NULL)
	prefix_len <- nchar(ann$prefix_cont[i])
	tokens <- tokenize_content(text, whole = width - prefix_len, mondada = mondada)
	if (length(tokens) == 0L || !identical(tokens[[1]]$type, "word")) return(NULL)
	need <- length(tokens[[1]]$graphemes)
	column <- anchors$target_col[hit]
	# only a row that runs beyond the edge asks for room; the rows above it follow (forced)
	if (!forced && !any(nchar(rendered_lines[[i]]) > width) && !.bracket_torn(rendered_lines[[i]])) return(NULL)
	above <- anchors$source_row[hit]
	key <- paste(above, anchors$source_occurrence[hit])
	if (key %in% tried || !isTRUE(ann$is_main[above])) return(NULL)
	graphemes <- helper_text_graphemes_split(text_given[above])
	position <- which(graphemes == "[")[anchors$source_occurrence[hit]]
	if (is.na(position)) return(NULL)
	start <- position
	while (start > 1L && !graphemes[start - 1L] %in% c(" ", HARD_BREAK_CHAR, "=")) start <- start - 1L
	# no place for the break in this row: the row above is asked instead (at most four rows up)
	ask_above <- function() {
		if (depth >= 4L) return(NULL)
		.partner_room_break(ann, above, specs, rendered_lines, text_given, width, tried, forced = TRUE, depth = depth + 1L,
			marks = marks, mondada = mondada)
	}
	if (start <= 1L || graphemes[start - 1L] == HARD_BREAK_CHAR) return(ask_above())
	if (!any(graphemes[seq_len(start - 1L)] != " ")) return(ask_above())
	# never inside an overlap bracket or a parenthesis of the row above: their halves stay on one line
	before <- graphemes[seq_len(start - 1L)]
	# open means more opening than closing signs: a closing one too many further up in a long turn (a typo, a smiley) is no open one
	if (sum(before == "[") > sum(before == "]") || sum(before == "(") > sum(before == ")")) return(ask_above())
	# a multimodal mark behind the break would leave its description without the room it was set for
	# (206_003 line 135: a rest and a line of dashes below "QUE:[do- $]"): such a row stays as it is
	if (any(graphemes[start:length(graphemes)] %in% marks)) return(NULL)
	above_prefix <- nchar(ann$prefix_cont[above])
	lines <- rendered_lines[[above]]
	line <- lines[which(vapply(lines, function(l) identical(substr(l, column, column), "["), TRUE))[1]]
	if (is.na(line)) return(NULL)
	word_at <- column - (position - start)
	if (!nzchar(stringr::str_trim(substr(line, above_prefix + 1L, word_at - 1L)))) return(NULL)
	if (!forced && above_prefix + (position - start) + need > width) return(NULL)
	list(row = above, key = key, text = paste(append(graphemes, HARD_BREAK_CHAR, after = start - 1L), collapse = ""))
}

# A verbal line that begins with a mark is set in by the lead-in of its layer rows after these were wrapped:
# a layer line that ended at the edge with its continuation arrow then ran beyond it (204_027 line 15:
# "|steps forward->" to column 67). Its last word goes down to the rest of the description on the next
# line, where it takes the place of fill (user 23.12.2026).
.last_word_down_after_shift <- function(ann, width) {
	if (!is.finite(width)) return(ann)
	for (r in which(!ann$is_main)) {
		lines <- ann$rendered_lines[[r]]
		if (length(lines) < 2L) next
		prefix_len <- nchar(ann$prefix_cont[r])
		for (k in seq_len(length(lines) - 1L)) {
			if (nchar(lines[k]) <= width) next
			word <- stringr::str_match(lines[k], " ([\\p{L}\\p{N}']+)->$")[1, 2]
			if (is.na(word)) next
			below <- lines[k + 1L]
			body <- substring(below, prefix_len + 1L)
			if (!stringr::str_detect(body, "^[\\p{L}\\p{N}]")) next
			fill <- stringr::str_locate(body, paste0("[-=.,]{", nchar(word) + 1L, ",}"))[1, 1]
			if (is.na(fill)) {
				if (nchar(below) + nchar(word) + 1L > width || !stringr::str_detect(body, "[\\p{L}\\p{N}]$")) next
				body <- paste(word, body)
			} else {
				body <- paste0(word, " ", substr(body, 1L, fill - 1L), substring(body, fill + nchar(word) + 1L))
			}
			lines[k] <- sub(" [^ ]+->$", "->", lines[k])
			lines[k + 1L] <- paste0(substr(below, 1L, prefix_len), body)
		}
		ann$rendered_lines[[r]] <- lines
	}
	ann
}

shift_lone_bracket_line <- function(lines, line_index, prefix_cont, target_col) {
	prefix_len <- nchar(prefix_cont)
	if (target_col <= prefix_len) return(lines)
	lines[line_index] <- paste0(prefix_cont,
	                            strrep(" ", target_col - prefix_len - 1L), "]")
	lines
}

# ===== POSITION EXTRACTION FROM RENDERED LINES =====

.layout_empty_anchor_positions <- data.frame(char = character(0), occurrence = integer(0),
                                              line = integer(0), col = integer(0))

extract_anchor_positions <- function(lines, chars) {
	char_parts <- list()
	line_parts <- list()
	col_parts <- list()
	for (line_index in seq_along(lines)) {
		graphemes <- helper_text_graphemes_split(lines[line_index])
		hits <- which(graphemes %in% chars)
		if (length(hits) == 0) next
		k <- length(char_parts) + 1L
		char_parts[[k]] <- graphemes[hits]
		line_parts[[k]] <- rep(line_index, length(hits))
		col_parts[[k]] <- hits
	}
	if (length(char_parts) == 0) {
		return(.layout_empty_anchor_positions)
	}
	all_chars <- unlist(char_parts, use.names = FALSE)
	list2DF(list(char = all_chars,
	             occurrence = .running_occurrence(all_chars),
	             line = unlist(line_parts, use.names = FALSE),
	             col = unlist(col_parts, use.names = FALSE)))
}

# ======================================================================
# ==== source module: compute_anchors.R ====

# ===== ANCHOR COMPUTATION =====
# Builds the anchor specification for one annotation, reading target columns
# from ALREADY RENDERED predecessor annotations (rendered_cache).
# Anchor spec columns: char, occurrence, target_col, target_line, fill_before,
# type, source_row, domain ("verbal"|"multimodal"), pair_fill.
#
# Renderer coupling contract (lane renderer, plan Folgearbeiten 2):
# compute_bracket_pairs(), compute_mm_symbol_matches(), scan_layer_symbols()
# and compute_anchors() must stay callable WITHOUT the paper renderer. The
# only renderer-provided input is rendered_cache[[source_row]]$positions,
# a data.frame (char, occurrence, col, line). Do not widen this interface -
# an alternative lane renderer must be able to fill the same cache.

.layout_empty_anchor_spec <- data.frame(char = character(0), occurrence = integer(0),
                                         target_col = integer(0), target_line = integer(0),
                                         fill_before = character(0),
                                         type = character(0), source_row = integer(0),
                                         domain = character(0), pair_fill = character(0),
                                         status = character(0), pair_id = integer(0),
                                         source_occurrence = integer(0))

compute_anchors <- function(ann, i, rendered_cache, pairs, text_body_width,
                            ref_main, mm_matches, main_fragment_starts = NULL) {
	anchor_rows <- list()
	warnings <- list()

	# ---- verbal anchors (and a bracketed comment row, .comment_bracket_pairs()) ----
	if (nrow(pairs) > 0 && (isTRUE(ann$is_main[i]) || any(pairs$j_row == i))) {
		my_pair_ids <- which(pairs$j_row == i)
		my_pairs <- pairs[my_pair_ids, , drop = FALSE]
		for (p in seq_len(nrow(my_pairs))) {
			source_row <- my_pairs$i_row[p]
			cache <- rendered_cache[[source_row]]
			if (is.null(cache)) next
			pos <- cache$positions
			hit <- pos[pos$char == "[" & pos$occurrence == my_pairs$i_occurrence[p], , drop = FALSE]
			if (nrow(hit) == 0) next
			target_col <- hit$col[1]
			target_col <- target_col + .pair_double_shift(ann$content[source_row], my_pairs$i_occurrence[p], ann$content[i], my_pairs$j_occurrence[p])
			if (isTRUE(ann$wrap[i]) && is.finite(text_body_width) &&
			    target_col > text_body_width) {
				warnings[[length(warnings) + 1]] <- list(
					kind = "mixed_wrap", row = i, tier = ann$tierName[i],
					char = "[", occurrence = my_pairs$j_occurrence[p],
					target_col = target_col,
					startsec = ann$startsec[i], endsec = ann$endsec[i],
					content = ann$content[i],
					main_tier = ann$tierName[source_row],
					main_content = ann$content[source_row],
					main_startsec = ann$startsec[source_row],
					main_endsec = ann$endsec[source_row]
				)
				next
			}
			anchor_rows[[length(anchor_rows) + 1]] <- list(
				char = "[", occurrence = my_pairs$j_occurrence[p],
				target_col = target_col, target_line = hit$line[1],
				fill_before = " ",
				type = "open", source_row = source_row,
				domain = "verbal", pair_fill = NA_character_,
				status = "placed", pair_id = my_pair_ids[p],
				source_occurrence = my_pairs$i_occurrence[p]
			)
		}
	}

	# ---- unpaired outer of a double bracket hugs the anchored inner ----
	if (length(anchor_rows) > 0) {
		graphemes <- helper_text_graphemes_split(ann$content[i])
		positions <- which(graphemes == "[")
		if (length(positions) >= 2 && positions[1] <= 2L &&
		    positions[2] == positions[1] + 1L) {
			so_far_char <- vapply(anchor_rows, function(x) x$char, character(1))
			so_far_occurrence <- vapply(anchor_rows,
				function(x) as.integer(x$occurrence), integer(1))
			has_outer <- any(so_far_char == "[" & so_far_occurrence == 1L)
			inner <- which(so_far_char == "[" & so_far_occurrence == 2L)
			inner_hit <- if (length(inner) > 0) anchor_rows[[inner[1]]] else NULL
			if (!has_outer && !is.null(inner_hit) &&
			    !is.na(inner_hit$target_col) && inner_hit$target_col > 2) {
				anchor_rows[[length(anchor_rows) + 1]] <- list(
					char = "[", occurrence = 1L,
					target_col = inner_hit$target_col - 1L,
					target_line = inner_hit$target_line,
					fill_before = " ", type = "open",
					source_row = inner_hit$source_row,
					domain = "verbal", pair_fill = NA_character_,
					status = "placed", pair_id = NA_integer_,
					source_occurrence = NA_integer_
				)
			}
		}
	}

	# ---- multimodal anchors (time-matched, possibly across mains) ----
	align_chars <- ann$align_chars[i]
	align_mode  <- ann$align_mode[i]
	if (!is.na(align_chars) && nchar(align_chars) > 0 && !is.na(align_mode)) {
		char_vector <- strsplit(align_chars, "")[[1]]
		layer_symbols <- scan_layer_symbols(ann$text[i], char_vector)
		pair_fill <- ann$filler_inside[i]
		if (is.na(pair_fill) || pair_fill == "") pair_fill <- "-"
		context_row <- ref_main[i]
		my_matches <- mm_matches[mm_matches$layer_row == i, , drop = FALSE]

		# A leading symbol of a fragment that starts flush with a main
		# annotation needs no counterpart: it is temporally correct at the
		# start of its segment. Uses the per-fragment time table when the
		# row was concatenated, otherwise the row's own leading block
		# (F3, user GO 2026-08-13).
		flush_tolerance <- 0.05
		time_table <- if (!is.null(ann$symbol_times_table)) {
			ann$symbol_times_table[[i]]
		} else {
			NULL
		}
		if (is.null(main_fragment_starts)) {
			main_fragment_starts <- ann$startsec[ann$is_main]
		}
		leading_block_end <- 0L
		if (is.null(time_table)) {
			graphemes_i <- helper_text_graphemes_split(ann$text[i])
			g_idx <- 1L
			while (g_idx <= length(graphemes_i) &&
			       stringr::str_detect(graphemes_i[g_idx], "^\\s$")) {
				g_idx <- g_idx + 1L
			}
			while (g_idx <= length(graphemes_i) &&
			       graphemes_i[g_idx] %in% char_vector) {
				leading_block_end <- g_idx
				g_idx <- g_idx + 1L
			}
		}
		is_flush_leading <- function(sym) {
			if (is.null(time_table)) {
				if (sym$index > leading_block_end) return(FALSE)
				reference <- if (!is.na(context_row)) {
					ann$startsec[context_row]
				} else {
					NA_real_
				}
				return(!is.na(reference) &&
				       abs(ann$startsec[i] - reference) <= flush_tolerance)
			}
			hits <- time_table[time_table$char == sym$char, , drop = FALSE]
			if (nrow(hits) == 0) return(FALSE)
			hits <- hits[hits$occurrence == sym$occurrence, , drop = FALSE]
			if (nrow(hits) == 0 || !any(hits$flush_candidate)) return(FALSE)
			hits <- hits[hits$flush_candidate, , drop = FALSE]
			any(vapply(hits$time, function(symbol_time) {
				any(abs(main_fragment_starts - symbol_time) <= flush_tolerance)
			}, logical(1)))
		}
		# Only a mark that leads its annotation has a time of its own (the
		# start of the annotation); a mark inside a description has none.
		leading_time <- function(sym) {
			if (is.null(time_table)) {
				if (sym$index > leading_block_end) return(NA_real_)
				return(ann$startsec[i])
			}
			hits <- time_table[time_table$char == sym$char, , drop = FALSE]
			if (nrow(hits) == 0) return(NA_real_)
			hits <- hits[hits$occurrence == sym$occurrence & hits$flush_candidate, ,
			             drop = FALSE]
			if (nrow(hits) == 0) NA_real_ else hits$fragment_start[1]
		}

		previous <- list(col = NA_integer_, line = NA_integer_,
		                 row = NA_integer_, index = NA_integer_)
		for (s in seq_len(nrow(layer_symbols))) {
			sym <- layer_symbols[s, , drop = FALSE]
			char_matches <- my_matches[my_matches$char == sym$char, , drop = FALSE]
			match_hit <- char_matches[char_matches$layer_occurrence == sym$occurrence, , drop = FALSE]
			target_col <- NA_integer_
			target_line <- NA_integer_
			source_row <- NA_integer_
			beyond_width <- FALSE
			if (nrow(match_hit) > 0) {
				source_row <- match_hit$main_row[1]
				cache <- rendered_cache[[source_row]]
				if (!is.null(cache)) {
					main_occurrence <- match_hit$main_occurrence[1]
					pos <- cache$positions
					hit <- pos[pos$char == sym$char &
					           pos$occurrence == main_occurrence, , drop = FALSE]
					if (nrow(hit) > 0) {
						target_col <- hit$col[1]
						target_line <- hit$line[1]
					}
				}
			}
			if (is.na(target_col) && nrow(match_hit) == 0 &&
			    !is_flush_leading(sym)) {
				warnings[[length(warnings) + 1]] <- list(
					kind = "unmatched_symbol", row = i,
					tier = ann$tierName[i], char = sym$char,
					occurrence = sym$occurrence,
					startsec = ann$startsec[i], endsec = ann$endsec[i],
					content = ann$content[i],
					main_tier = if (!is.na(context_row)) ann$tierName[context_row] else NA_character_,
					main_content = if (!is.na(context_row)) ann$content[context_row] else NA_character_,
					main_startsec = if (!is.na(context_row)) ann$startsec[context_row] else NA_real_,
					main_endsec = if (!is.na(context_row)) ann$endsec[context_row] else NA_real_
				)
			} else if (!is.na(target_col) && isTRUE(ann$wrap[i]) &&
			           is.finite(text_body_width) &&
			           target_col > text_body_width) {
				warnings[[length(warnings) + 1]] <- list(
					kind = "mixed_wrap", row = i, tier = ann$tierName[i],
					char = sym$char, occurrence = sym$occurrence,
					target_col = target_col,
					startsec = ann$startsec[i], endsec = ann$endsec[i],
					content = ann$content[i],
					main_tier = ann$tierName[source_row],
					main_content = ann$content[source_row],
					main_startsec = ann$startsec[source_row],
					main_endsec = ann$endsec[source_row]
				)
				target_col <- NA_integer_
				target_line <- NA_integer_
				beyond_width <- TRUE
			}
			# A mark without a partner in the verbal line that opens its
			# annotation stands where its time lies in the verbal text (user
			# decision E5, 2026-12-06). The verbal line stays as typed and the
			# status stays "flush_leading" / "no_match": the case is still
			# reported, and readers of the status see no pair.
			# A mark inside the row (the seam of two actions) takes its place
			# only where the description in front of it has the room: a place
			# left of it would break the description early, as for a typed
			# mark, but nothing in the verbal line shows why.
			timed <- FALSE
			if (is.na(target_col) && nrow(match_hit) == 0 &&
			    !isTRUE(ann$is_main[i]) &&
			    (identical(align_mode, "point") || !identical(sym$type, "close"))) {
				place <- .main_place_at_time(ann, rendered_cache, leading_time(sym),
				                             context_row, mm_matches, gap = identical(align_mode, "point"))
				if (!is.null(place) && !identical(align_mode, "point") && s > 1L) {
					reachable <- !is.na(previous$col) &&
						isTRUE(place$row == previous$row) &&
						(place$line > previous$line ||
						 (place$line == previous$line &&
						  place$col >= previous$col + sym$index - previous$index))
					if (!reachable) place <- NULL
					# ... and where the first word behind it still stands inside the width: at the edge the word ran
					# over it ("*crosses" five columns before the edge, the line was 70 wide; 204_043)
					if (!is.null(place) && is.finite(text_body_width)) {
						behind <- stringr::str_extract(stringr::str_sub(ann$text[i], sym$index + 1L), "^[^\\s]+")
						if (!is.na(behind) && place$col + length(helper_text_graphemes_split(behind)) > text_body_width) place <- NULL
					}
				}
				# Pictures of one row at (nearly) the same time share the line
				# in temporal order: the place is taken from the time, no mark
				# of the verbal line holds the column.
				if (!is.null(place) && identical(align_mode, "point") && s > 1L &&
				    !is.na(previous$col) && isTRUE(place$row == previous$row) &&
				    isTRUE(place$line == previous$line)) {
					place$col <- max(place$col,
					                 previous$col + sym$index - previous$index)
				}
				# A description none of whose marks stands in the talk begins at the place of its time only where it
				# fits on the line from there; otherwise it is one row from the left edge of the text there ("three" stood
				# at the edge and the rest of the description a row below from the left, 203_002; user 27.12.2026)
				# The same where only the opening mark is missing in the talk and the description ends under another turn: its
				# rest came down there as a row of its own above its closing mark ("nach vorne zum SP" / "---&", 1202_003).
				elsewhere <- !is.null(place) && nrow(my_matches) > 0L && identical(sym$type, "open") && !any(my_matches$main_row == place$row)
				if (!is.null(place) && !identical(align_mode, "point") && s == 1L && (nrow(my_matches) == 0L || elsewhere) &&
				    is.finite(text_body_width) &&
				    place$col + length(helper_text_graphemes_split(ann$text[i])) - 1L > text_body_width) {
					# (it stays under the line of its time: without a place it went to the end of its turn, 1205_003)
					place$col <- nchar(ann$prefix_cont[place$row]) + 1L
				}
				if (!is.null(place) &&
				    !(isTRUE(ann$wrap[i]) && is.finite(text_body_width) &&
				      place$col > text_body_width)) {
					target_col <- place$col
					target_line <- place$line
					source_row <- place$row
					timed <- TRUE
					# two identical marks side by side are one: the mark of the
					# description before it is typed there (two squares before
					# "pivots", 203_047, user 09.12.2026)
					if (identical(sym$type, "open") &&
					    .mark_typed_beside(ann, rendered_cache, mm_matches, i,
					                       sym$char, source_row, target_line, target_col)) {
						target_col <- target_col - 1L
					}
				}
			}
			previous <- list(col = target_col, line = target_line,
			                 row = source_row, index = sym$index)
			status <- if (!is.na(target_col) && !timed) {
				"placed"
			} else if (beyond_width) {
				"beyond_width"
			} else if (nrow(match_hit) == 0) {
				if (is_flush_leading(sym)) "flush_leading" else "no_match"
			} else {
				"target_dropped"
			}
			sym_type <- if (identical(align_mode, "point")) "point" else sym$type
			fill_before <- if (sym_type %in% c("close", "both")) {
				detect_phase_fill(sym$stretch_before, pair_fill)
			} else {
				" "
			}
			anchor_rows[[length(anchor_rows) + 1]] <- list(
				char = sym$char, occurrence = sym$occurrence,
				target_col = target_col, target_line = target_line,
				fill_before = fill_before,
				type = sym_type,
				source_row = if (is.na(source_row)) context_row else source_row,
				domain = "multimodal", pair_fill = pair_fill,
				status = status, pair_id = NA_integer_,
				source_occurrence = NA_integer_,
				timed = timed, index = sym$index
			)
		}
		# A place taken from the time gives way to the paired mark behind
		# it: the text between the two needs its columns, and the paired
		# mark must not leave its partner (the mark before "raises" of 706_002 stood
		# one column right of its mark). When that runs into what stands in
		# front, the mark has no place of its own.
		for (k in rev(which(vapply(anchor_rows, function(x) isTRUE(x$timed),
		                           logical(1))))) {
			own <- anchor_rows[[k]]
			later <- which(seq_along(anchor_rows) > k &
			               vapply(anchor_rows, function(x) {
			               	!is.null(x$index) && !is.na(x$target_col)
			               }, logical(1)))
			if (length(later) == 0L) next
			after <- anchor_rows[[later[1]]]
			if (!isTRUE(after$source_row == own$source_row) ||
			    !isTRUE(after$target_line == own$target_line)) next
			room <- after$target_col - (after$index - own$index)
			if (own$target_col <= room) next
			earlier <- which(seq_along(anchor_rows) < k &
			                 vapply(anchor_rows, function(x) {
			                 	!is.null(x$index) && !is.na(x$target_col)
			                 }, logical(1)))
			least <- nchar(ann$prefix_cont[i]) + own$index
			if (length(earlier) > 0L) {
				before <- anchor_rows[[earlier[length(earlier)]]]
				if (isTRUE(before$source_row == own$source_row) &&
				    isTRUE(before$target_line == own$target_line)) {
					least <- before$target_col + own$index - before$index
				}
			}
			if (room >= least) {
				anchor_rows[[k]]$target_col <- room
			} else {
				anchor_rows[[k]]$target_col <- NA_integer_
				anchor_rows[[k]]$target_line <- NA_integer_
				anchor_rows[[k]]$source_row <- context_row
			}
		}
	}

	anchors <- if (length(anchor_rows) > 0) {
		field_chr <- function(name) vapply(anchor_rows,
			function(x) as.character(x[[name]]), character(1))
		field_int <- function(name) vapply(anchor_rows,
			function(x) as.integer(x[[name]]), integer(1))
		list2DF(list(char = field_chr("char"),
		             occurrence = field_int("occurrence"),
		             target_col = field_int("target_col"),
		             target_line = field_int("target_line"),
		             fill_before = field_chr("fill_before"),
		             type = field_chr("type"),
		             source_row = field_int("source_row"),
		             domain = field_chr("domain"),
		             pair_fill = field_chr("pair_fill"),
		             status = field_chr("status"),
		             pair_id = field_int("pair_id"),
		             source_occurrence = field_int("source_occurrence")))
	} else {
		.layout_empty_anchor_spec
	}
	list(anchors = anchors, warnings = warnings)
}

# Verbal row, printed line and column at which a time lies in the verbal
# text: the first character of the verbal annotation that begins at that
# time; else the mark of the verbal line that stands for the same time;
# else the letter or digit at the time's share between the two nearest
# known times around it (edges of the verbal annotations, marks paired with
# the edge of a layer annotation). The share of the whole annotation alone
# put two actions that change at the same moment eleven columns apart, one
# typed, one not (203_002, 2026-12-06). The context row goes first, a
# beginning before a share. Found by counting letters and digits like the
# starts of the translation parts. NULL when no verbal annotation holds the
# time or the place cannot be told (an annotation without a letter or
# digit, lines that do not hold its talk).
# Is the same mark typed one column left of `col` in that verbal line, paired with
# an earlier annotation of the same tier?
.mark_typed_beside <- function(ann, rendered_cache, mm_matches, row, char,
                               main_row, line, col) {
	cache <- if (main_row <= length(rendered_cache)) rendered_cache[[main_row]] else NULL
	if (is.null(cache) || is.null(mm_matches) || nrow(mm_matches) == 0L) return(FALSE)
	pos <- cache$positions
	# the mark asked for has no partner and is of its kind only; the one typed there has its place
	left <- pos[.mark_kind(pos$char) == .mark_kind(char) & pos$line == line & pos$col == col - 1L, , drop = FALSE]
	if (nrow(left) == 0L) return(FALSE)
	hits <- mm_matches[mm_matches$main_row == main_row & mm_matches$char == left$char[1] &
	                   mm_matches$layer_row < row, , drop = FALSE]
	if (nrow(hits) == 0L) return(FALSE)
	occurrence <- vapply(hits$main_occurrence, function(o) {
		as.integer(o)
	}, integer(1))
	owners <- hits$layer_row[occurrence == left$occurrence[1]]
	any(ann$tierName[owners] == ann$tierName[row])
}

.main_place_at_time <- function(ann, rendered_cache, time, context_row,
                                mm_matches = NULL, gap = FALSE, tolerance = 0.05) {
	if (is.na(time)) return(NULL)
	talk <- function(graphemes) stringr::str_detect(graphemes, "^[\\p{L}\\p{N}]$")
	best <- NULL
	for (row in which(ann$is_main %in% TRUE)) {
		if (row > length(rendered_cache)) next
		cache <- rendered_cache[[row]]
		if (is.null(cache) || length(cache$lines) == 0L) next
		fragments <- .row_fragments(ann, row)
		begins <- which(abs(fragments$startsec - time) <= tolerance)
		runs <- which(fragments$startsec < time & fragments$endsec > time)
		if (length(begins) == 0L && length(runs) == 0L) next
		rank <- 2L * !identical(row, context_row) + (length(begins) == 0L)
		if (!is.null(best) && best$rank <= rank) next
		best <- list(rank = rank, row = row, fragments = fragments,
		             fragment = if (length(begins) > 0L) begins[1] else runs[1],
		             begins = length(begins) > 0L)
	}
	# `gap`: a time between two verbal annotations (no pause typed) stands
	# at the beginning of the next one
	if (is.null(best) && isTRUE(gap)) {
		wait <- Inf
		for (row in which(ann$is_main %in% TRUE)) {
			if (row > length(rendered_cache)) next
			cache <- rendered_cache[[row]]
			if (is.null(cache) || length(cache$lines) == 0L) next
			fragments <- .row_fragments(ann, row)
			later <- which(fragments$startsec > time)
			if (length(later) == 0L) next
			later <- later[which.min(fragments$startsec[later])]
			if (fragments$startsec[later] - time >= wait) next
			wait <- fragments$startsec[later] - time
			best <- list(row = row, fragments = fragments, fragment = later,
			             begins = TRUE)
		}
	}
	if (is.null(best)) return(NULL)
	lines <- rendered_cache[[best$row]]$lines
	pad <- nchar(ann$prefix_cont[best$row])
	found <- do.call(rbind, lapply(seq_along(lines), function(k) {
		graphemes <- helper_text_graphemes_split(lines[k])
		at <- which(seq_along(graphemes) > pad & talk(graphemes))
		if (length(at) == 0L) return(NULL)
		data.frame(line = k, col = at, grapheme = graphemes[at])
	}))
	if (is.null(found)) return(NULL)
	fragments <- best$fragments
	counts <- vapply(fragments$content, function(content) {
		if (is.na(content)) 0L else sum(talk(helper_text_graphemes_split(content)))
	}, integer(1), USE.NAMES = FALSE)
	before <- sum(counts[seq_len(best$fragment - 1L)])
	if (counts[best$fragment] < 1L ||
	    before + counts[best$fragment] > nrow(found)) return(NULL)
	graphemes <- helper_text_graphemes_split(fragments$content[best$fragment])
	own <- which(talk(graphemes))
	if (!identical(found$grapheme[before + 1L], graphemes[own[1]])) return(NULL)
	if (!best$begins) {
		marks <- .main_mark_times(ann, best$row, mm_matches, rendered_cache[[best$row]]$positions)
		same <- marks[abs(marks$time - time) <= tolerance, , drop = FALSE]
		if (nrow(same) > 0L) {
			same <- same[order(same$line, same$col)[1], , drop = FALSE]
			return(list(row = best$row, line = same$line, col = same$col))
		}
		# a known time as the number of letters and digits in front of it
		edges <- c(0L, cumsum(counts))
		knots <- data.frame(
			time = c(fragments$startsec, fragments$endsec, marks$time),
			talk = c(edges[-length(edges)], edges[-1L],
			         vapply(seq_len(nrow(marks)), function(k) {
			         	sum(found$line < marks$line[k] |
			         	    (found$line == marks$line[k] & found$col < marks$col[k]))
			         }, integer(1))))
		lower <- knots[knots$time <= time, , drop = FALSE]
		upper <- knots[knots$time >= time, , drop = FALSE]
		lower <- lower[order(-lower$time, -lower$talk)[1], , drop = FALSE]
		upper <- upper[order(upper$time, upper$talk)[1], , drop = FALSE]
		position <- lower$talk
		if (upper$time > lower$time && upper$talk > lower$talk) {
			position <- lower$talk + (time - lower$time) /
				(upper$time - lower$time) * (upper$talk - lower$talk)
		}
		pick <- min(max(floor(position) + 1L, before + 1L),
		            before + counts[best$fragment])
		return(list(row = best$row, line = found$line[pick], col = found$col[pick]))
	}
	# back over what leads the first letter of the annotation ("(" of a
	# pause, "<<" of a comment, its own marks); marks of a seam may have
	# changed places with each other
	mark_chars <- unique(unlist(strsplit(
		ann$align_chars[!is.na(ann$align_chars)], "")))
	line <- found$line[before + 1L]
	col <- found$col[before + 1L]
	shown <- helper_text_graphemes_split(lines[line])
	head <- graphemes[seq_len(own[1] - 1L)]
	for (expected in rev(head[!stringr::str_detect(head, "^\\s$")])) {
		if (col - 1L <= pad) break
		if (!identical(shown[col - 1L], expected) &&
		    !(shown[col - 1L] %in% mark_chars && expected %in% mark_chars)) break
		col <- col - 1L
	}
	list(row = best$row, line = line, col = col)
}

# Marks of a verbal row with a time that is known: those paired with a
# layer mark that leads or ends its annotation (its time is the edge of the
# annotation; a mark inside a description only has a guessed time). With
# their printed line and column.
.main_mark_times <- function(ann, row, mm_matches, positions) {
	none <- data.frame(time = numeric(0), line = integer(0), col = integer(0))
	if (is.null(mm_matches) || is.null(positions) || nrow(positions) == 0L ||
	    is.null(ann$symbol_times_table)) return(none)
	matches <- mm_matches[mm_matches$main_row == row, , drop = FALSE]
	if (nrow(matches) == 0L) return(none)
	out <- lapply(seq_len(nrow(matches)), function(k) {
		times <- ann$symbol_times_table[[matches$layer_row[k]]]
		if (is.null(times)) return(NULL)
		own <- times[times$char == matches$char[k] &
		             times$occurrence == matches$layer_occurrence[k], , drop = FALSE]
		if (nrow(own) == 0L) return(NULL)
		time <- if (isTRUE(own$flush_candidate[1])) own$fragment_start[1]
		        else if (isTRUE(own$trailing_candidate[1])) own$fragment_end[1]
		        else return(NULL)
		occurrence <- matches$main_occurrence[k]
		hit <- positions[positions$char == matches$char[k] &
		                 positions$occurrence == occurrence, , drop = FALSE]
		if (nrow(hit) == 0L) return(NULL)
		data.frame(time = time, line = hit$line[1], col = hit$col[1])
	})
	out <- do.call(rbind, out)
	if (is.null(out)) none else out
}

# The verbal annotations a row was joined from; a row of one annotation is
# one fragment.
.row_fragments <- function(ann, row) {
	fragments <- if (!is.null(ann$fragments)) ann$fragments[[row]] else NULL
	if (is.data.frame(fragments) && nrow(fragments) > 0L) return(fragments)
	data.frame(startsec = ann$startsec[row], endsec = ann$endsec[row],
	           content = ann$content[row], stringsAsFactors = FALSE)
}

# The marks of one layer tier and the verbal marks they are paired with stand in the same order: the actions of a tier
# follow each other in time, so do the marks of a verbal tier, and a later layer mark never belongs to an earlier
# verbal mark than the layer mark before it. Every row is matched on its own, so two actions that follow each other
# took their marks crosswise: where two verbal annotations meet with a mark at the end of the first and one at the
# start of the second, the action that ends there took the nearer second mark and the action that begins there was
# left with the first (702_001: '(0.6)|#' and '|S::EIS-').
# Two crossed pairs change their verbal marks where these are one place (no letter and no pause between them: the end
# of one verbal annotation and the start of the next, 204_008 'S\u00c9.|' / '|(1.2)'). Else, where the two layer marks
# are one seam of their tier (one action ends where the next begins), they are one moment and share one of the two
# verbal marks: the one whose time is the time of the seam (203_002: 'moves RL fwd' ends and 'touches floor' begins at
# the end of 'proYEc*to. (-)*', not at the mark inside the word); else the one that leaves both actions a beginning
# and an end at different marks (307_007: 'steps backward' ends and 'closes LL' begins at 'aTR\u00c1S::*'; changed,
# 'closes LL' began where it ends); else the nearer one. The time of a mark inside an annotation is counted from its
# place in the text and may be a second off behind a pause, so times decide nothing else here. Image marks keep their
# placing.
.pairs_keep_order <- function(rows_list, ann, seam) {
	if (length(rows_list) < 2L) return(rows_list)
	field <- function(name) vapply(rows_list, function(x) as.integer(x[[name]]), integer(1))
	layer_row <- field("layer_row")
	layer_occurrence <- field("layer_occurrence")
	main_row <- field("main_row")
	main_occurrence <- field("main_occurrence")
	char <- vapply(rows_list, function(x) as.character(x$char), character(1))
	time_of <- function(row, char, occurrence) {
		marks <- .symbol_times_of(ann, row, char)
		if (is.null(marks)) return(NA_real_)
		hit <- marks$time[marks$char == char & marks$occurrence == occurrence]
		if (length(hit) == 0L) NA_real_ else hit[1]
	}
	place_of <- function(row, char, occurrence) {
		marks <- .symbol_times_of(ann, row, char)
		if (is.null(marks)) return(NA_integer_)
		hit <- marks$index[marks$char == char & marks$occurrence == occurrence]
		if (length(hit) == 0L) NA_integer_ else as.integer(hit[1])
	}
	# no letter, digit or pause stands between the earlier verbal mark and the later one (in two annotations: these follow
	# each other in their tier, however far apart: 702_001 '\u00b0fff (1.3)|' ends 1.3 s before '|#<<h> OCHo->' begins)
	one_place <- function(row_a, n_a, row_b, n_b, char) {
		at_a <- place_of(row_a, char, n_a)
		at_b <- place_of(row_b, char, n_b)
		if (anyNA(c(at_a, at_b))) return(FALSE)
		talk_a <- .text_graphemes_talk(ann$content[row_a])$talk[[1]]
		if (row_a == row_b) return(at_b > at_a && !any(talk_a[seq_along(talk_a) > at_a & seq_along(talk_a) < at_b]))
		talk_b <- .text_graphemes_talk(ann$content[row_b])$talk[[1]]
		between <- ann$tierName %in% ann$tierName[row_a] & ann$startsec > ann$startsec[row_a] & ann$startsec < ann$startsec[row_b]
		!any(between, na.rm = TRUE) &&
			!any(talk_a[seq_along(talk_a) > at_a]) && !any(talk_b[seq_along(talk_b) < at_b])
	}
	# is verbal mark (row_a, n_a) behind verbal mark (row_b, n_b)?
	behind <- function(row_a, n_a, row_b, n_b) {
		if (row_a == row_b) return(n_a > n_b)
		if (ann$startsec[row_a] != ann$startsec[row_b]) return(ann$startsec[row_a] > ann$startsec[row_b])
		row_a > row_b
	}
	group <- paste(ann$tierName[layer_row], .mark_kind(char), ann$tierName[main_row], sep = "\r")
	group[ann$align_mode[layer_row] %in% "point"] <- NA_character_
	drop <- integer(0)
	for (g in unique(group[!is.na(group)])) {
		members <- which(group %in% g)
		if (length(members) < 2L) next
		members <- members[order(ann$startsec[layer_row[members]], layer_row[members], layer_occurrence[members])]
		for (round in seq_len(length(members)^2)) {
			if (length(members) < 2L) break
			crossed <- which(vapply(seq_len(length(members) - 1L), function(k) {
				behind(main_row[members[k]], main_occurrence[members[k]], main_row[members[k + 1L]], main_occurrence[members[k + 1L]])
			}, logical(1)))
			if (length(crossed) == 0L) break
			at <- crossed[1]
			first <- members[at]
			second <- members[at + 1L]
			later <- c(main_row[first], main_occurrence[first])
			earlier <- c(main_row[second], main_occurrence[second])
			layer_first <- time_of(layer_row[first], char[first], layer_occurrence[first])
			layer_second <- time_of(layer_row[second], char[second], layer_occurrence[second])
			choice <- "swap"
			main_later <- time_of(later[1], char[first], later[2])
			main_earlier <- time_of(earlier[1], char[second], earlier[2])
			if (!anyNA(c(layer_first, layer_second)) && abs(layer_second - layer_first) <= seam &&
			    !one_place(earlier[1], earlier[2], later[1], later[2], char[first])) {
				# the other end of each action: the mark of the same layer row next to it
				before <- if (at > 1L && layer_row[members[at - 1L]] == layer_row[first]) members[at - 1L] else NA_integer_
				behind_it <- if (at + 2L <= length(members) && layer_row[members[at + 2L]] == layer_row[second]) members[at + 2L] else NA_integer_
				fits <- c(later = is.na(behind_it) || behind(main_row[behind_it], main_occurrence[behind_it], later[1], later[2]),
				          earlier = is.na(before) || behind(earlier[1], earlier[2], main_row[before], main_occurrence[before]))
				away <- c(later = sum(abs(c(layer_first, layer_second) - main_later)),
				          earlier = sum(abs(c(layer_first, layer_second) - main_earlier)))
				hits <- c(later = isTRUE(abs(main_later - layer_first) <= 0.03 && abs(main_later - layer_second) <= 0.03),
				          earlier = isTRUE(abs(main_earlier - layer_first) <= 0.03 && abs(main_earlier - layer_second) <= 0.03))
				choice <- if (hits[["later"]] != hits[["earlier"]]) names(hits)[hits] else if (fits[["later"]] != fits[["earlier"]]) names(fits)[fits] else if (isTRUE(away[["earlier"]] < away[["later"]])) "earlier" else "later"
			}
			if (choice != "earlier") { main_row[second] <- later[1]; main_occurrence[second] <- later[2] }
			if (choice != "later") { main_row[first] <- earlier[1]; main_occurrence[first] <- earlier[2] }
			if (choice != "swap") {
				# an action whose beginning and end now stand at one verbal mark has no mark of its own for the other end
				twin <- members[!(members %in% c(first, second)) & layer_row[members] %in% layer_row[c(first, second)] &
				                main_row[members] == main_row[first] & main_occurrence[members] == main_occurrence[first]]
				drop <- c(drop, twin)
				members <- setdiff(members, twin)
			}
		}
		# (the plain order is the last word should two shared marks undo each other)
		if (length(members) > 1L) {
			by_main <- order(ann$startsec[main_row[members]], main_row[members], main_occurrence[members])
			if (is.unsorted(by_main)) {
				main_row[members] <- main_row[members][by_main]
				main_occurrence[members] <- main_occurrence[members][by_main]
			}
		}
	}
	for (k in seq_along(rows_list)) {
		rows_list[[k]]$main_row <- main_row[k]
		rows_list[[k]]$main_occurrence <- main_occurrence[k]
	}
	if (length(drop) > 0L) rows_list <- rows_list[-unique(drop)]
	rows_list
}

# ===== TIME-BASED MULTIMODAL SYMBOL MATCHING =====
# Layer symbols may find their counterparts in ANY main annotation of the
# same speaker (symbols of one gesture are distributed across annotation
# boundaries - e.g. mounted behind a pause). Every symbol gets an
# interpolated time; per character, layer and pooled main symbol sequences
# are aligned monotonically (DP with skip penalty). Consumption is global:
# each main symbol matches at most one layer symbol. (User decision A,
# 2026-08-10, calibrated against 702_001.)
# Handover exception (user GO 2026-08-10): a main symbol consumed by the
# TRAILING symbol block of a layer annotation stays available for a layer
# annotation of the SAME tier that starts seamlessly where the consuming
# annotation ends - the boundary symbol is written once in the main but
# serves both layer sides (close of one action, open of the next).

compute_mm_symbol_matches <- function(ann, ref_main, tier_wide = FALSE, seam_tolerance = 0.5, time_guard = !isTRUE(tier_wide), share_twins = FALSE) {
	empty <- data.frame(layer_row = integer(0), char = character(0),
	                    layer_occurrence = integer(0),
	                    main_row = integer(0), main_occurrence = integer(0))
	skip_penalty <- 1.5
	handover_tolerance <- .MARK_SEAM
	# Mondada: the rows of a turn end at the row of a pause, so a description and the marks around it no longer meet
	# in one joined row; the marks are guarded by their exact times instead (gat has the pass over the whole tier)
	# two annotations that end together are often 0.02 s apart in the file (one frame of the video)
	twin_tolerance <- 0.05
	main_rows_all <- which(ann$is_main)
	mark_chars <- unique(unlist(strsplit(
		ann$align_chars[!is.na(ann$align_chars)], "")))
	if (length(main_rows_all) == 0) return(empty)

	# Per-fragment times when the row was concatenated (score mode), plain
	# whole-row interpolation otherwise. The table also flags the trailing
	# symbol block per fragment, which drives the handover rule.
	symbol_times <- function(row, char_vector) .symbol_times_of(ann, row, char_vector)

	# A boundary of a layer tier that has no verbal mark of its own must not
	# take the mark of the next boundary. Matched row by row, every action
	# took the nearest free mark: one missing mark moved each later boundary
	# of the tier one mark on (user file 706_002, 2026-12-01). So all marks
	# of a tier are matched once together first; a mark that finds no
	# partner there, and whose seam twin finds none either, stays out of
	# the row-wise matching below.
	# Only where one row is one annotation (gat): the joined rows of the
	# mondada mode are matched as a whole already, and there the wider
	# view moved a wrap for the worse (test file 211_008).
	orphan_keys <- if (isTRUE(tier_wide)) {
		.tier_orphan_marks(ann, main_rows_all, symbol_times,
		                   skip_penalty, handover_tolerance, share_orphan = share_twins)
	} else {
		character(0)
	}

	used_main <- character(0)
	point_plan <- .point_tier_plan(ann, main_rows_all, symbol_times, skip_penalty)
	handover <- list()
	takers <- list()
	rows_list <- list()
	splits_list <- list()
	swapped_any <- FALSE

	for (i in seq_len(nrow(ann))) {
		chars <- ann$align_chars[i]
		if (is.na(chars) || nchar(chars) == 0 || is.na(ann$align_mode[i])) next
		char_vector <- strsplit(chars, "")[[1]]
		layer_symbols <- symbol_times(i, char_vector)
		if (is.null(layer_symbols)) next
		if (length(orphan_keys) > 0) {
			layer_symbols <- layer_symbols[!(paste(i, layer_symbols$char,
				layer_symbols$occurrence) %in% orphan_keys), , drop = FALSE]
			if (nrow(layer_symbols) == 0) next
		}

		arrow_lead_row <- stringr::str_detect(
			stringr::str_trim(ann$content[i]), "^[-=]*>+")
		row_penalty <- if (arrow_lead_row) 10 else skip_penalty
		point_row <- identical(ann$align_mode[i], "point")

		main_symbols <- NULL
		for (m in main_rows_all) {
			ms <- symbol_times(m, char_vector)
			if (!is.null(ms)) {
				ms$row <- m
				main_symbols <- rbind(main_symbols, ms)
			}
		}
		if (is.null(main_symbols)) next

		cluster_pass <- .match_symbol_clusters(ann, i, layer_symbols,
			main_symbols, used_main, handover)
		if (!is.null(cluster_pass$ann)) {
			ann <- cluster_pass$ann
			swapped_any <- TRUE
		}
		used_main <- cluster_pass$used_main
		handover <- cluster_pass$handover
		rows_list <- c(rows_list, cluster_pass$matches)
		splits_list <- c(splits_list, cluster_pass$splits)
		layer_symbols <- cluster_pass$layer_symbols
		if (nrow(layer_symbols) == 0) next
		pins <- cluster_pass$pins[order(cluster_pass$pins$index), , drop = FALSE]
		graphemes_i <- helper_text_graphemes_split(ann$content[i])
		non_space <- which(!stringr::str_detect(graphemes_i, "^\\s$"))
		lead_index <- if (length(non_space) == 0) NA_integer_ else non_space[1]

		for (symbol_char in unique(layer_symbols$char)) {
			layer_seq <- layer_symbols[layer_symbols$char == symbol_char, , drop = FALSE]
			# Within one row, text order IS chronological order - the
			# interpolated times only carry noise at fragment seams, so
			# sorting by time could cross two near-simultaneous marks.
			layer_seq <- layer_seq[order(layer_seq$index), , drop = FALSE]
			main_seq <- main_symbols[main_symbols$char == symbol_char, , drop = FALSE]
			# Guard BEFORE the keys are built: on an empty main_seq the
			# paste() below would still yield one key (the scalar char is
			# recycled), and indexing a 0-row frame with that length-1
			# logical materializes an all-NA row - which then reaches
			# monotone_match() as an NA time.
			if (nrow(main_seq) == 0) next
			main_keys <- paste(main_seq$row, symbol_char, main_seq$occurrence)
			# which of two equal marks side by side a mark is, read while the marks other rows took are still in the list
			if (time_guard) {
				sides <- .adjacent_mark_sides(main_seq[order(main_seq$time, main_seq$row, main_seq$index), , drop = FALSE], ann)
				main_seq$side_first <- sides$first[match(main_keys, sides$key)]
				main_seq$side_second <- sides$second[match(main_keys, sides$key)]
			}
			consumed <- main_keys %in% used_main
			if (point_row) {
				consumed <- !(paste(i, "|", main_keys) %in% point_plan$main)
				layer_seq <- layer_seq[paste(i, symbol_char, layer_seq$occurrence) %in%
				                       point_plan$layer, , drop = FALSE]
				if (nrow(layer_seq) == 0) next
			}
			shareable <- vapply(main_keys, function(key) {
				info <- handover[[key]]
				!is.null(info) && info$trailing &&
					ann$tierName[info$consumer_row] == ann$tierName[i] &&
					abs(ann$endsec[info$consumer_row] - ann$startsec[i]) <= handover_tolerance
			}, logical(1), USE.NAMES = FALSE)
			# Two verbal marks at the seam of two annotations (user file 706_002,
			# 2026-12-16: a mark ends one annotation, the same mark begins the
			# next): the opening action takes the free second mark. Shared with
			# the closing action, the second mark stayed without a partner.
			if (any(shareable) && any(!consumed)) {
				shareable <- shareable & !.free_mark_follows(ann, main_seq,
					shareable, !consumed, handover_tolerance)
			}
			# A verbal mark that an action of ANOTHER tier took at exactly the time of one of these marks is shared
			# with that mark (rule 4.6a) already here, where no free verbal mark stands at that time: left to the
			# pass at the end, the mark first took the next free verbal mark - the one of the pause row below
			# (205_016: 'tro.|' closes two descriptions, the second closed under '(0.1)|').
			main_seq$twin_time <- NA_real_
			if (time_guard && !point_row && any(consumed & !shareable) && length(takers) > 0L) {
				free <- !consumed | shareable
				layer_opens <- (layer_seq$time - layer_seq$fragment_start) < (layer_seq$fragment_end - layer_seq$time)
				layer_opens[is.na(layer_opens)] <- FALSE
				# a free mark of the other role (the opening half of two marks side by side for a mark that closes) is no partner
				lonely <- layer_seq$time[vapply(seq_len(nrow(layer_seq)), function(a) {
					fits <- free & abs(main_seq$time - layer_seq$time[a]) <= twin_tolerance &
						!(if (layer_opens[a]) main_seq$side_first & !main_seq$side_second else main_seq$side_second & !main_seq$side_first)
					!any(fits)
				}, logical(1))]
				main_edge <- (main_seq$leading %in% TRUE) | (main_seq$trailing %in% TRUE)
				for (b in which(consumed & !shareable)) {
					if (length(lonely) == 0L) break
					for (taker in takers) {
						if (taker$char != symbol_char || taker$main_row != main_seq$row[b] || taker$main_occurrence != main_seq$occurrence[b] ||
						    is.na(taker$time)) next
						if (!identical(as.character(taker$tier), as.character(ann$tierName[i]))) {
							if (any(abs(lonely - taker$time) <= twin_tolerance)) main_seq$twin_time[b] <- taker$time
						} else if (taker$row != i && main_edge[b] && abs(taker$time - main_seq$time[b]) > twin_tolerance &&
						           any(abs(lonely - main_seq$time[b]) <= twin_tolerance)) {
							# the earlier action of the tier took the mark from a distance (its end lies before the mark), this
							# one begins exactly there: the mark closes the one and opens the other (208_037 '+(-)')
							main_seq$twin_time[b] <- main_seq$time[b]
						}
					}
				}
			}
			main_seq <- main_seq[!consumed | shareable | !is.na(main_seq$twin_time), , drop = FALSE]
			if (nrow(main_seq) == 0) next
			# Same guard for the main side: per row, lift time inversions
			# (fragment-seam interpolation noise) up to text order before
			# sorting, and break time ties by text position.
			main_seq <- main_seq[order(main_seq$row, main_seq$index), , drop = FALSE]
			main_seq$time <- stats::ave(main_seq$time, main_seq$row,
			                            FUN = cummax)
			main_seq <- main_seq[order(main_seq$time, main_seq$row,
			                           main_seq$index), , drop = FALSE]

			segment <- if (nrow(pins) == 0) rep(0L, nrow(layer_seq)) else
				findInterval(layer_seq$index, pins$index)
			taken_now <- character(0)
			for (g in sort(unique(segment))) {
				seg_layer <- layer_seq[segment == g, , drop = FALSE]
				lower <- if (g == 0L) -Inf else pins$time[g]
				upper <- if (g >= nrow(pins)) Inf else pins$time[g + 1L]
				seg_main <- main_seq[main_seq$time >= lower &
				                     main_seq$time <= upper, , drop = FALSE]
				if (nrow(seg_main) > 0 && length(taken_now) > 0) {
					seg_keys <- paste(seg_main$row, symbol_char,
					                  seg_main$occurrence)
					seg_main <- seg_main[!(seg_keys %in% taken_now), ,
					                     drop = FALSE]
				}
				if (nrow(seg_main) == 0) next
				assignment <- monotone_match(seg_layer$time, seg_main$time,
				                             row_penalty, extra = .adjacent_mark_cost(seg_layer, seg_main, 0.5, ann) +
				                             	(if (time_guard) .exact_partner_cost(seg_layer, seg_main, row_penalty) +
				                             		.twin_only_cost(seg_layer, seg_main, twin_tolerance) else 0))
				# a mark inside the text of a description has no time of its own, only its place in the text. Left
				# without a partner between two matched marks, it takes the one verbal mark that is free between
				# theirs (208_037 "+touches ...+ +": the second mark stood under nothing)
				for (k in which(is.na(assignment))) {
					if (k >= nrow(seg_layer) || !isTRUE(seg_layer$fragment_end[k] == seg_layer$fragment_end[k + 1L]) ||
					    !isTRUE(seg_layer$time[k] < seg_layer$fragment_end[k])) next
					before <- assignment[seq_len(k - 1L)]; before <- before[!is.na(before)]
					behind <- assignment[k:length(assignment)]; behind <- behind[!is.na(behind)]
					if (length(before) == 0L || length(behind) == 0L) next
					free <- setdiff(seq_len(nrow(seg_main)), assignment[!is.na(assignment)])
					free <- free[free > max(before) & free < min(behind) & seg_main$time[free] >= seg_layer$fragment_start[k] - 0.5 &
					             seg_main$time[free] <= seg_layer$fragment_end[k] + 0.5]
					if (length(free) == 1L) assignment[k] <- free
				}
				assignment <- .join_seam_twins(assignment, seg_layer, seg_main,
					ann, mark_chars, handover_tolerance, row_penalty, share_orphan = share_twins)
				assignment <- .apply_edge_tie_break(assignment, seg_layer,
					seg_main, ann, lead_index)
				for (k in seq_along(assignment)) {
					if (is.na(assignment[k])) next
					m_idx <- assignment[k]
					rows_list[[length(rows_list) + 1]] <- list(
						layer_row = i, char = symbol_char,
						layer_occurrence = seg_layer$occurrence[k],
						main_row = seg_main$row[m_idx],
						main_occurrence = seg_main$occurrence[m_idx])
					key <- paste(seg_main$row[m_idx], symbol_char,
					             seg_main$occurrence[m_idx])
					taken_now <- c(taken_now, key)
					takers[[length(takers) + 1L]] <- list(char = symbol_char, row = i,
						leading = isTRUE(seg_layer$leading[k]), trailing = isTRUE(seg_layer$trailing[k]),
						fragment_start = seg_layer$fragment_start[k], fragment_end = seg_layer$fragment_end[k],
						tier = ann$tierName[i], time = .mark_edge_time(seg_layer)[k],
						main_row = seg_main$row[m_idx],
						main_occurrence = seg_main$occurrence[m_idx])
					if (point_row) next
					if (key %in% used_main) {
						handover[[key]] <- NULL
					} else {
						used_main <- c(used_main, key)
						handover[[key]] <- list(
							consumer_row = i,
							trailing = isTRUE(seg_layer$trailing[k]))
					}
				}
			}
		}
	}
	# Two layer tiers at one verbal symbol (user 2026-12-16): actions of two
	# tiers that begin or end together are often marked ONCE in the verbal
	# line. A layer symbol that found no verbal symbol of its own takes the
	# one of the same symbol of another tier at the same time. Where the
	# verbal line holds two marks, each tier keeps its own (matched above).
	if (length(takers) > 0) {
		matched_keys <- vapply(rows_list, function(x) paste(x$layer_row, x$char,
			x$layer_occurrence), character(1))
		taker_char <- vapply(takers, function(x) x$char, character(1))
		taker_tier <- vapply(takers, function(x) as.character(x$tier), character(1))
		taker_time <- vapply(takers, function(x) as.numeric(x$time), numeric(1)); taker_row <- vapply(takers, function(x) as.integer(x$row), integer(1))
		for (i in seq_len(nrow(ann))) {
			chars <- ann$align_chars[i]
			if (is.na(chars) || nchar(chars) == 0 || is.na(ann$align_mode[i])) next
			# image marks keep their own placing (one row of marks per turn)
			if (identical(ann$align_mode[i], "point")) next
			layer_symbols <- symbol_times(i, strsplit(chars, "")[[1]])
			if (is.null(layer_symbols)) next
			for (k in seq_len(nrow(layer_symbols))) {
				if (paste(i, layer_symbols$char[k], layer_symbols$occurrence[k]) %in%
				    matched_keys) next
				apart <- abs(taker_time - .mark_edge_time(layer_symbols)[k])
				near <- which(taker_char == layer_symbols$char[k] &
					(taker_tier != as.character(ann$tierName[i]) | taker_row != i) &
					!is.na(apart) & apart <= handover_tolerance)
				if (length(near) == 0) next
				twin <- takers[[near[which.min(apart[near])]]]
				rows_list[[length(rows_list) + 1]] <- list(
					layer_row = i, char = layer_symbols$char[k],
					layer_occurrence = layer_symbols$occurrence[k],
					main_row = twin$main_row,
					main_occurrence = twin$main_occurrence)
			}
		}
	}
	rows_list <- .seam_orphans_share(rows_list, takers, ann, symbol_times, seam_tolerance, handover_tolerance)
	rows_list <- .inner_orphans_place(rows_list, ann, symbol_times, main_rows_all)
	if (length(rows_list) > 0) {
		main_keys <- vapply(rows_list, function(x) paste(x$main_row, x$char, x$main_occurrence), character(1))
		for (b in seq_along(rows_list)) {
			opening <- rows_list[[b]]
			if (identical(ann$align_mode[opening$layer_row], "point")) next
			shared <- vapply(seq_along(rows_list), function(o) o != b && main_keys[o] == main_keys[b] &&
				((rows_list[[o]]$layer_row != opening$layer_row && opening$layer_occurrence == 1L) ||
				(rows_list[[o]]$layer_row == opening$layer_row && rows_list[[o]]$layer_occurrence == opening$layer_occurrence - 1L)), logical(1))
			if (!any(shared)) next
			own <- which(vapply(rows_list, function(y) y$layer_row == opening$layer_row && y$char == opening$char &&
				y$layer_occurrence == opening$layer_occurrence + 1L, logical(1)))
			if (length(own) != 1L) next
			closing <- rows_list[[own]]
			layer_marks <- symbol_times(opening$layer_row, opening$char)
			open_time <- layer_marks$time[layer_marks$occurrence == opening$layer_occurrence][1]
			if (is.na(open_time)) next
			if (closing$main_row == opening$main_row) next
			marks_there <- symbol_times(closing$main_row, opening$char)
			if (is.null(marks_there)) next
			close_time <- marks_there$time[marks_there$occurrence == closing$main_occurrence][1]
			free <- marks_there[!(paste(closing$main_row, marks_there$char, marks_there$occurrence) %in% main_keys) &
				marks_there$time < close_time & abs(marks_there$time - open_time) <= 0.15, , drop = FALSE]
			if (nrow(free) == 0L) next
			pick <- free[which.min(abs(free$time - open_time)), , drop = FALSE]
			rows_list[[b]]$main_row <- closing$main_row
			rows_list[[b]]$main_occurrence <- pick$occurrence
			main_keys[b] <- paste(closing$main_row, opening$char, pick$occurrence)
		}
	}
	# The marks of one tier keep their order: every row is matched on its own, and where a pause is a row of its own two
	# actions of a tier that follow each other took their marks crosswise (208_034: the dots that begin at "aVAN#zo"
	# stood under the pause line, the step that begins in the pause under "aVAN#zo"). The two change places.
	if (isTRUE(time_guard) && length(rows_list) > 1L) {
		cross_time <- function(row, char, occurrence) {
			marks <- symbol_times(row, char)
			if (is.null(marks)) return(NA_real_)
			hit <- marks$time[marks$char == char & marks$occurrence == occurrence]
			if (length(hit) == 0L) NA_real_ else hit[1]
		}
		entry_layer <- vapply(rows_list, function(x) cross_time(x$layer_row, x$char, x$layer_occurrence), numeric(1))
		entry_main <- vapply(rows_list, function(x) cross_time(x$main_row, x$char, x$main_occurrence), numeric(1))
		entry_tier <- vapply(rows_list, function(x) as.character(ann$tierName[x$layer_row]), character(1))
		entry_point <- vapply(rows_list, function(x) identical(ann$align_mode[x$layer_row], "point"), logical(1))
		for (a in seq_along(rows_list)) {
			for (b in seq_along(rows_list)) {
				if (a == b || entry_point[a] || entry_point[b] || entry_tier[a] != entry_tier[b] ||
				    rows_list[[a]]$char != rows_list[[b]]$char || rows_list[[a]]$layer_row == rows_list[[b]]$layer_row) next
				if (anyNA(c(entry_layer[c(a, b)], entry_main[c(a, b)]))) next
				if (!(entry_layer[a] < entry_layer[b] - 0.05 && entry_main[a] > entry_main[b] + 0.05)) next
				# only where both come nearer to their marks: a mark that found its partner a second away, beyond the
				# marks of the next action, gains nothing and would take that action's mark (208_001 "com|o una")
				if (abs(entry_layer[a] - entry_main[b]) + abs(entry_layer[b] - entry_main[a]) >
				    abs(entry_layer[a] - entry_main[a]) + abs(entry_layer[b] - entry_main[b]) - 0.05) next
				keep <- rows_list[[a]][c("main_row", "main_occurrence")]
				rows_list[[a]][c("main_row", "main_occurrence")] <- rows_list[[b]][c("main_row", "main_occurrence")]
				rows_list[[b]][c("main_row", "main_occurrence")] <- keep
				entry_main[c(a, b)] <- entry_main[c(b, a)]
			}
		}
	}
	rows_list <- .pairs_keep_order(rows_list, ann, .MARK_SEAM)
	result_frame <- if (length(rows_list) == 0) {
		empty
	} else {
		data.frame(
			layer_row = vapply(rows_list, function(x) as.integer(x$layer_row), integer(1)),
			char = vapply(rows_list, function(x) x$char, character(1)),
			layer_occurrence = vapply(rows_list,
				function(x) as.integer(x$layer_occurrence), integer(1)),
			main_row = vapply(rows_list, function(x) as.integer(x$main_row), integer(1)),
			main_occurrence = vapply(rows_list,
				function(x) as.integer(x$main_occurrence), integer(1)))
	}
	if (length(splits_list) > 0) {
		attr(result_frame, "cluster_splits") <- data.frame(
			layer_row = vapply(splits_list, function(x) as.integer(x$layer_row), integer(1)),
			cluster = vapply(splits_list, function(x) x$cluster, character(1)),
			tier = vapply(splits_list, function(x) x$tier, character(1)),
			startsec = vapply(splits_list, function(x) as.numeric(x$startsec), numeric(1)),
			endsec = vapply(splits_list, function(x) as.numeric(x$endsec), numeric(1)))
	}
	if (swapped_any) {
		attr(result_frame, "ann_updated") <- ann
	}
	result_frame
}

.match_symbol_clusters <- function(ann, layer_row, layer_symbols,
                                   main_symbols, used_main, handover) {
	tie_tolerance <- 0.05
	result <- list(ann = NULL, layer_symbols = layer_symbols,
	               used_main = used_main, handover = handover,
	               matches = list(), splits = list(),
	               pins = data.frame(index = integer(0), time = numeric(0)))
	if (nrow(layer_symbols) < 2) return(result)
	ls <- layer_symbols[order(layer_symbols$index), , drop = FALSE]
	run_id <- cumsum(c(1L, diff(ls$index) != 1L))
	if (!any(table(run_id) >= 2L)) {
		result$layer_symbols <- ls
		return(result)
	}
	graphemes_layer <- helper_text_graphemes_split(ann$content[layer_row])
	keep_layer <- rep(TRUE, nrow(ls))
	runs <- list()
	for (rid in unique(run_id)) {
		members <- which(run_id == rid)
		if (length(members) < 2L) next
		seq_chars <- ls$char[members]
		if (anyDuplicated(seq_chars) > 0L) next
		lead_g <- graphemes_layer[seq_len(max(0L, ls$index[members[1]] - 1L))]
		runs[[length(runs) + 1L]] <- list(
			members = members, seq_chars = seq_chars,
			cluster_time = ls$time[members[1]],
			cluster_open = length(lead_g) == 0 ||
				all(stringr::str_detect(lead_g, "^\\s$")),
			cluster_close = all(ls$trailing[members]))
	}
	if (length(runs) == 0) {
		result$layer_symbols <- ls
		return(result)
	}
	pending <- rep(TRUE, length(runs))
	assigned_times <- rep(NA_real_, length(runs))
	while (any(pending)) {
		best_index <- NA_integer_
		best_dist <- Inf
		best_candidates <- NULL
		for (ri in which(pending)) {
			run <- runs[[ri]]
			earlier <- assigned_times[seq_len(ri - 1L)]
			later <- if (ri < length(runs)) {
				assigned_times[(ri + 1L):length(runs)]
			} else {
				numeric(0)
			}
			t_lo <- if (all(is.na(earlier))) -Inf else max(earlier, na.rm = TRUE)
			t_hi <- if (all(is.na(later))) Inf else min(later, na.rm = TRUE)
			candidates <- list()
			for (m in unique(main_symbols$row)) {
				found <- .find_cluster_in_main(ann, m, run$cluster_time,
					run$seq_chars, main_symbols,
					result$used_main, result$handover)
				for (f in found) {
					if (f$time < t_lo || f$time > t_hi) next
					candidates[[length(candidates) + 1L]] <- f
				}
			}
			if (length(candidates) == 0) next
			dists <- vapply(candidates,
				function(cand) abs(cand$time - run$cluster_time), numeric(1))
			if (min(dists) < best_dist) {
				best_dist <- min(dists)
				best_index <- ri
				best_candidates <- candidates
			}
		}
		if (is.na(best_index)) {
			for (ri in which(pending)) {
				result$splits[[length(result$splits) + 1L]] <- list(
					layer_row = layer_row,
					cluster = paste(runs[[ri]]$seq_chars, collapse = ""),
					tier = as.character(ann$tierName[layer_row]),
					startsec = ann$startsec[layer_row],
					endsec = ann$endsec[layer_row])
			}
			break
		}
		run <- runs[[best_index]]
		pending[best_index] <- FALSE
		candidates <- best_candidates
		dists <- vapply(candidates,
			function(cand) abs(cand$time - run$cluster_time), numeric(1))
		ranked <- order(dists)
		chosen <- candidates[[ranked[1]]]
		if (length(ranked) >= 2L &&
		    abs(dists[ranked[1]] - dists[ranked[2]]) < tie_tolerance) {
			tied <- candidates[dists - min(dists) < tie_tolerance]
			edge_dist <- vapply(tied, function(cand) {
				if (run$cluster_open && !run$cluster_close) {
					abs(ann$startsec[cand$row] - run$cluster_time)
				} else {
					abs(ann$endsec[cand$row] - run$cluster_time)
				}
			}, numeric(1))
			chosen <- tied[[which.min(edge_dist)]]
		}
		if (length(chosen$bracket_indices) > 0) {
			relocated <- .relocate_cluster_brackets(ann, chosen)
			if (is.null(relocated)) {
				chosen <- NULL
			} else {
				ann <- relocated
				result$ann <- ann
			}
		}
		if (is.null(chosen)) {
			result$splits[[length(result$splits) + 1L]] <- list(
				layer_row = layer_row,
				cluster = paste(run$seq_chars, collapse = ""),
				tier = as.character(ann$tierName[layer_row]),
				startsec = ann$startsec[layer_row],
				endsec = ann$endsec[layer_row])
			next
		}
		assigned_times[best_index] <- chosen$time
		members <- run$members
		for (k in seq_along(members)) {
			member <- members[k]
			key <- paste(chosen$row, ls$char[member], chosen$occurrences[k])
			result$matches[[length(result$matches) + 1L]] <- list(
				layer_row = layer_row, char = ls$char[member],
				layer_occurrence = ls$occurrence[member],
				main_row = chosen$row,
				main_occurrence = chosen$occurrences[k])
			if (key %in% result$used_main) {
				result$handover[[key]] <- NULL
			} else {
				result$used_main <- c(result$used_main, key)
				result$handover[[key]] <- list(consumer_row = layer_row,
				                               trailing = isTRUE(ls$trailing[member]))
			}
			result$pins <- rbind(result$pins,
				data.frame(index = ls$index[member], time = chosen$times[k]))
		}
		keep_layer[members] <- FALSE
	}
	result$layer_symbols <- ls[keep_layer, , drop = FALSE]
	result
}

.find_cluster_in_main <- function(ann, main_row, cluster_time, seq_chars,
                                  main_symbols, used_main, handover) {
	handover_tolerance <- .MARK_SEAM
	graphemes <- helper_text_graphemes_split(ann$content[main_row])
	ms_row <- main_symbols[main_symbols$row == main_row, , drop = FALSE]
	if (nrow(ms_row) == 0) return(list())
	usable <- function(key) {
		if (!(key %in% used_main)) return(TRUE)
		info <- handover[[key]]
		!is.null(info) && info$trailing &&
			abs(ann$endsec[info$consumer_row] - cluster_time) <=
				handover_tolerance
	}
	starts <- ms_row[ms_row$char == seq_chars[1], , drop = FALSE]
	out <- list()
	for (s in seq_len(nrow(starts))) {
		if (!usable(paste(main_row, seq_chars[1], starts$occurrence[s]))) next
		indices <- starts$index[s]
		occurrences <- starts$occurrence[s]
		times <- starts$time[s]
		brackets <- integer(0)
		pos <- starts$index[s] + 1L
		ok <- TRUE
		for (k in seq_along(seq_chars)[-1]) {
			while (pos <= length(graphemes) && graphemes[pos] %in% c("[", "]")) {
				brackets <- c(brackets, pos)
				pos <- pos + 1L
			}
			if (pos > length(graphemes) || graphemes[pos] != seq_chars[k]) {
				ok <- FALSE
				break
			}
			hit <- ms_row[ms_row$char == seq_chars[k] & ms_row$index == pos, ,
			              drop = FALSE]
			if (nrow(hit) == 0) {
				ok <- FALSE
				break
			}
			if (!usable(paste(main_row, seq_chars[k], hit$occurrence[1]))) {
				ok <- FALSE
				break
			}
			indices <- c(indices, pos)
			occurrences <- c(occurrences, hit$occurrence[1])
			times <- c(times, hit$time[1])
			pos <- pos + 1L
		}
		if (!ok) next
		out[[length(out) + 1L]] <- list(row = main_row,
			occurrences = occurrences, indices = indices, times = times,
			bracket_indices = brackets, time = starts$time[s])
	}
	out
}

.relocate_cluster_brackets <- function(ann, chosen) {
	main_row <- chosen$row
	graphemes <- helper_text_graphemes_split(ann$content[main_row])
	span_from <- min(chosen$indices)
	span_to <- max(chosen$indices)
	span <- span_from:span_to
	span_chars <- graphemes[span]
	closing <- span_chars[span_chars == "]"]
	opening <- span_chars[span_chars == "["]
	body <- span_chars[!(span_chars %in% c("[", "]"))]
	new_span <- c(closing, body, opening)
	fragments <- if (!is.null(ann$fragments)) ann$fragments[[main_row]] else NULL
	fragment_hit <- NA_integer_
	if (!is.null(fragments) && nrow(fragments) > 0) {
		offset <- 0L
		for (f in seq_len(nrow(fragments))) {
			sep_len <- length(helper_text_graphemes_split(fragments$sep_before[f]))
			content_len <- if (is.na(fragments$content[f])) 0L else
				length(helper_text_graphemes_split(fragments$content[f]))
			from_f <- offset + sep_len + 1L
			to_f <- offset + sep_len + content_len
			if (span_from >= from_f && span_to <= to_f) {
				fragment_hit <- f
				fragment_local_from <- span_from - offset - sep_len
				fragment_local_to <- span_to - offset - sep_len
				break
			}
			offset <- to_f
		}
		if (is.na(fragment_hit)) return(NULL)
	}
	old_body_positions <- span[!(span_chars %in% c("[", "]"))]
	old_open_positions <- span[span_chars == "["]
	new_positions <- integer(0)
	new_positions[old_body_positions - span_from + 1L] <- 0L
	position_map <- list()
	cursor <- span_from + length(closing)
	for (old_pos in span) {
		if (graphemes[old_pos] %in% c("[", "]")) next
		position_map[[as.character(old_pos)]] <- cursor
		cursor <- cursor + 1L
	}
	for (old_pos in old_open_positions) {
		position_map[[as.character(old_pos)]] <- cursor
		cursor <- cursor + 1L
	}
	graphemes[span] <- new_span
	ann$content[main_row] <- paste(graphemes, collapse = "")
	if (!is.na(fragment_hit) && !is.null(fragments)) {
		fragment_graphemes <- helper_text_graphemes_split(fragments$content[fragment_hit])
		fragment_graphemes[fragment_local_from:fragment_local_to] <- new_span
		fragments$content[fragment_hit] <- paste(fragment_graphemes, collapse = "")
		ann$fragments[[main_row]] <- fragments
	}
	if (!is.null(ann$symbol_times_table)) {
		times_table <- ann$symbol_times_table[[main_row]]
		if (!is.null(times_table) && nrow(times_table) > 0) {
			for (r in seq_len(nrow(times_table))) {
				mapped <- position_map[[as.character(times_table$index[r])]]
				if (!is.null(mapped)) times_table$index[r] <- mapped
			}
			ann$symbol_times_table[[main_row]] <- times_table
		}
	}
	ann
}

.apply_edge_tie_break <- function(assignment, seg_layer, seg_main, ann,
                                  lead_index) {
	tie_tolerance <- 0.05
	for (k in seq_along(assignment)) {
		if (is.na(assignment[k])) next
		m_idx <- assignment[k]
		symbol_time <- seg_layer$time[k]
		closing <- isTRUE(seg_layer$trailing[k])
		# In a row joined from several annotations every annotation has an
		# opening mark, and the edge of a verbal mark is the edge of ITS
		# annotation, not of the joined row: without both, the open of an
		# action that starts with an annotation went to the closing mark of
		# the annotation before it (user file 706_002, 2026-12-01).
		opening <- !closing && (isTRUE(seg_layer$index[k] == lead_index) ||
		                        isTRUE(seg_layer$leading[k]))
		if (!closing && !opening) next
		fits <- function(j) {
			if (closing) {
				isTRUE(seg_main$trailing[j]) &&
					abs(seg_main$fragment_end[j] - symbol_time) <=
						tie_tolerance
			} else {
				!isTRUE(seg_main$trailing[j]) &&
					abs(seg_main$fragment_start[j] - symbol_time) <=
						tie_tolerance
			}
		}
		if (fits(m_idx)) next
		earlier <- assignment[seq_len(k - 1L)]
		earlier <- earlier[!is.na(earlier)]
		later <- if (k < length(assignment)) {
			assignment[(k + 1L):length(assignment)]
		} else {
			integer(0)
		}
		later <- later[!is.na(later)]
		lower <- if (length(earlier) == 0) 0L else max(earlier)
		upper <- if (length(later) == 0) nrow(seg_main) + 1L else min(later)
		free <- setdiff(seq_len(nrow(seg_main)), assignment[!is.na(assignment)])
		free <- free[free > lower & free < upper]
		free <- free[abs(seg_main$time[free] - seg_main$time[m_idx]) <=
			tie_tolerance]
		free <- free[vapply(free, fits, logical(1))]
		if (length(free) == 0) next
		assignment[k] <- free[which.min(abs(seg_main$time[free] - symbol_time))]
	}
	assignment
}

# Times of the marks of one row: per fragment when the row was joined from
# several annotations, plain interpolation over the row otherwise. The
# table also flags the leading and the trailing block of each fragment.
.symbol_times_of <- function(ann, row, char_vector) {
	table_row <- if (!is.null(ann$symbol_times_table)) {
		ann$symbol_times_table[[row]]
	} else {
		NULL
	}
	if (!is.null(table_row)) {
		hits <- table_row[table_row$char %in% char_vector, , drop = FALSE]
		if (nrow(hits) == 0) return(NULL)
		return(data.frame(char = hits$char, occurrence = hits$occurrence,
		                  time = hits$time, index = hits$index,
		                  trailing = hits$trailing_candidate,
		                  leading = hits$flush_candidate,
		                  fragment_start = hits$fragment_start,
		                  fragment_end = hits$fragment_end))
	}
	graphemes <- helper_text_graphemes_split(ann$content[row])
	hits <- which(graphemes %in% char_vector)
	if (length(hits) == 0) return(NULL)
	occurrence <- stats::ave(seq_along(hits), graphemes[hits],
	                         FUN = seq_along)
	duration <- max(ann$endsec[row] - ann$startsec[row], 0)
	times <- ann$startsec[row] +
		duration * (hits - 1L) / max(length(graphemes) - 1L, 1L)
	word_positions <- which(!(graphemes %in% char_vector) &
	                        !stringr::str_detect(graphemes, "^\\s$"))
	trailing_from <- if (length(word_positions) == 0) {
		1L
	} else {
		max(word_positions) + 1L
	}
	data.frame(char = graphemes[hits], occurrence = occurrence,
	           time = times, index = hits,
	           trailing = hits >= trailing_from,
	           leading = FALSE,
	           fragment_start = ann$startsec[row],
	           fragment_end = ann$endsec[row])
}

# Layer rows that open at a seam without a verbal mark: the row closes the
# action before it of the same tier at the same point in time, and neither
# the closing nor the opening mark finds a verbal mark when the tier is
# matched as a whole.
.unmarked_seam_rows <- function(ann, anchor_char_set) {
	timed <- .attach_symbol_time_tables(ann, NULL, anchor_char_set)
	tolerance <- .MARK_SEAM
	keys <- .tier_orphan_marks(timed, which(timed$is_main),
		function(row, char_vector) .symbol_times_of(timed, row, char_vector),
		1.5, tolerance)
	if (length(keys) == 0) return(integer(0))
	rows <- integer(0)
	layer_rows <- which(!timed$is_main & !is.na(timed$content))
	for (tier in unique(timed$tierName[layer_rows])) {
		rows_t <- layer_rows[timed$tierName[layer_rows] == tier]
		rows_t <- rows_t[order(timed$startsec[rows_t])]
		for (k in seq_along(rows_t)[-1L]) {
			second <- rows_t[k]
			first <- rows_t[k - 1L]
			if (abs(timed$startsec[second] - timed$endsec[first]) > tolerance) next
			table_a <- timed$symbol_times_table[[first]]
			table_b <- timed$symbol_times_table[[second]]
			if (is.null(table_a) || is.null(table_b)) next
			closing <- table_a[table_a$trailing_candidate, , drop = FALSE]
			opening <- table_b[table_b$flush_candidate, , drop = FALSE]
			if (nrow(closing) == 0 || nrow(opening) == 0) next
			closing <- closing[which.max(closing$index), , drop = FALSE]
			opening <- opening[which.min(opening$index), , drop = FALSE]
			if (closing$char != opening$char) next
			if (paste(first, closing$char, closing$occurrence) %in% keys &&
			    paste(second, opening$char, opening$occurrence) %in% keys) {
				rows <- c(rows, second)
			}
		}
	}
	rows
}

# Marks side by side mean one point in time (rule 0.3): a mark in the block of marks that begins or ends its
# annotation stands at that edge, whatever its place among the characters says ('++ klickt 2x auf SP+': the
# second mark was 0.16 s late by its place, and the mark that closes the action before found no twin in it).
.mark_edge_time <- function(symbols) {
	time <- symbols$time
	at_start <- symbols$leading %in% TRUE & !is.na(symbols$fragment_start)
	at_end <- !at_start & symbols$trailing %in% TRUE & !is.na(symbols$fragment_end)
	time[at_start] <- symbols$fragment_start[at_start]
	time[at_end] <- symbols$fragment_end[at_end]
	time
}

# An action that ends where the next action of its tier begins, marked once in the talk: the mark that closes
# found no verbal mark of its own (matched with the whole tier it is an orphan, and it must not take the mark of
# the next boundary), the mark that opens the next action has one. Within the tolerance that makes equal marks
# one (0.5 s) the two are one point in time and share the verbal mark; the same for an opening mark behind a
# matched closing one. Printed without it, the action closed in the line it began in although it runs on for
# seconds (706_002 'squeezes SB': 8 s; 208_037 '+touches ...+ +').
.seam_orphans_share <- function(rows_list, takers, ann, symbol_times, tolerance, twin_tolerance) {
	if (length(takers) == 0L) return(rows_list)
	matched <- vapply(rows_list, function(x) paste(x$layer_row, x$char, x$layer_occurrence), character(1))
	taker <- data.frame(
		char = vapply(takers, function(x) x$char, character(1)),
		tier = vapply(takers, function(x) as.character(x$tier), character(1)),
		time = vapply(takers, function(x) as.numeric(x$time), numeric(1)),
		leading = vapply(takers, function(x) isTRUE(x$leading), logical(1)),
		trailing = vapply(takers, function(x) isTRUE(x$trailing), logical(1)),
		row = vapply(takers, function(x) as.integer(x$row), integer(1)),
		fragment_start = vapply(takers, function(x) as.numeric(x$fragment_start), numeric(1)),
		fragment_end = vapply(takers, function(x) as.numeric(x$fragment_end), numeric(1)),
		stringsAsFactors = FALSE)
	layer_rows <- which(!is.na(ann$align_chars) & nzchar(ann$align_chars) & !is.na(ann$align_mode) &
	                    !(ann$align_mode %in% "point") & !(ann$is_main %in% TRUE))
	tables <- lapply(layer_rows, function(i) symbol_times(i, strsplit(ann$align_chars[i], "")[[1]]))
	for (p in seq_along(layer_rows)) {
		i <- layer_rows[p]
		symbols <- tables[[p]]
		if (is.null(symbols)) next
		edge <- .mark_edge_time(symbols)
		# the actions of the tier: only the one directly behind (in front of) this one is its neighbour
		of_tier <- do.call(rbind, tables[as.character(ann$tierName[layer_rows]) == as.character(ann$tierName[i])])
		for (k in seq_len(nrow(symbols))) {
			if (paste(i, symbols$char[k], symbols$occurrence[k]) %in% matched) next
			opens <- symbols$leading[k] %in% TRUE
			closes <- symbols$trailing[k] %in% TRUE
			if (opens == closes) next
			# of several equal marks in the block at the edge only the outermost one is the boundary
			same <- symbols$char == symbols$char[k] & symbols$fragment_start == symbols$fragment_start[k]
			if (closes && any(same & symbols$index > symbols$index[k])) next
			if (opens && any(same & symbols$index < symbols$index[k])) next
			# from the end of this action to the beginning of the next one (or back from its beginning to the end before)
			apart <- if (closes) taker$time - edge[k] else edge[k] - taker$time
			neighbour <- if (closes) {
				starts <- of_tier$fragment_start[of_tier$fragment_start >= symbols$fragment_end[k] - twin_tolerance]
				length(starts) > 0L & taker$fragment_start == suppressWarnings(min(starts))
			} else {
				ends <- of_tier$fragment_end[of_tier$fragment_end <= symbols$fragment_start[k] + twin_tolerance]
				length(ends) > 0L & taker$fragment_end == suppressWarnings(max(ends))
			}
			# marks side by side in one row are one printed mark already; twins of two rows at one time share above
			near <- which(taker$char == symbols$char[k] & taker$tier == as.character(ann$tierName[i]) & taker$row != i &
				(if (closes) taker$leading & !taker$trailing else taker$trailing & !taker$leading) & neighbour %in% TRUE &
				!is.na(apart) & apart >= -twin_tolerance & apart <= tolerance)
			if (length(near) == 0L) next
			twin <- takers[[near[which.min(abs(apart[near]))]]]
			rows_list[[length(rows_list) + 1L]] <- list(layer_row = i, char = symbols$char[k],
				layer_occurrence = symbols$occurrence[k], main_row = twin$main_row, main_occurrence = twin$main_occurrence)
			matched <- c(matched, paste(i, symbols$char[k], symbols$occurrence[k]))
		}
	}
	rows_list
}

# A mark inside the text of a description has no time of its own, only its place in the text. Left without a
# partner between two matched marks of its annotation, it takes the one verbal mark that is free between
# theirs. Asked once more after the marks at the seams found their partners: the mark behind it may have got
# its verbal mark only there (208_037 '+touches ...+ +').
.inner_orphans_place <- function(rows_list, ann, symbol_times, main_rows_all) {
	if (length(rows_list) == 0L) return(rows_list)
	key_of <- function(x) paste(x$layer_row, x$char, x$layer_occurrence)
	for (i in unique(vapply(rows_list, function(x) as.integer(x$layer_row), integer(1)))) {
		chars <- ann$align_chars[i]
		if (is.na(chars) || nchar(chars) == 0 || is.na(ann$align_mode[i]) || identical(ann$align_mode[i], "point")) next
		for (char in strsplit(chars, "")[[1]]) {
			symbols <- symbol_times(i, char)
			if (is.null(symbols) || nrow(symbols) < 3L) next
			symbols <- symbols[order(symbols$index), , drop = FALSE]
			main <- .point_marks_by_time(main_rows_all, char, symbol_times)
			if (is.null(main)) next
			main_key <- paste(main$row, char, main$occurrence)
			for (k in seq_len(nrow(symbols) - 1L)[-1L]) {
				matched <- vapply(rows_list, key_of, character(1))
				if (paste(i, char, symbols$occurrence[k]) %in% matched) next
				if (!isTRUE(symbols$fragment_end[k] == symbols$fragment_end[k + 1L]) ||
				    !isTRUE(symbols$time[k] < symbols$fragment_end[k]) || symbols$leading[k] %in% TRUE) next
				partner <- function(ks) {
					hit <- match(paste(i, char, symbols$occurrence[ks]), matched)
					hit <- hit[!is.na(hit)]
					match(vapply(rows_list[hit], function(x) paste(x$main_row, char, x$main_occurrence), character(1)), main_key)
				}
				before <- partner(seq_len(k - 1L)); behind <- partner((k + 1L):nrow(symbols))
				before <- before[!is.na(before)]; behind <- behind[!is.na(behind)]
				if (length(before) == 0L || length(behind) == 0L) next
				used <- vapply(rows_list, function(x) paste(x$main_row, x$char, x$main_occurrence), character(1))
				free <- which(!(main_key %in% used) & seq_along(main_key) > max(before) & seq_along(main_key) < min(behind) &
					main$time >= symbols$fragment_start[k] - 0.5 & main$time <= symbols$fragment_end[k] + 0.5)
				if (length(free) != 1L) next
				rows_list[[length(rows_list) + 1L]] <- list(layer_row = i, char = char, layer_occurrence = symbols$occurrence[k],
					main_row = main$row[free], main_occurrence = main$occurrence[free])
			}
		}
	}
	rows_list
}

# The marks of a layer tier that find no verbal mark when all rows of the
# tier are matched together, as keys "row char occurrence". A mark whose
# seam twin (the close of one action and the open of the next, one point
# in time) finds a partner is none of them: the twins share that mark.
.tier_orphan_marks <- function(ann, main_rows_all, symbol_times, penalty,
                               tolerance, share_orphan = FALSE) {
	keys <- character(0)
	mark_chars <- unique(unlist(strsplit(
		ann$align_chars[!is.na(ann$align_chars)], "")))
	# a picture mark is a point, not the edge of an action: no boundary to lose
	layer_rows <- which(!ann$is_main & !is.na(ann$align_chars) &
	                    nzchar(ann$align_chars) & !is.na(ann$align_mode) &
	                    !(ann$align_mode %in% "point"))
	for (tier in unique(ann$tierName[layer_rows])) {
		rows_t <- layer_rows[ann$tierName[layer_rows] == tier]
		if (length(rows_t) < 2L) next
		rows_t <- rows_t[order(ann$startsec[rows_t])]
		for (symbol_char in unique(unlist(strsplit(ann$align_chars[rows_t], "")))) {
			layer_seq <- NULL
			for (r in rows_t) {
				found <- symbol_times(r, symbol_char)
				if (is.null(found)) next
				found <- found[order(found$index), , drop = FALSE]
				found$row <- r
				layer_seq <- rbind(layer_seq, found)
			}
			if (is.null(layer_seq) || nrow(layer_seq) < 2L) next
			main_seq <- NULL
			for (m in main_rows_all) {
				found <- symbol_times(m, symbol_char)
				if (is.null(found)) next
				found$row <- m
				main_seq <- rbind(main_seq, found)
			}
			if (is.null(main_seq)) next
			main_seq <- main_seq[order(main_seq$row, main_seq$index), , drop = FALSE]
			main_seq$time <- stats::ave(main_seq$time, main_seq$row, FUN = cummax)
			main_seq <- main_seq[order(main_seq$time, main_seq$row,
			                           main_seq$index), , drop = FALSE]
			n <- nrow(layer_seq)
			second_twin <- c(FALSE,
				abs(diff(layer_seq$time)) <= tolerance & layer_seq$trailing[-n] &
				(layer_seq$row[-1L] != layer_seq$row[-n] |
				 diff(layer_seq$index) == 1L))
			lost <- is.na(.join_seam_twins(
				monotone_match(layer_seq$time, main_seq$time, penalty),
				layer_seq, main_seq, ann, mark_chars, tolerance, penalty,
				second_twin = second_twin, share_orphan = share_orphan))
			first_twin <- c(second_twin[-1L], FALSE)
			twin_found <- (second_twin & !c(TRUE, lost[-n])) |
				(first_twin & !c(lost[-1L], TRUE))
			orphan <- lost
			keys <- c(keys, paste(layer_seq$row, symbol_char,
			                      layer_seq$occurrence)[orphan])
		}
	}
	keys
}

# Shared verbal marks that are followed by a free mark of the same character
# across the seam to the next annotation of the same tier (no gap), with
# nothing but marks in between (no letter, digit, blank or bracket).
.free_mark_follows <- function(ann, main_seq, shared, free, tolerance) {
	talk <- "[\\p{L}\\p{N}\\s()\\[\\]]"
	only_marks <- function(graphemes) !any(stringr::str_detect(graphemes, talk))
	vapply(seq_len(nrow(main_seq)), function(s) {
		if (!shared[s]) return(FALSE)
		row_s <- main_seq$row[s]
		graphemes_s <- helper_text_graphemes_split(ann$content[row_s])
		if (!only_marks(graphemes_s[-seq_len(main_seq$index[s])])) return(FALSE)
		for (n in which(free)) {
			row_n <- main_seq$row[n]
			if (identical(row_n, row_s) ||
			    !identical(ann$tierName[row_n], ann$tierName[row_s]) ||
			    abs(ann$startsec[row_n] - ann$endsec[row_s]) > tolerance) next
			head_n <- helper_text_graphemes_split(ann$content[row_n])
			if (only_marks(head_n[seq_len(main_seq$index[n] - 1L)])) return(TRUE)
		}
		FALSE
	}, logical(1))
}

# Seam twins: in a row joined from several annotations the close of one
# action and the open of the next stand side by side and mean ONE point in
# time. Transcribers mark that point in the verbal line once or twice. With
# two marks each twin has its own, and the plain matching finds them. With
# one mark the row has a mark too many: the second twin then took the next
# verbal mark, somewhere later in the talk, and the closing mark of the
# following action was left without partner (user case 203_002,
# 2026-12-01). Such a pair - its halves on two marks with talk between
# them - is joined on the mark nearer in time, and the marks after it are
# matched again. Pairs on two marks side by side stay as they are.
.join_seam_twins <- function(assignment, seg_layer, seg_main, ann,
                             mark_chars, tolerance, penalty,
                             second_twin = NULL, share_orphan = FALSE) {
	n <- nrow(seg_layer)
	if (n < 2L) return(assignment)
	k <- 2L
	while (k <= n) {
		# second_twin: the caller knows the pairs (rows of one tier, where a
		# seam lies between two rows and no index says so)
		twins <- if (!is.null(second_twin)) isTRUE(second_twin[k]) else
			isTRUE(seg_layer$trailing[k - 1L]) &&
			seg_layer$index[k] == seg_layer$index[k - 1L] + 1L &&
			abs(seg_layer$time[k] - seg_layer$time[k - 1L]) <= tolerance
		# one mark for the two and a mark too few in the row besides: the matching left one twin out, or both (211_008,
		# the end and the beginning at 3086.320 while the mark went to an action before). The two are one moment and
		# share the mark. For the validation only: in the print the same step moved descriptions to other lines (6 of 228).
		if (share_orphan && twins && xor(is.na(assignment[k - 1L]), is.na(assignment[k]))) {
			assignment[c(k - 1L, k)] <- assignment[c(k - 1L, k)][!is.na(assignment[c(k - 1L, k)])]
		}
		split <- twins && !is.na(assignment[k - 1L]) && !is.na(assignment[k]) &&
			assignment[k - 1L] != assignment[k] &&
			!.marks_side_by_side(seg_main, assignment[k - 1L], assignment[k],
			                     ann, mark_chars)
		if (split) {
			pair <- assignment[c(k - 1L, k)]
			keep <- pair[which.min(abs(seg_main$time[pair] - seg_layer$time[k]))]
			assignment[c(k - 1L, k)] <- keep
			if (k < n) {
				rest <- (k + 1L):n
				assignment[rest] <- NA_integer_
				if (keep < nrow(seg_main)) {
					later <- (keep + 1L):nrow(seg_main)
					assignment[rest] <- later[monotone_match(seg_layer$time[rest],
						seg_main$time[later], penalty, extra = .adjacent_mark_cost(seg_layer, seg_main, 0.5, ann)[rest, later, drop = FALSE])]
				}
			}
		}
		k <- k + 1L
	}
	assignment
}

# Two verbal marks stand side by side when nothing but marks, latches and
# blanks lies between them (within one row, or from the end of one row to
# the start of the next row of the same tier).
.marks_side_by_side <- function(seg_main, first, second, ann, mark_chars) {
	if (first > second) {
		swap <- first
		first <- second
		second <- swap
	}
	row_a <- seg_main$row[first]
	row_b <- seg_main$row[second]
	text_a <- helper_text_graphemes_split(ann$content[row_a])
	between <- if (row_a == row_b) {
		if (seg_main$index[second] <= seg_main$index[first]) return(FALSE)
		text_a[seq_len(seg_main$index[second] - seg_main$index[first] - 1L) +
		       seg_main$index[first]]
	} else {
		if (!identical(as.character(ann$tierName[row_a]),
		               as.character(ann$tierName[row_b]))) return(FALSE)
		text_b <- helper_text_graphemes_split(ann$content[row_b])
		c(text_a[seq_len(length(text_a) - seg_main$index[first]) +
		         seg_main$index[first]],
		  text_b[seq_len(seg_main$index[second] - 1L)])
	}
	all(between %in% mark_chars | between == "=" | between == "_" |
	    stringr::str_detect(between, "^\\s$"))
}

# Image marks are matched per tier as a whole, not row by row: matched row
# by row, an image without a mark of its own (in a pause before the next
# mark) took that mark, and every later image of the tier moved one mark on
# (user file 203_047, 2026-12-24). Marks are not shared between image tiers:
# two sets of images each pair with the marks for themselves.
# Returns the planned pairs as keys: `layer` = "row char occurrence" of the
# image marks that get a verbal mark, `main` = "layer row | row char
# occurrence" of the verbal mark each of them gets.
.point_tier_plan <- function(ann, main_rows_all, symbol_times, penalty) {
	layer_keys <- character(0)
	main_keys <- character(0)
	rows <- which(ann$align_mode %in% "point" & !is.na(ann$align_chars) &
	              nzchar(ann$align_chars))
	for (tier in unique(as.character(ann$tierName[rows]))) {
		tier_rows <- rows[as.character(ann$tierName[rows]) == tier]
		for (char in unique(unlist(strsplit(ann$align_chars[tier_rows], "")))) {
			layer <- .point_marks_by_time(tier_rows, char, symbol_times)
			main <- .point_marks_by_time(main_rows_all, char, symbol_times)
			if (is.null(layer) || is.null(main)) next
			assignment <- monotone_match(layer$time, main$time, penalty)
			hit <- !is.na(assignment)
			layer_keys <- c(layer_keys,
				paste(layer$row, char, layer$occurrence)[hit])
			main_keys <- c(main_keys, paste(layer$row[hit], "|",
				paste(main$row[assignment[hit]], char,
				      main$occurrence[assignment[hit]])))
		}
	}
	list(layer = layer_keys, main = main_keys)
}

.point_marks_by_time <- function(rows, char, symbol_times) {
	found <- lapply(rows, function(row) {
		marks <- symbol_times(row, char)
		if (is.null(marks) || nrow(marks) == 0) return(NULL)
		data.frame(row = row, occurrence = marks$occurrence,
		           index = marks$index, time = marks$time)
	})
	found <- do.call(rbind, found)
	if (is.null(found)) return(NULL)
	found <- found[!is.na(found$time), , drop = FALSE]
	if (nrow(found) == 0) return(NULL)
	# text order within a row, as in the row-wise matching
	found <- found[order(found$row, found$index), , drop = FALSE]
	found$time <- stats::ave(found$time, found$row, FUN = cummax)
	found[order(found$time, found$row, found$index), , drop = FALSE]
}

monotone_match <- function(layer_times, main_times, penalty, extra = NULL) {
	n <- length(layer_times)
	k <- length(main_times)
	cost <- matrix(0, n + 1L, k + 1L)
	for (a in seq_len(n)) cost[a + 1L, 1L] <- a * penalty
	for (a in seq_len(n)) {
		for (b in seq_len(k)) {
			cost[a + 1L, b + 1L] <- min(
				cost[a, b] + abs(layer_times[a] - main_times[b]) + (if (is.null(extra)) 0 else extra[a, b]),
				cost[a, b + 1L] + penalty,
				cost[a + 1L, b])
		}
	}
	assignment <- rep(NA_integer_, n)
	a <- n
	b <- k
	while (a > 0 && b > 0) {
		current <- cost[a + 1L, b + 1L]
		if (abs(current - (cost[a, b] + abs(layer_times[a] - main_times[b]) + (if (is.null(extra)) 0 else extra[a, b]))) < 1e-9) {
			assignment[a] <- b
			a <- a - 1L
			b <- b - 1L
		} else if (abs(current - (cost[a, b + 1L] + penalty)) < 1e-9) {
			a <- a - 1L
		} else {
			b <- b - 1L
		}
	}
	assignment
}

# ===== LAYER SYMBOL SCAN + CLASSIFICATION =====
# Whitespace-context classification as in legacy, extended by type "both"
# for sandwiched symbols (close of current action AND open of the next).

scan_layer_symbols <- function(text, char_vector) {
	graphemes <- helper_text_graphemes_split(text)
	is_anchor <- graphemes %in% char_vector
	# two marks are "identical" when they are of one kind, whatever place each stands for
	kinds <- .mark_kind(graphemes)
	occ_counter <- list()
	rows <- list()
	last_symbol_index <- 0L
	for (g_idx in seq_along(graphemes)) {
		g <- graphemes[g_idx]
		if (!is_anchor[g_idx]) next
		n <- occ_counter[[g]]
		if (is.null(n)) n <- 0L
		occ_counter[[g]] <- n + 1L

		left_identical <- g_idx > 1 && kinds[g_idx - 1] == kinds[g_idx]
		right_identical <- g_idx < length(graphemes) && kinds[g_idx + 1] == kinds[g_idx]

		if (left_identical && right_identical) {
			type <- "both"
		} else if (right_identical) {
			type <- "close"
		} else if (left_identical) {
			type <- "open"
		} else {
			left_index <- g_idx - 1L
			while (left_index >= 1 && is_anchor[left_index] &&
			       kinds[left_index] != kinds[g_idx]) {
				left_index <- left_index - 1L
			}
			right_index <- g_idx + 1L
			while (right_index <= length(graphemes) && is_anchor[right_index] &&
			       kinds[right_index] != kinds[g_idx]) {
				right_index <- right_index + 1L
			}
			before <- if (left_index >= 1) graphemes[left_index] else " "
			after  <- if (right_index <= length(graphemes)) graphemes[right_index] else " "
			before_is_space <- stringr::str_detect(before, "^\\s$")
			after_is_space  <- stringr::str_detect(after, "^\\s$")

			type <- if (before_is_space && !after_is_space) {
				"open"
			} else if (!before_is_space && after_is_space) {
				"close"
			} else if (!before_is_space && !after_is_space) {
				"both"
			} else {
				"open"
			}
		}

		stretch_start <- last_symbol_index + 1L
		stretch_before <- if (g_idx > stretch_start) {
			paste(graphemes[stretch_start:(g_idx - 1L)], collapse = "")
		} else {
			""
		}
		rows[[length(rows) + 1]] <- list(
			char = g, occurrence = n + 1L, type = type,
			stretch_before = stretch_before, index = g_idx
		)
		last_symbol_index <- g_idx
	}
	if (length(rows) == 0) {
		return(data.frame(char = character(0), occurrence = integer(0),
		                  type = character(0), stretch_before = character(0),
		                  index = integer(0)))
	}
	data.frame(
		char = vapply(rows, function(x) x$char, character(1)),
		occurrence = vapply(rows, function(x) as.integer(x$occurrence), integer(1)),
		type = vapply(rows, function(x) x$type, character(1)),
		stretch_before = vapply(rows, function(x) x$stretch_before, character(1)),
		index = vapply(rows, function(x) as.integer(x$index), integer(1)))
}

detect_phase_fill <- function(stretch_before, default_filler) {
	if (is.na(stretch_before) || nchar(stretch_before) == 0) {
		return(default_filler)
	}
	arrow_match <- stringr::str_match(stretch_before, "([-=])\\1*>+$")
	if (!is.na(arrow_match[1, 1])) return(arrow_match[1, 2])
	phase_match <- stringr::str_match(stretch_before, "([.,-])\\1*$")
	if (!is.na(phase_match[1, 1])) return(phase_match[1, 2])
	default_filler
}

# ======================================================================
# ==== source module: compute_bracket_pairs.R ====

# A follower pairs with a bracket of an EARLIER annotation. Where annotations of one speaker are joined to one row,
# the follower can stand in the row above the row it follows: the pair runs from below. The upper row is set first,
# its bracket cannot go to a column further left, and the lower row - the origin - takes no column from it: the two
# stood in different columns ('...dos trEs; [aHA;]' above '[UH: ] okAy' at the margin, 1301_021). Such a pair is
# turned where the lower row begins with a bracket and all its brackets up to this one follow a row above: the lower
# row then follows, as a row that begins with a bracket does everywhere else. Left as it is where the upper bracket
# opens its row, or the two rows are interlocked (both stand at the margin).
# (the most graphemes between two brackets of a row that are taken to stand on one printed line)
.PAIR_TURN_NEAR <- 20L
# The utterances of a joined row up to its last bracket paired from below all begin with a bracket, and the last of
# them ends in a latch: what follows begins a new line, so no utterance without a bracket shares a line with them and
# no room of a translation is found on provisional columns ('[SI:;]' '[SI;]=' | 'si PEro:;=', 203_049 l.25).
.pair_below_closed <- function(contents, occurrences) {
	if (length(occurrences) == 0L) return(FALSE)
	upto <- which(cumsum(stringr::str_count(contents, stringr::fixed("["))) >= max(occurrences))[1]
	if (is.na(upto)) return(FALSE)
	all(stringr::str_detect(contents[seq_len(upto)], "^\\s*\\[")) && stringr::str_detect(contents[upto], "=\\s*$")
}
.pairs_from_below_turned <- function(ann, pairs, ref_main) {
	if (nrow(pairs) == 0L) return(pairs)
	waits <- integer(0)
	starts <- function(row) isTRUE(stringr::str_detect(ann$content[row], "^\\s*\\["))
	for (q in order(pairs$i_row, pairs$i_occurrence)) {
		low <- pairs$i_row[q]
		up <- pairs$j_row[q]
		if (up >= low || !starts(low)) next
		if (pairs$j_occurrence[q] == 1L && starts(up)) next
		# (interlocked rows: the lower row follows the upper one with an earlier bracket, their lines alternate and both
		# brackets stand at the margin - turned, only the order of two lines changed, layout case BOL l.36-38)
		earlier <- which(pairs$j_row == low & pairs$i_row == up & pairs$j_occurrence < pairs$i_occurrence[q])
		if (length(earlier) > 0L) {
			# (not where the two brackets stand close together in both rows: each pair of brackets is on one printed line, the
			# lower row stands below both and nothing alternates - '=pas[o por aCA,]   [YA;]' above '[SI:;      ] [SI;]=', 203_049)
			near <- function(row, from, to) {
				open <- which(helper_text_graphemes_split(as.character(ann$content[row])) == "[")
				from < to && to <= length(open) && open[to] - open[from] <= .PAIR_TURN_NEAR
			}
			last <- earlier[which.max(pairs$j_occurrence[earlier])]
			if (!(near(up, pairs$i_occurrence[last], pairs$j_occurrence[q]) && near(low, pairs$j_occurrence[last], pairs$i_occurrence[q]))) next
		}
		# (a row joined of several utterances that carries a joined plain row, a translation, where an utterance stands
		# without a bracket of its own: turned as well, and the room of its translation waits for the rows it follows -
		# found on their provisional columns the row kept 25 blanks inside a line, nccsp25_001 l.17)
		if (is.data.frame(ann$fragments[[low]]) && nrow(ann$fragments[[low]]) >= 2L &&
		    !all(stringr::str_detect(ann$fragments[[low]]$content, "^\\s*\\["), na.rm = TRUE) &&
		    any(ref_main %in% low & !ann$is_main & ann$join %in% TRUE) && !.pair_below_closed(ann$fragments[[low]]$content, pairs$i_occurrence[pairs$i_row == low & pairs$j_row < low])) waits <- c(waits, low)
		# (only a pair of two: with a third speaker in the overlap the upper row was torn inside its bracket, 1101_005)
		if (sum((pairs$i_row == low & pairs$i_occurrence == pairs$i_occurrence[q]) | (pairs$j_row == low & pairs$j_occurrence == pairs$i_occurrence[q])) > 1L ||
		    sum((pairs$i_row == up & pairs$i_occurrence == pairs$j_occurrence[q]) | (pairs$j_row == up & pairs$j_occurrence == pairs$j_occurrence[q])) > 1L) next
		# every earlier bracket of the lower row follows already, and this one follows nothing yet
		follows <- pairs$j_occurrence[pairs$j_row == low]
		if (!all(seq_len(pairs$i_occurrence[q] - 1L) %in% follows) || pairs$i_occurrence[q] %in% follows) next
		turned <- pairs[q, , drop = FALSE]
		pairs$i_row[q] <- turned$j_row
		pairs$i_occurrence[q] <- turned$j_occurrence
		pairs$j_row[q] <- turned$i_row
		pairs$j_occurrence[q] <- turned$i_occurrence
	}
	attr(pairs, "room_waits") <- unique(waits)
	pairs
}

# ===== VERBAL BRACKET PAIRING (time-interpolated) =====
# Every opening bracket gets an interpolated time: annotation start +
# duration * (grapheme position / annotation length). A follower annotation
# (first "[" within its first two graphemes) pairs its bracket(s) with the
# TEMPORALLY CLOSEST free bracket of an earlier annotation whose interval
# contains the follower's bracket time (end tolerance 0.15 s).
# Rules (calibrated against 1101_005_00_puente EAF + user reference):
# - a speaker never overlaps themselves (same-tier candidates skipped)
# - brackets consumed as follower anchors (j-side) are never targets
# - an origin bracket already claimed by a follower may only be shared by
#   followers whose bracket time lies within 0.2 s of the first claim
# - double-bracket starts ("[[") pair occurrence 1 AND 2 separately, with
#   distinct targets
# - follow-up brackets of single-bracket followers are chained sequentially

compute_bracket_pairs <- function(ann) {
	pairs <- data.frame(
		i_row        = integer(0),
		i_occurrence = integer(0),
		j_row        = integer(0),
		j_occurrence = integer(0)
	)
	n <- nrow(ann)
	if (n == 0) return(pairs)

	end_tolerance <- 0.15
	share_tolerance <- 0.2

	bracket_info <- vector("list", n)
	open_counts <- integer(n)
	for (r in seq_len(n)) {
		if (!isTRUE(ann$is_main[r]) || is.na(ann$content[r])) next
		tbl <- if (!is.null(ann$symbol_times_table)) ann$symbol_times_table[[r]] else NULL
		if (!is.null(tbl)) {
			tbl <- tbl[tbl$char == "[", , drop = FALSE]
			if (nrow(tbl) == 0) next
			tbl <- tbl[order(tbl$occurrence), , drop = FALSE]
			bracket_info[[r]] <- data.frame(
				occurrence = tbl$occurrence, time = tbl$time,
				fragment_start = tbl$fragment_start,
				fragment_end = tbl$fragment_end,
				fragment_index = tbl$fragment_index)
			open_counts[r] <- nrow(tbl)
		} else {
			graphemes <- helper_text_graphemes_split(ann$content[r])
			positions <- which(graphemes == "[")
			open_counts[r] <- length(positions)
			if (length(positions) == 0) next
			duration <- max(ann$endsec[r] - ann$startsec[r], 0)
			times <- ann$startsec[r] +
				duration * (positions - 1L) / max(length(graphemes) - 1L, 1L)
			bracket_info[[r]] <- data.frame(
				occurrence = seq_along(positions), time = times,
				fragment_start = ann$startsec[r],
				fragment_end = ann$endsec[r],
				fragment_index = positions)
		}
	}

	main_rows <- which(ann$is_main & open_counts > 0)
	if (length(main_rows) < 2) return(pairs)

	j_consumed <- lapply(open_counts, function(k) rep(FALSE, k))
	claim_time <- lapply(open_counts, function(k) rep(NA_real_, k))

	pair_i <- pair_x <- pair_j <- pair_occ <- integer(0)
	add_pair <- function(i, x, j, occ, t_value) {
		pair_i <<- c(pair_i, i)
		pair_x <<- c(pair_x, x)
		pair_j <<- c(pair_j, j)
		pair_occ <<- c(pair_occ, occ)
		j_consumed[[j]][occ] <<- TRUE
		if (is.na(claim_time[[i]][x])) claim_time[[i]][x] <<- t_value
	}
	pairs_collected <- function() {
		if (length(pair_i) == 0) return(pairs)
		data.frame(i_row = pair_i, i_occurrence = pair_x,
		           j_row = pair_j, j_occurrence = pair_occ)
	}

	sim_tolerance <- 0.1

	# Only brackets around the follower's time can match; going through all of
	# them for every follower made a whole recording quadratic (14.5 of 22 s at
	# 6288 annotations). The margins keep the exact tests in find_best() decisive.
	flat_i <- rep(main_rows, times = open_counts[main_rows])
	flat_x <- sequence(open_counts[main_rows])
	flat_start <- unlist(lapply(bracket_info[main_rows], function(info) info$fragment_start),
	                     use.names = FALSE)
	flat_end <- unlist(lapply(bracket_info[main_rows], function(info) info$fragment_end),
	                   use.names = FALSE)
	by_start <- order(flat_start)
	sorted_start <- flat_start[by_start]
	running_end <- cummax(flat_end[by_start])

	brackets_near <- function(bracket_time) {
		last <- findInterval(bracket_time + 1e-6, sorted_start)
		first <- findInterval(bracket_time - end_tolerance - 1e-6, running_end) + 1L
		if (first > last) return(integer(0))
		# ascending = i, then x: with the score tolerance below, a tie depends on this order
		sort(by_start[first:last])
	}

	find_best <- function(j, j_unit_start, bracket_time_j, used_targets,
	                      allow_consumed, simultaneous_only) {
		best <- NULL
		best_score <- Inf
		for (k in brackets_near(bracket_time_j)) {
			i <- flat_i[k]
			x <- flat_x[k]
			if (i == j) next
			if (identical(ann$tierName[i], ann$tierName[j])) next
			info_i <- bracket_info[[i]]
			fx_start <- info_i$fragment_start[x]
			fx_end   <- info_i$fragment_end[x]
			earlier <- fx_start < j_unit_start ||
				(fx_start == j_unit_start && i < j)
			if (!earlier) next
			start_diff <- abs(fx_start - j_unit_start)
			if (simultaneous_only && start_diff > sim_tolerance) next
			if (!simultaneous_only && allow_consumed &&
			    start_diff <= sim_tolerance) next
			if (bracket_time_j < fx_start - 1e-9) next
			if (bracket_time_j >= fx_end + end_tolerance) next
			if (!allow_consumed && j_consumed[[i]][x]) next
			if (paste(i, x) %in% used_targets) next
			if (!is.na(claim_time[[i]][x]) &&
			    abs(bracket_time_j - claim_time[[i]][x]) > share_tolerance) next
			score <- abs(info_i$time[x] - bracket_time_j)
			if (score < best_score - 1e-9) {
				best_score <- score
				best <- c(i, x)
			}
		}
		best
	}

	# Follower units: one per FRAGMENT whose leading "[" sits within the
	# fragment's first two graphemes. On unconcatenated rows this is exactly
	# the old per-row follower detection (fragment == annotation).
	units <- list()
	for (j in main_rows) {
		info <- bracket_info[[j]]
		for (fragment_start in unique(info$fragment_start)) {
			sel <- which(info$fragment_start == fragment_start)
			sel <- sel[order(info$fragment_index[sel])]
			if (info$fragment_index[sel[1]] > 2L) next
			units[[length(units) + 1]] <- list(
				j = j, start = fragment_start,
				occ_sequence = info$occurrence[sel],
				bracket_times = info$time[sel],
				double = length(sel) >= 2L &&
					info$fragment_index[sel[2]] == info$fragment_index[sel[1]] + 1L)
		}
	}
	if (length(units) == 0) return(pairs)
	unit_start <- vapply(units, function(u) u$start, numeric(1))
	unit_j <- vapply(units, function(u) u$j, numeric(1))
	unit_order <- order(unit_start, unit_j)

	for (u in units[unit_order]) {
		j <- u$j
		if (u$double) {
			used_targets <- character(0)
			# Speakers who begin together, each with '[[': outer pairs with outer and inner with inner. The inner bracket
			# looked only among brackets begun EARLIER and took one that had long been closed, on another line of the
			# partner's row - its own '[' then stood alone on a line (208_005, three speakers).
			together <- find_best(j, u$start, u$bracket_times[1], used_targets,
			                      allow_consumed = FALSE, simultaneous_only = TRUE)
			if (!is.null(together)) {
				info_i <- bracket_info[[together[1]]]
				at <- which(info_i$occurrence == info_i$occurrence[together[2]] + 1L)
				if (length(at) == 1L && at == together[2] + 1L &&
				    info_i$fragment_start[at] == info_i$fragment_start[together[2]] &&
				    info_i$fragment_index[at] == info_i$fragment_index[together[2]] + 1L &&
				    !j_consumed[[together[1]]][at]) {
					add_pair(together[1], together[2], j, u$occ_sequence[1], u$bracket_times[1])
					add_pair(together[1], at, j, u$occ_sequence[2], u$bracket_times[2])
					next
				}
			}
			inner_time <- u$bracket_times[2]
			best_inner <- find_best(j, u$start, inner_time, used_targets,
			                        allow_consumed = TRUE,
			                        simultaneous_only = FALSE)
			if (!is.null(best_inner)) {
				add_pair(best_inner[1], best_inner[2], j, u$occ_sequence[2],
				         inner_time)
				used_targets <- c(used_targets, paste(best_inner[1], best_inner[2]))
			}
			outer_time <- u$bracket_times[1]
			best_outer <- find_best(j, u$start, outer_time, used_targets,
			                        allow_consumed = FALSE,
			                        simultaneous_only = TRUE)
			if (!is.null(best_outer)) {
				add_pair(best_outer[1], best_outer[2], j, u$occ_sequence[1],
				         outer_time)
			}
			# the brackets behind the double one go on in their order, as behind a single one below: '[[h\u00b0]] \u00b0h[\u00b0hh (.)]'
			# under '[[((claps 0.2))]][((claps 0.6))]' - the second pair was not tied and stood anywhere (207_021; user
			# 30.12.2026). Within the annotation of the partner only.
			if (!is.null(best_inner) && length(u$occ_sequence) >= 3L) {
				info_i <- bracket_info[[best_inner[1]]]
				last <- best_inner[2]
				while (last < nrow(info_i) && info_i$fragment_start[last + 1L] == info_i$fragment_start[last] && info_i$fragment_index[last + 1L] == info_i$fragment_index[last] + 1L) last <- last + 1L
				m <- 1L
				while ((last + m) <= open_counts[best_inner[1]] && (2L + m) <= length(u$occ_sequence) &&
				       info_i$fragment_start[last + m] == info_i$fragment_start[last] &&
				       !j_consumed[[best_inner[1]]][last + m] && is.na(claim_time[[best_inner[1]]][last + m]) &&
				       !j_consumed[[j]][u$occ_sequence[2L + m]] && is.na(claim_time[[j]][u$occ_sequence[2L + m]])) {
					add_pair(best_inner[1], last + m, j, u$occ_sequence[2L + m], u$bracket_times[2L + m])
					m <- m + 1L
				}
			}
		} else {
			bracket_time_j <- u$bracket_times[1]
			# a bracket that already is the origin of an overlap is no follower of a later one
			if (!is.na(claim_time[[j]][u$occ_sequence[1]])) next
			best <- find_best(j, u$start, bracket_time_j, character(0),
			                  allow_consumed = FALSE,
			                  simultaneous_only = FALSE)
			if (is.null(best)) next
			# The order of the brackets counts before the time inside an annotation, which is only the place in its text: a
			# follower that goes on with a double bracket ('[((claps 0.2))][[((claps 0.2))]]') is tied to the single bracket
			# in front of the double one of its partner ('[((u 0.2 sec))][[((u 0.2))]]'), not to the double one itself - single
			# under single, double under double (207_021; user 30.12.2026).
			info_i <- bracket_info[[best[1]]]
			in_run <- function(info, k) any(info$fragment_start == info$fragment_start[k] & abs(info$fragment_index - info$fragment_index[k]) == 1L)
			info_j <- bracket_info[[j]]
			own <- match(u$occ_sequence, info_j$occurrence)
			if (length(own) >= 3L && !in_run(info_j, own[1]) && in_run(info_j, own[2]) && in_run(info_i, best[2])) {
				run_first <- if (best[2] > 1L && info_i$fragment_index[best[2] - 1L] == info_i$fragment_index[best[2]] - 1L) best[2] - 1L else best[2]
				before <- run_first - 1L
				if (before >= 1L && !in_run(info_i, before) && info_i$fragment_start[before] == info_i$fragment_start[run_first] &&
				    !j_consumed[[best[1]]][before] && is.na(claim_time[[best[1]]][before])) best <- c(best[1], before)
			}
			# A target that has already ended is only taken within the end tolerance.
			# When another speaker begins a bracket together with this one, the two
			# overlap each other: this unit stays free as the origin of the later one.
			ended <- bracket_time_j >= bracket_info[[best[1]]]$fragment_end[best[2]] - 1e-9
			if (ended && any(unit_j > j & abs(unit_start - u$start) <= 1e-9 &
			                 ann$tierName[unit_j] != ann$tierName[j])) next
			add_pair(best[1], best[2], j, u$occ_sequence[1], bracket_time_j)
			m <- 1L
			while ((best[2] + m) <= open_counts[best[1]] &&
			       (1L + m) <= length(u$occ_sequence) &&
			       !j_consumed[[j]][u$occ_sequence[1L + m]]) {
				add_pair(best[1], best[2] + m, j, u$occ_sequence[1L + m],
				         u$bracket_times[1L + m])
				m <- m + 1L
			}
		}
	}
	pairs_collected()
}

# A row of a comment tier that is one bracketed text ("[((claps))]") stands
# under the bracket of the verbal line it overlaps (user 15.12.2026, B2): it
# is paired like a follower, with the free opening bracket of a verbal row
# nearest to its start, among those whose annotation holds this start.
.comment_bracket_pairs <- function(ann, pairs) {
	none <- data.frame(i_row = integer(0), i_occurrence = integer(0),
	                   j_row = integer(0), j_occurrence = integer(0))
	rows <- which(!ann$is_main & !is.na(ann$content) &
	              stringr::str_detect(ann$content, "^\\s*\\[[^\\[\\]]+\\]\\s*$") &
	              (is.na(ann$align_chars) | !nzchar(ann$align_chars)))
	if (length(rows) == 0L) return(none)
	taken <- paste(c(pairs$i_row, pairs$j_row), c(pairs$i_occurrence, pairs$j_occurrence))
	found <- none
	for (j in rows) {
		best <- NULL
		for (r in which(ann$is_main & !is.na(ann$content) & ann$startsec <= ann$startsec[j] + 0.15 &
		                ann$endsec >= ann$startsec[j] - 0.15)) {
			times <- .bracket_open_times(ann, r)
			if (is.null(times)) next
			times <- times[!paste(r, times$occurrence) %in% taken &
			               times$fragment_start <= ann$startsec[j] + 0.15 &
			               times$fragment_end >= ann$startsec[j] - 0.15, , drop = FALSE]
			if (nrow(times) == 0L) next
			distance <- abs(times$time - ann$startsec[j])
			k <- which.min(distance)
			if (is.null(best) || distance[k] < best$distance) {
				best <- list(row = r, occurrence = times$occurrence[k], distance = distance[k])
			}
		}
		if (is.null(best)) next
		taken <- c(taken, paste(best$row, best$occurrence))
		found <- rbind(found, data.frame(i_row = best$row, i_occurrence = as.integer(best$occurrence),
		                                 j_row = j, j_occurrence = 1L))
	}
	found
}

# Time of every opening bracket of a verbal row, as compute_bracket_pairs()
# reckons it.
.bracket_open_times <- function(ann, r) {
	tbl <- if (!is.null(ann$symbol_times_table)) ann$symbol_times_table[[r]] else NULL
	if (!is.null(tbl)) {
		tbl <- tbl[tbl$char == "[", , drop = FALSE]
		if (nrow(tbl) == 0L) return(NULL)
		tbl <- tbl[order(tbl$occurrence), , drop = FALSE]
		return(data.frame(occurrence = tbl$occurrence, time = tbl$time,
		                  fragment_start = tbl$fragment_start, fragment_end = tbl$fragment_end))
	}
	graphemes <- helper_text_graphemes_split(ann$content[r])
	positions <- which(graphemes == "[")
	if (length(positions) == 0L) return(NULL)
	duration <- max(ann$endsec[r] - ann$startsec[r], 0)
	data.frame(occurrence = seq_along(positions),
	           time = ann$startsec[r] + duration * (positions - 1L) / max(length(graphemes) - 1L, 1L),
	           fragment_start = ann$startsec[r], fragment_end = ann$endsec[r])
}

# ======================================================================
# ==== source module: bracket_interna_padding.R ====

# ===== BRACKET INTERNA PADDING (verbal only) =====
# Pass 1 (global, before rendering): pads paired [...] segments to equal
# length so their closing brackets can end up in the same column.
# Insert-position rules ported from legacy act:::.align_brackets().

apply_bracket_interna_padding <- function(ann, pairs) {
	ann$text <- ann$content
	ann$bracket_fill <- vector("list", nrow(ann))
	if (nrow(pairs) == 0) return(ann)

	nested_outer <- function(row, occurrence) {
		if (occurrence != 1L) return(FALSE)
		graphemes <- helper_text_graphemes_split(ann$content[row])
		positions <- which(graphemes == "[")
		length(positions) >= 2L && positions[1] <= 2L &&
			positions[2] == positions[1] + 1L
	}

	for (p in seq_len(nrow(pairs))) {
		i <- pairs$i_row[p]
		j <- pairs$j_row[p]
		if (nested_outer(i, pairs$i_occurrence[p]) ||
		    nested_outer(j, pairs$j_occurrence[p])) next

		seg_i <- extract_bracket_segment(ann$text[i], pairs$i_occurrence[p])
		seg_j <- extract_bracket_segment(ann$text[j], pairs$j_occurrence[p])
		if (is.null(seg_i) || is.null(seg_j)) next
		nested_i <- stringr::str_detect(seg_i$content, "^\\[+[^\\[]+\\[")
		nested_j <- stringr::str_detect(seg_j$content, "^\\[+[^\\[]+\\[")
		if (nested_i && nested_j) next

		difference <- seg_j$length - seg_i$length + .pair_double_shift(ann$content[i], pairs$i_occurrence[p], ann$content[j], pairs$j_occurrence[p])
		if (difference > 0) {
			ann$text[i] <- pad_bracket_segment(ann$text[i], seg_i, difference,
			                                   ann$filler_inside[i])
			ann$bracket_fill[[i]][as.character(pairs$i_occurrence[p])] <- difference
		} else if (difference < 0) {
			ann$text[j] <- pad_bracket_segment(ann$text[j], seg_j, abs(difference),
			                                   ann$filler_inside[j])
			ann$bracket_fill[[j]][as.character(pairs$j_occurrence[p])] <- abs(difference)
		}
	}
	ann
}

# Two speakers who overlap twice in a row: the talk between the two brackets is
# seldom equally long. The shorter one waits - blanks before its second bracket
# - so both pairs stand below each other on two lines (user 15.12.2026, 208_032:
# "S[I:?] [como que" above "[los pie] <<laughing> emPIEzan-> [((laughs))]").
# Without it the second bracket of the longer line was sent to a line of its
# own. Only where the longer stretch fits one line.
apply_bracket_gap_padding <- function(ann, pairs, width) {
	if (nrow(pairs) < 2) return(ann)
	pairs <- pairs[order(pairs$i_row, pairs$j_row, pairs$i_occurrence), , drop = FALSE]
	for (p in seq_len(nrow(pairs) - 1L)) {
		q <- p + 1L
		i <- pairs$i_row[p]
		j <- pairs$j_row[p]
		if (pairs$i_row[q] != i || pairs$j_row[q] != j) next
		if (pairs$i_occurrence[q] != pairs$i_occurrence[p] + 1L ||
		    pairs$j_occurrence[q] != pairs$j_occurrence[p] + 1L) next
		first_i <- extract_bracket_segment(ann$text[i], pairs$i_occurrence[p])
		next_i <- extract_bracket_segment(ann$text[i], pairs$i_occurrence[q])
		first_j <- extract_bracket_segment(ann$text[j], pairs$j_occurrence[p])
		next_j <- extract_bracket_segment(ann$text[j], pairs$j_occurrence[q])
		if (is.null(first_i) || is.null(next_i) || is.null(first_j) || is.null(next_j)) next
		difference <- (next_j$start - first_j$end) - (next_i$start - first_i$end)
		if (difference == 0L) next
		short <- if (difference > 0L) i else j
		long <- if (difference > 0L) j else i
		short_first <- if (difference > 0L) first_i else first_j
		short_next <- if (difference > 0L) next_i else next_j
		long_first <- if (difference > 0L) first_j else first_i
		long_next <- if (difference > 0L) next_j else next_i
		if (long_next$end - long_first$start + 1L > width - 2L) next
		between <- substr(ann$text[short], short_first$end + 1L, short_next$start - 1L)
		blank <- stringi::stri_locate_last(between, regex = " ")[1, "start"]
		if (is.na(blank) || stringr::str_detect(between, HARD_BREAK_CHAR)) next
		at <- short_first$end + blank
		ann$text[short] <- paste0(substr(ann$text[short], 1L, at), strrep(" ", abs(difference)),
		                          substr(ann$text[short], at + 1L, nchar(ann$text[short])))
	}
	ann
}

# A row that answers with an overlap bracket but begins earlier than the row it overlaps stands ABOVE it: a pause of
# its speaker into which the other one talks opens it ('Tea: (0.3) [<<f> va_a]' over 'Stu: <<pp, creaky> hm_[HM.>]',
# 203_030, user 28.12.2026). Nothing indents the row below to it; the row whose bracket stands further left waits,
# blanks in front of the word with its bracket, so that the two brackets stand in one column.
apply_bracket_lead_padding <- function(ann, pairs, width) {
	if (nrow(pairs) == 0L) return(ann)
	pairs <- pairs[order(pairs$j_row, pairs$j_occurrence), , drop = FALSE]
	pairs <- pairs[pairs$j_row < pairs$i_row & !duplicated(paste(pairs$i_row, pairs$j_row)), , drop = FALSE]
	for (p in seq_len(nrow(pairs))) {
		i <- pairs$i_row[p]
		j <- pairs$j_row[p]
		seg_i <- extract_bracket_segment(ann$text[i], pairs$i_occurrence[p])
		seg_j <- extract_bracket_segment(ann$text[j], pairs$j_occurrence[p])
		if (is.null(seg_i) || is.null(seg_j) || seg_j$start <= 2L) next
		# only where nothing but that pause stands in front of the bracket: with talk in front of it the turn above breaks
		# in front of the word with the bracket as before (203_049 '(-)' / '[no impor]ta', pliegue05a '[TOdos?]  [DAle-]')
		if (!.is_pause_only_content(stringr::str_sub(ann$text[j], 1L, seg_j$start - 1L), character(0))) next
		difference <- seg_i$start - seg_j$start
		if (difference == 0L) next
		row <- if (difference > 0L) j else i
		start <- if (difference > 0L) seg_j$start else seg_i$start
		if (nchar(ann$text[row]) + abs(difference) > width || stringr::str_detect(ann$text[row], HARD_BREAK_CHAR)) next
		blank <- utils::tail(stringr::str_locate_all(stringr::str_sub(ann$text[row], 1L, start - 1L), stringr::fixed(" "))[[1]][, "start"], 1L)
		at <- if (length(blank) == 0L) 0L else blank
		ann$text[row] <- paste0(substr(ann$text[row], 1L, at), strrep(" ", abs(difference)), substr(ann$text[row], at + 1L, nchar(ann$text[row])))
	}
	ann
}

# A line break in front of position `at` would tear a word that runs through brackets: 'en][te|nDES' (206_003).
.break_tears_word <- function(text, at) {
	stringr::str_detect(stringr::str_sub(text, 1L, at - 1L), "[\\p{L}\\p{N}:][\\[\\]]*$") &&
		stringr::str_detect(stringr::str_sub(text, at), "^[\\[\\]]*[\\p{L}\\p{N}]")
}

# A bracket that has a partner is not broken over the line where a line break in front of it keeps it whole (user
# 30.12.2026: the opening and the closing brackets of a pair stand in one column each - a bracket that begins on one
# line and closes on the next has its two sides under different lines of the partner, 207_021
# '[((unintelligible 0.2 // sec))]'). The row may get one line more for it. Only at a place where no word is torn:
# behind a closing bracket or a blank. The rows below are measured again after each such break: they stand under the
# lines of this row.
.bracket_keep_whole <- function(ann, pairs, measured, measure_all) {
	if (is.null(pairs) || nrow(pairs) == 0L) return(ann)
	sides <- unique(rbind(data.frame(row = pairs$i_row, occurrence = pairs$i_occurrence), data.frame(row = pairs$j_row, occurrence = pairs$j_occurrence)))
	sides <- sides[order(sides$row, sides$occurrence), , drop = FALSE]
	# the printed lines of the k-th opening bracket and of the bracket that closes it
	lines_of <- function(lines, k) {
		opened <- cumsum(stringr::str_count(lines, stringr::fixed("[")))
		first <- which(opened >= k)[1]
		if (is.na(first)) return(NULL)
		in_line <- k - (if (first > 1L) opened[first - 1L] else 0L)
		at <- stringr::str_locate_all(lines[first], stringr::fixed("["))[[1]][in_line, "start"]
		rest <- c(stringr::str_sub(lines[first], at + 1L), lines[-seq_len(first)])
		last <- which(stringr::str_detect(rest, stringr::fixed("]")))[1]
		if (is.na(last)) return(NULL)
		c(first, first + last - 1L)
	}
	# the pairs whose opening brackets are not in one column
	offsets <- function(m) {
		column <- function(row, k) {
			pos <- m[[row]]$positions
			if (is.null(pos)) return(NA_integer_)
			hit <- pos$col[pos$char == "[" & pos$occurrence == k]
			if (length(hit) == 0L) NA_integer_ else hit[1]
		}
		sum(vapply(seq_len(nrow(pairs)), function(p) {
			up <- column(pairs$i_row[p], pairs$i_occurrence[p])
			low <- column(pairs$j_row[p], pairs$j_occurrence[p])
			!is.na(up) && !is.na(low) && up + .pair_double_shift(ann$content[pairs$i_row[p]], pairs$i_occurrence[p], ann$content[pairs$j_row[p]], pairs$j_occurrence[p]) != low
		}, logical(1)))
	}
	for (s in seq_len(nrow(sides))) {
		row <- sides$row[s]
		if (is.null(measured[[row]]) || !isTRUE(ann$wrap[row])) next
		now <- lines_of(measured[[row]]$lines, sides$occurrence[s])
		if (is.null(now) || now[1] == now[2]) next
		segment <- extract_bracket_segment(ann$text[row], sides$occurrence[s])
		if (is.null(segment) || segment$start < 2L) next
		front <- segment$start
		while (front > 1L && stringr::str_sub(ann$text[row], front - 1L, front - 1L) == "[") front <- front - 1L
		if (front < 2L || !(stringr::str_sub(ann$text[row], front - 1L, front - 1L) %in% c("]", " "))) next
		if (.break_tears_word(ann$text[row], front)) next
		tried <- ann
		tried$text[row] <- paste0(stringr::str_sub(ann$text[row], 1L, front - 1L), HARD_BREAK_CHAR, stringr::str_sub(ann$text[row], front))
		all_again <- measure_all(tried)
		again <- all_again[[row]]
		if (is.null(again)) next
		then <- lines_of(again$lines, sides$occurrence[s])
		if (is.null(then) || then[1] != then[2] || length(again$lines) > length(measured[[row]]$lines) + 1L) next
		# ... and no opening bracket leaves the column of its partner for it ('=[<<cresc> nos' under '[<<f> E:H.>=la co]' at the
		# line start: the latch sign in front needs a column, nccsp06_002)
		if (offsets(all_again) > offsets(measured)) next
		ann <- tried
		measured <- all_again
	}
	ann
}

# A line of a follower that the column of its partner makes wider than the print breaks one word earlier: the row was
# wrapped before its bracket was moved under the partner ('[[((laughs 0.9))   ]] [((laughs 0.5))]((laughs', 66 wide,
# 208_005). Tried from the last word start of the row backwards; taken where no line of the row is too wide then.
.follower_overwide_break <- function(ann, pairs, measured, measure_all, width) {
	if (is.null(pairs) || nrow(pairs) == 0L || !is.finite(width)) return(ann)
	too_wide <- function(lines) sum(nchar(lines, type = "width") > width)
	for (row in unique(pairs$j_row)) {
		if (is.null(measured[[row]]) || !isTRUE(ann$wrap[row]) || too_wide(measured[[row]]$lines) == 0L) next
		graphemes <- helper_text_graphemes_split(ann$text[row])
		n <- length(graphemes)
		if (n < 3L) next
		at <- which((graphemes[-n] == " " & graphemes[-1] != " ") | (graphemes[-n] %in% c("]", ")") & graphemes[-1] %in% c("[", "("))) + 1L
		at <- at[graphemes[at - 1L] != HARD_BREAK_CHAR & stringr::str_detect(graphemes[at], "^[\\p{L}\\p{N}(\\[<]$")]
		at <- at[!vapply(at, function(p) .break_tears_word(ann$text[row], p), logical(1))]
		# not inside a bracket: a follower too wide there is the matter of the early break of its partner (1101_005)
		at <- at[vapply(at, function(p) sum(graphemes[seq_len(p - 1L)] == "[") == sum(graphemes[seq_len(p - 1L)] == "]"), logical(1))]
		for (p in rev(at)) {
			tried <- ann
			tried$text[row] <- paste(append(graphemes, HARD_BREAK_CHAR, after = p - 1L), collapse = "")
			all_again <- measure_all(tried)
			again <- all_again[[row]]
			if (is.null(again) || too_wide(again$lines) > 0L || length(again$lines) > length(measured[[row]]$lines) + 1L) next
			ann <- tried
			measured <- all_again
			break
		}
	}
	ann
}

# ===== CLOSING BRACKETS WITHOUT A PARTNER FOR THE OPENING ONE =====
# The closing brackets of a pair stand in one column also where an opening bracket was not typed (user 30.12.2026).
# The engine pairs opening brackets only, and the fill makes the two brackets of a pair equally long; a closing bracket
# whose opening one is missing ('no poDES pivotea][r.]' under '[yo tengo que llegar aCA:-]', 310_023) had no partner and
# stood anywhere. Such a bracket is paired by the times with a closing bracket of another speaker, and the row further
# down begins at the column that puts the two under each other. Nothing is added to the text: no bracket is printed
# that was not typed.

# The brackets of a verbal row: kind, running number per kind, time read from the place in the annotation, for a
# closing bracket the time its stretch begins (the bracket before it in the annotation, else the annotation) and the
# number of the opening bracket it closes (NA: none is open, the opening bracket was not typed).
.row_brackets <- function(ann, r) {
	content <- ann$content[r]
	if (is.na(content)) return(NULL)
	chars <- strsplit(content, "", fixed = TRUE)[[1]]
	at <- which(chars %in% c("[", "]"))
	if (length(at) == 0L) return(NULL)
	n <- length(chars)
	first <- rep(1L, n)
	last <- rep(n, n)
	from <- rep(ann$startsec[r], n)
	to <- rep(ann$endsec[r], n)
	fragments <- if (is.null(ann$fragments)) NULL else ann$fragments[[r]]
	if (is.data.frame(fragments) && nrow(fragments) > 1L) {
		offset <- 0L
		for (f in seq_len(nrow(fragments))) {
			part <- stringr::str_trim(fragments$content[f])
			hit <- if (is.na(part) || !nzchar(part)) NA_integer_ else stringr::str_locate(stringr::str_sub(content, offset + 1L), stringr::fixed(part))[1, "start"]
			# a part not found in the row: the times of the whole row serve
			if (is.na(hit)) {
				first[] <- 1L; last[] <- n; from[] <- ann$startsec[r]; to[] <- ann$endsec[r]
				break
			}
			span <- seq.int(offset + hit, offset + hit + nchar(part) - 1L)
			first[span] <- span[1]
			last[span] <- span[length(span)]
			from[span] <- fragments$startsec[f]
			to[span] <- fragments$endsec[f]
			offset <- span[length(span)]
		}
	}
	time <- from[at] + (at - first[at]) / pmax(last[at] - first[at], 1L) * pmax(to[at] - from[at], 0)
	kind <- chars[at]
	k <- integer(length(at))
	k[kind == "["] <- seq_len(sum(kind == "["))
	k[kind == "]"] <- seq_len(sum(kind == "]"))
	opens <- rep(NA_integer_, length(at))
	begins <- rep(NA_real_, length(at))
	stack <- integer(0)
	for (b in seq_along(at)) {
		if (kind[b] == "[") {
			stack <- c(stack, b)
			next
		}
		before <- b > 1L && first[at[b - 1L]] == first[at[b]]
		begins[b] <- if (before) time[b - 1L] else from[at[b]]
		if (length(stack) > 0L) {
			opens[b] <- k[stack[length(stack)]]
			begins[b] <- time[stack[length(stack)]]
			stack <- stack[-length(stack)]
		}
	}
	data.frame(char = kind, k = k, time = time, begins = begins, opens = opens)
}

.closing_pairs_none <- function() {
	data.frame(low_row = integer(0), low_occurrence = integer(0), up_row = integer(0), up_occurrence = integer(0),
	           kind = character(0), up_free = logical(0))
}

# The pairs of closing brackets the fill of the opening pairs does not reach, at least one of them without an opening
# bracket: the two stretches overlap in time, the brackets close within CLOSING_TOLERANCE of each other, the nearest row
# first. `kind` says how the two come under each other:
#   stretch  the closing brackets before them in the two rows are partners already: the shorter stretch between is
#            filled ('[xxx ] xxx xxx]' under '[es;>] <<creaky> esas> di]', 203_030)
#   start    the row further down has nothing in front of its bracket that ties it to a column: it begins at the
#            column that brings its bracket under the one above
# Pairs neither way fits are left as they are typed. `up_free`: the upper row can begin further right as well.
CLOSING_TOLERANCE <- 0.5
.closing_pairs <- function(ann, pairs) {
	none <- .closing_pairs_none()
	if (is.null(ann$content) || nrow(ann) == 0L) return(none)
	main <- which(ann$is_main %in% TRUE & !is.na(ann$content) & stringr::str_detect(ann$content, stringr::fixed("]")))
	if (length(main) < 2L) return(none)
	brackets <- vector("list", nrow(ann))
	for (r in main) brackets[[r]] <- .row_brackets(ann, r)
	# the closing bracket the fill pads to: the first one behind the opening bracket
	close_of <- function(r, occurrence) {
		b <- brackets[[r]]
		if (is.null(b)) return(NA_integer_)
		at <- which(b$char == "[" & b$k == occurrence)
		if (length(at) != 1L) return(NA_integer_)
		behind <- which(b$char == "]" & seq_len(nrow(b)) > at)
		if (length(behind) == 0L) NA_integer_ else b$k[behind[1]]
	}
	tied <- character(0)
	for (p in seq_len(nrow(pairs))) {
		close_i <- close_of(pairs$i_row[p], pairs$i_occurrence[p])
		close_j <- close_of(pairs$j_row[p], pairs$j_occurrence[p])
		if (is.na(close_i) || is.na(close_j)) next
		tied[paste(pairs$i_row[p], close_i)] <- paste(pairs$j_row[p], close_j)
		tied[paste(pairs$j_row[p], close_j)] <- paste(pairs$i_row[p], close_i)
	}
	closes <- do.call(rbind, lapply(main, function(r) {
		b <- brackets[[r]]
		b <- b[b$char == "]", , drop = FALSE]
		if (nrow(b) == 0L) return(NULL)
		data.frame(row = r, k = b$k, time = b$time, begins = b$begins, lonely = is.na(b$opens))
	}))
	if (is.null(closes)) return(none)
	closes <- closes[!(paste(closes$row, closes$k) %in% names(tied)), , drop = FALSE]
	if (nrow(closes) < 2L || !any(closes$lonely)) return(none)
	found <- list()
	verbal <- which(ann$is_main %in% TRUE)
	for (a in which(closes$lonely)) {
		for (b in seq_len(nrow(closes))) {
			if (a == b || (closes$lonely[b] && b < a)) next
			if (identical(ann$tierName[closes$row[a]], ann$tierName[closes$row[b]])) next
			if (min(closes$time[a], closes$time[b]) - max(closes$begins[a], closes$begins[b]) <= 0) next
			gap <- abs(closes$time[a] - closes$time[b])
			if (gap > CLOSING_TOLERANCE) next
			found[[length(found) + 1L]] <- c(a, b, gap, abs(match(closes$row[a], verbal) - match(closes$row[b], verbal)))
		}
	}
	if (length(found) == 0L) return(none)
	found <- do.call(rbind, found)
	# the nearest row first: the times inside an annotation are read from the place in its text, and a partner on the
	# line above shows the reader why the row begins where it does
	found <- found[order(found[, 4], found[, 3], found[, 1], found[, 2]), , drop = FALSE]
	done <- integer(0)
	served <- character(0)
	out <- none
	paired <- function(row, upto) any((pairs$i_row == row & pairs$i_occurrence <= upto) | (pairs$j_row == row & pairs$j_occurrence <= upto))
	# nothing in front of the closing bracket ties the row to a column: no bracket of a pair, no closing bracket
	free <- function(row, k) {
		b <- brackets[[row]]
		at <- which(b$char == "]" & b$k == k)
		k == 1L && !paste(row, k) %in% names(tied) && !paste(row, k) %in% tied && !paired(row, sum(b$char[seq_len(at)] == "["))
	}
	for (q in seq_len(nrow(found))) {
		a <- found[q, 1]
		b <- found[q, 2]
		# every bracket without an opening one gets its nearest partner; a partner serves the brackets of several tiers
		# ('((laughs))]' and '\u00b0h]' of two speakers both end with '[[[((laughs))]]]' of a third, 406_002), one per tier
		if ((a %in% done && (!closes$lonely[b] || b %in% done)) || paste(ann$tierName[closes$row[a]], b) %in% served) next
		if (closes$lonely[b] && paste(ann$tierName[closes$row[b]], a) %in% served) next
		low <- if (closes$row[a] > closes$row[b]) a else b
		up <- if (low == a) b else a
		before_low <- paste(closes$row[low], closes$k[low] - 1L)
		before_up <- paste(closes$row[up], closes$k[up] - 1L)
		kind <- if (identical(unname(tied[before_low]), before_up)) {
			"stretch"
		} else if (free(closes$row[low], closes$k[low]) && !isTRUE(ann$behind_partner[closes$row[low]]) && !isTRUE(ann$behind_partner[closes$row[up]])) {
			"start"
		} else {
			next
		}
		done <- c(done, a, if (closes$lonely[b]) b)
		served <- c(served, paste(ann$tierName[closes$row[a]], b), paste(ann$tierName[closes$row[b]], a))
		out <- rbind(out, data.frame(low_row = closes$row[low], low_occurrence = closes$k[low], up_row = closes$row[up], up_occurrence = closes$k[up],
		                             kind = kind, up_free = kind == "start" && free(closes$row[up], closes$k[up])))
	}
	# a row begins at one column: its first pair counts
	out <- out[!(out$kind == "start" & duplicated(paste(out$low_row, out$kind))), , drop = FALSE]
	rownames(out) <- NULL
	out
}

# Printed line and column of the k-th closing bracket of a row (NULL: not in these lines).
.closing_place <- function(lines, k) {
	if (length(lines) == 0L || is.na(k) || k < 1L) return(NULL)
	counts <- stringr::str_count(lines, stringr::fixed("]"))
	total <- cumsum(counts)
	line <- which(total >= k)[1]
	if (is.na(line)) return(NULL)
	c(line, which(helper_text_graphemes_split(lines[line]) == "]")[k - (total[line] - counts[line])])
}

# The columns the first line of row `i` has to begin further right so that its closing bracket stands under its
# partner in the rows set before (.closing_pairs(), kind 'start'), or by which it makes room for a longer partner
# below (`close_lead`); `given`: the columns it has been moved already. NA: no such row, or the bracket is not on its
# first line.
.closing_shift <- function(ann, i, cache, lines, given = 0L) {
	closing <- .PASS$closing
	mine <- if (is.null(closing)) NULL else closing[closing$low_row == i & closing$kind == "start", , drop = FALSE]
	if (!is.null(mine) && nrow(mine) > 0L) {
		own <- .closing_place(lines, mine$low_occurrence[1])
		above <- if (is.null(cache[[mine$up_row[1]]])) NULL else .closing_place(cache[[mine$up_row[1]]]$lines, mine$up_occurrence[1])
		if (is.null(own) || is.null(above) || own[1] != 1L) return(NA_integer_)
		return(as.integer(above[2] - own[2]))
	}
	lead <- if (is.null(ann$close_lead)) 0L else ann$close_lead[i]
	if (is.na(lead) || lead <= 0L) return(NA_integer_)
	as.integer(lead - given)
}

# Fill in front of the k-th closing bracket of a text, inside the stretch that ends with it. A word that runs on behind
# the bracket is not torn: the fill goes behind the last blank of the stretch. The text comes back unchanged where the
# stretch begins the row (nothing but the talk stands in front of the bracket) or has no place for the fill.
.fill_before_closing <- function(text, k, n, filler_inside) {
	chars <- strsplit(text, "", fixed = TRUE)[[1]]
	close <- which(chars == "]")[k]
	if (is.na(close) || n < 1L) return(text)
	before <- which(chars[seq_len(close - 1L)] %in% c("[", "]"))
	if (length(before) == 0L) return(text)
	start <- max(before)
	inner <- chars[seq_len(close - 1L)]
	inner <- inner[seq_along(inner) > start]
	if (length(inner) == 0L || HARD_BREAK_CHAR %in% inner) return(text)
	behind <- stringr::str_extract(paste(chars[seq_along(chars) > close], collapse = ""), "^[\\[\\]]*.")
	runs_on <- stringr::str_detect(inner[length(inner)], "^[\\p{L}\\p{N}:]$") && !is.na(behind) && stringr::str_detect(behind, "[\\p{L}\\p{N}]$")
	at <- close - 1L
	if (runs_on) {
		blank <- which(inner == " ")
		if (length(blank) == 0L) return(text)
		at <- start + max(blank)
	}
	fill <- detect_bracket_filler_new(paste0("[", paste(inner, collapse = ""), "]"), filler_inside, phase_chars = FALSE)
	paste(append(chars, rep(fill, n), after = at), collapse = "")
}

# The pairs of .closing_pairs() on the measured rows: where the two brackets are not in one column yet, the shorter
# stretch is filled (kind 'stretch'), or the upper row gives way to a lower row whose talk in front of its bracket is
# longer than the room (kind 'start': fill in front of the upper bracket, or the upper row begins further right). Kept
# only where the two brackets then stand in one column, no row gets a line more and none runs beyond the width.
.closing_fill <- function(ann, closing, measured, measure_all, width) {
	if (is.null(closing) || nrow(closing) == 0L) return(ann)
	if (is.null(ann$close_lead)) ann$close_lead <- rep(0L, nrow(ann))
	too_wide <- function(m, rows) sum(vapply(rows, function(r) sum(nchar(m[[r]]$lines, type = "width") > width), numeric(1)))
	places <- function(m, q) {
		list(low = if (is.null(m[[closing$low_row[q]]])) NULL else .closing_place(m[[closing$low_row[q]]]$lines, closing$low_occurrence[q]),
		     up = if (is.null(m[[closing$up_row[q]]])) NULL else .closing_place(m[[closing$up_row[q]]]$lines, closing$up_occurrence[q]))
	}
	for (q in seq_len(nrow(closing))) {
		low <- closing$low_row[q]
		up <- closing$up_row[q]
		now <- places(measured, q)
		if (is.null(now$low) || is.null(now$up) || now$low[2] == now$up[2]) next
		difference <- now$low[2] - now$up[2]
		tried <- ann
		if (closing$kind[q] == "stretch") {
			before_low <- .closing_place(measured[[low]]$lines, closing$low_occurrence[q] - 1L)
			before_up <- .closing_place(measured[[up]]$lines, closing$up_occurrence[q] - 1L)
			if (is.null(before_low) || is.null(before_up) || before_low[2] != before_up[2]) next
			if (before_low[1] != now$low[1] || before_up[1] != now$up[1]) next
			row <- if (difference > 0L) up else low
			tried$text[row] <- .fill_before_closing(ann$text[row], if (difference > 0L) closing$up_occurrence[q] else closing$low_occurrence[q],
			                                        abs(difference), ann$filler_inside[row])
		} else {
			# the lower row stands left of its partner where its bracket is not on its first line: left as it is
			if (difference < 0L || now$low[1] != 1L) next
			tried$text[up] <- .fill_before_closing(ann$text[up], closing$up_occurrence[q], difference, ann$filler_inside[up])
			if (identical(tried$text[up], ann$text[up])) {
				if (!isTRUE(closing$up_free[q]) || now$up[1] != 1L || any(closing$low_row == up & closing$kind == "start")) next
				tried$close_lead[up] <- ann$close_lead[up] + as.integer(difference)
			}
		}
		if (identical(tried$text, ann$text) && identical(tried$close_lead, ann$close_lead)) next
		all_again <- measure_all(tried)
		then <- places(all_again, q)
		if (is.null(then$low) || is.null(then$up) || then$low[2] != then$up[2]) next
		rows <- c(low, up)
		if (any(vapply(rows, function(r) length(all_again[[r]]$lines) > length(measured[[r]]$lines), logical(1)))) next
		if (is.finite(width) && too_wide(all_again, rows) > too_wide(measured, rows)) next
		ann <- tried
		measured <- all_again
	}
	ann
}

# The fill of apply_bracket_interna_padding() once more, on the texts as they stand after the widenings: a bracket
# widened for a description ('[que te   lo+]') or a translation is longer than its partner again, and the partner
# closed two columns early (1706_001). A bracket with a line break asked inside is left alone, and a fill that would
# give the row one more printed line is not made (206_003: 23 blanks broke the partner twice).
.bracket_fill_again <- function(ann, pairs, measured, measure_row) {
	if (is.null(pairs) || nrow(pairs) == 0L) return(ann)
	for (round in seq_len(3L)) {
		before <- ann$text
		for (p in seq_len(nrow(pairs))) {
			i <- pairs$i_row[p]
			j <- pairs$j_row[p]
			seg_i <- extract_bracket_segment(ann$text[i], pairs$i_occurrence[p])
			seg_j <- extract_bracket_segment(ann$text[j], pairs$j_occurrence[p])
			if (is.null(seg_i) || is.null(seg_j)) next
			if (stringr::str_detect(seg_i$content, stringr::fixed(HARD_BREAK_CHAR)) || stringr::str_detect(seg_j$content, stringr::fixed(HARD_BREAK_CHAR))) next
			if (stringr::str_detect(seg_i$content, "^\\[+[^\\[]*\\[") || stringr::str_detect(seg_j$content, "^\\[+[^\\[]*\\[")) next
			difference <- seg_j$length - seg_i$length + .pair_double_shift(ann$content[i], pairs$i_occurrence[p], ann$content[j], pairs$j_occurrence[p])
			if (difference == 0L) next
			row <- if (difference > 0L) i else j
			tried <- ann
			tried$text[row] <- pad_bracket_segment(ann$text[row], if (difference > 0L) seg_i else seg_j, abs(difference), ann$filler_inside[row])
			if (is.null(measured[[row]]) || length(measure_row(tried, row)$lines) > length(measured[[row]]$lines)) next
			ann <- tried
		}
		if (identical(ann$text, before)) break
	}
	ann
}

# Two double brackets '[[' that are partners begin in one column (user 30.12.2026: the opening brackets of a pair
# stand in one column). The pairs tie the first bracket of the one to the second of the other (the second belongs to
# the inner overlap), and the follower stood one column to the left: '[[hm a' under '(el) [[efe', nccsp05_005. The
# columns the second side is off by: +1 where the pair runs from a first to a second bracket, -1 the other way.
.pair_double_shift <- function(content_i, occurrence_i, content_j, occurrence_j) {
	side <- function(content, occurrence) {
		at <- stringr::str_locate_all(content, stringr::fixed("["))[[1]][, "start"]
		if (is.na(occurrence) || occurrence > length(at)) return(0L)
		before <- occurrence > 1L && at[occurrence - 1L] == at[occurrence] - 1L
		behind <- occurrence < length(at) && at[occurrence + 1L] == at[occurrence] + 1L
		if (behind && !before) 1L else if (before && !behind) 2L else 0L
	}
	side_i <- side(content_i, occurrence_i)
	side_j <- side(content_j, occurrence_j)
	if (side_i == 1L && side_j == 2L) 1L else if (side_i == 2L && side_j == 1L) -1L else 0L
}

extract_bracket_segment <- function(text, occurrence) {
	if (is.na(text)) return(NULL)
	open_positions <- stringr::str_locate_all(text, stringr::fixed("["))[[1]][, "start"]
	if (length(open_positions) < occurrence) return(NULL)
	start_position <- open_positions[occurrence]
	rest <- substr(text, start_position + 1L, nchar(text))
	close_offset <- stringr::str_locate(rest, stringr::fixed("]"))[1, "start"]
	if (is.na(close_offset)) return(NULL)
	end_position <- start_position + close_offset
	list(
		start   = start_position,
		end     = end_position,
		content = substr(text, start_position, end_position),
		length  = end_position - start_position + 1L,
		before  = stringr::str_trim(substr(text, start_position - 1L, start_position - 1L)),
		after   = stringr::str_trim(substr(text, end_position + 1L, end_position + 1L))
	)
}

pad_bracket_segment <- function(text, segment, difference, filler_inside) {
	insert_char <- detect_bracket_filler_new(segment$content, filler_inside,
	                                         phase_chars = FALSE)
	inner <- substr(segment$content, 2L, nchar(segment$content) - 1L)
	space_inside <- stringi::stri_locate_last(inner, regex = " ")[1, "start"]

	# a word that runs on behind the bracket ('di]][JISte', 208_005) is not torn by the fill: the fill goes in front
	# of its part inside the bracket (user 25.12.2026)
	behind <- stringr::str_extract(substr(text, segment$end + 1L, nchar(text)), "^[\\[\\]]*.")
	word_runs_on <- stringr::str_detect(substr(inner, nchar(inner), nchar(inner)), "^[\\p{L}\\p{N}:]$") &&
		!is.na(behind) && stringr::str_detect(behind, "[\\p{L}\\p{N}]$")
	if (!word_runs_on && (segment$after == "" || stringr::str_detect(segment$after, "\\W"))) {
		insert_position <- segment$end - 1L
	} else if (!is.na(space_inside)) {
		insert_position <- segment$start + space_inside
	} else if (word_runs_on || segment$before == "" || stringr::str_detect(segment$before, "\\W")) {
		insert_position <- segment$start
	} else {
		insert_position <- segment$end - 1L
		insert_char <- "_"
	}

	paste0(
		substr(text, 1L, insert_position),
		strrep(insert_char, difference),
		substr(text, insert_position + 1L, nchar(text))
	)
}

# ===== DOUBLE BRACKET FLATTENING =====
# "[[" marks two overlaps starting simultaneously. When the INNER bracket's
# partner lies temporally (and thus visually) LEFT of the OUTER bracket's
# partner, the nesting is flattened into two sequential segments:
# "[[A] rest]" -> "[A][rest]" (the outer "[" moves behind the inner "]").
# Pair occurrences of the row are swapped accordingly. (User rule 2026-08-10.)

apply_double_bracket_flattening <- function(ann, pairs) {
	if (nrow(pairs) == 0) return(list(ann = ann, pairs = pairs))

	bracket_time <- function(row, occurrence) {
		graphemes <- helper_text_graphemes_split(ann$content[row])
		positions <- which(graphemes == "[")
		if (occurrence > length(positions)) return(NA_real_)
		duration <- max(ann$endsec[row] - ann$startsec[row], 0)
		ann$startsec[row] +
			duration * (positions[occurrence] - 1L) / max(length(graphemes) - 1L, 1L)
	}

	for (j in unique(pairs$j_row)) {
		row_pairs <- pairs[pairs$j_row == j, , drop = FALSE]
		if (!(1L %in% row_pairs$j_occurrence && 2L %in% row_pairs$j_occurrence)) next

		graphemes <- helper_text_graphemes_split(ann$content[j])
		positions <- which(graphemes == "[")
		if (length(positions) < 2 || positions[1] > 2L ||
		    positions[2] != positions[1] + 1L) next

		outer_pair <- row_pairs[row_pairs$j_occurrence == 1L, ][1, ]
		inner_pair <- row_pairs[row_pairs$j_occurrence == 2L, ][1, ]
		outer_target_time <- bracket_time(outer_pair$i_row, outer_pair$i_occurrence)
		inner_target_time <- bracket_time(inner_pair$i_row, inner_pair$i_occurrence)
		if (is.na(outer_target_time) || is.na(inner_target_time)) next
		if (inner_target_time >= outer_target_time) next

		close_positions <- which(graphemes == "]")
		inner_close <- close_positions[close_positions > positions[2]][1]
		if (is.na(inner_close)) next

		before <- if (positions[1] > 1) {
			paste(graphemes[1:(positions[1] - 1L)], collapse = "")
		} else {
			""
		}
		inner_segment <- paste(graphemes[positions[2]:inner_close], collapse = "")
		rest <- if (inner_close < length(graphemes)) {
			paste(graphemes[(inner_close + 1L):length(graphemes)], collapse = "")
		} else {
			""
		}
		rest <- sub("^\\s+", "", rest)
		# No rest segment: the outer bracket closes right after the inner
		# one ("[[X]]"). There is nothing to sequentialize - flattening
		# would fabricate an empty "[]" pair, which broke the endless-roll
		# guarantee of one line per annotation (task 3, 2026-08-24). The
		# nested pair stays and anchors via the outer-hugs-inner rule.
		if (rest == "" || startsWith(rest, "]")) next
		ann$content[j] <- paste0(before, inner_segment, "[", rest)

		swap <- pairs$j_row == j & pairs$j_occurrence %in% c(1L, 2L)
		pairs$j_occurrence[swap] <- ifelse(pairs$j_occurrence[swap] == 1L, 2L, 1L)
	}
	list(ann = ann, pairs = pairs)
}

# ===== SYMBOL MERGE (identical anchors in one cluster -> one) =====
# Markers have no temporal extension, so identical anchor symbols within
# ONE uninterrupted run of anchor characters denote the same point in time
# and collapse into a single symbol - even when other marker types stand
# between them ("|#|" -> "|#", "|#|#" -> "|#"). The first occurrence wins,
# so the order of the different marker types is preserved. A space or any
# text ends the cluster, because that means real temporal distance.
# Purely textual rule (user decisions 2026-08-10 / 2026-08-13). The
# occurrence remap lets several matched anchors target the merged symbol.

apply_symbol_merge <- function(ann, anchor_char_set, mm_matches = NULL,
                               time_tolerance = 0.5,
                               point_chars = character(0),
                               time_tolerance_point = 0.2,
                               no_fold = NULL) {
	events <- vector("list", nrow(ann))
	old <- lapply(ann$content, function(x) if (is.na(x)) character(0) else helper_text_graphemes_split(x))
	new <- old
	to <- lapply(old, seq_along)
	identities <- names(.MARK$kind)
	# an identity folded away -> the identity that stands in its place
	alias <- character(0)
	# verbal rows first: a layer mark carries the identity of its verbal mark,
	# and two of them are one mark only when their verbal marks are one
	is_main <- if (is.null(ann$is_main)) rep(FALSE, nrow(ann)) else ann$is_main %in% TRUE
	for (r in c(which(is_main), which(!is_main))) {
		graphemes <- old[[r]]
		if (length(graphemes) == 0) next
		shown <- graphemes
		if (!is_main[r] && length(alias) > 0L) {
			renamed <- shown %in% names(alias)
			shown[renamed] <- alias[shown[renamed]]
		}
		keep <- rep(TRUE, length(graphemes))
		onto <- seq_along(graphemes)
		is_main_row <- isTRUE(ann$is_main[r])
		seam_blanks <- .seam_blank_positions(ann, r, graphemes)
		numbers <- list()
		# the standing mark of each kind in the cluster
		cluster <- list()
		for (g_idx in seq_along(graphemes)) {
			g <- graphemes[g_idx]
			if (g %in% anchor_char_set) {
				of_kind <- .mark_kind(g)
				original <- if (is.null(numbers[[g]])) 1L else numbers[[g]] + 1L
				numbers[[g]] <- original
				standing <- cluster[[of_kind]]
				tol_g <- if (g %in% point_chars) time_tolerance_point else time_tolerance
				vetoed <- !is.null(no_fold) && nrow(no_fold) > 0 &&
					any(no_fold$row == r & no_fold$char == g &
					    no_fold$occurrence == original)
				time_second <- .layer_time_for_main(ann, mm_matches, r, g, original)
				mergeable <- FALSE
				if (!is.null(standing)) {
					same_time <- is.na(standing$time) || is.na(time_second) ||
						abs(standing$time - time_second) <= tol_g
					one_mark <- is_main[r] || identical(shown[standing$index], shown[g_idx]) ||
						!(shown[standing$index] %in% identities) || !(shown[g_idx] %in% identities)
					mergeable <- !vetoed && same_time && one_mark
					events[[r]][[length(events[[r]]) + 1]] <- data.frame(
						row = r, char = g,
						occurrence_first = standing$occurrence,
						occurrence_second = original,
						merged = mergeable,
						vetoed = vetoed,
						time_first = standing$time,
						time_second = time_second,
						char_first = standing$char,
						stringsAsFactors = FALSE)
				}
				if (mergeable) {
					keep[g_idx] <- FALSE
					onto[g_idx] <- standing$index
					stands <- shown[standing$index]
					falls <- shown[g_idx]
					if (!(stands %in% identities)) {
						shown[standing$index] <- falls
					} else if (falls %in% identities && !identical(stands, falls)) {
						alias[falls] <- stands
					}
				} else {
					cluster[[of_kind]] <- list(index = g_idx, char = g, occurrence = original, time = time_second)
				}
			} else if (g_idx %in% seam_blanks) {
				# the blank the engine set between two annotations is no
				# distance in time: the marks on its two sides are one cluster
			} else if (is_main_row && g == " " &&
			           isTRUE({
			           	nxt <- g_idx + 1L
			           	while (nxt <= length(graphemes) && graphemes[nxt] == " ") nxt <- nxt + 1L
			           	nxt <= length(graphemes) && g_idx > 1L && graphemes[g_idx - 1L] %in% anchor_char_set &&
			           		!is.null(cluster[[.mark_kind(graphemes[nxt])]])
			           })) {
				# a typed blank between two equal marks of the same time does not
				# part them: rule 3.2 holds in the verbal row too ("para+ +aBAjo"
				# printed two marks side by side, 706_002; user 14.12.2026)
			} else if (is_main_row && g == "_") {
				# the underscore only says that two words are slurred: marks on its
				# two sides are one cluster, as at a blank (user 25.12.2026)
			} else if (g == "=") {
				# Latching means "no gap": a "=" between two marks does not
				# end the cluster, so "|=|" folds to one "|" under the
				# same time guard (user comments 207_021 K0/K2,
				# 2026-08-17).
			} else {
				cluster <- list()
			}
		}
		new[[r]] <- shown[keep]
		to[[r]] <- cumsum(keep)[onto]
	}
	followed <- .mark_follow(ann, mm_matches, old, new, to)
	events <- unlist(events, recursive = FALSE)
	list(ann = followed$ann, mm = followed$mm,
	     fold = list(old = old, new = new, to = to),
	     events = if (length(events) > 0) do.call(rbind, events) else NULL)
}

# Unfold at break: a fold is undone when the closing description of the
# merged mark runs past a line break - the closing half then belongs on
# the line where its description ends, the opening half on the next line
# (user mock-up 207_024, 2026-08-17). This detector compares, per merged
# event, the rendered line of the merged mark with the line of the SAME
# annotation's opening mark; a later line means the fold crossed a break.

.folds_across_break <- function(ann, merge_events, mm_matches, fold,
                                preliminary, anchor_char_set = character(0)) {
	empty <- data.frame(row = integer(0), char = character(0),
	                    occurrence = integer(0), first = integer(0), char_first = character(0),
	                    stringsAsFactors = FALSE)
	if (is.null(merge_events) || is.null(mm_matches) ||
	    nrow(mm_matches) == 0) return(empty)
	merged_events <- merge_events[merge_events$merged, , drop = FALSE]
	out <- list()
	for (k in seq_len(nrow(merged_events))) {
		ev <- merged_events[k, , drop = FALSE]
		r <- ev$row
		unfolded <- data.frame(row = r, char = ev$char, occurrence = ev$occurrence_second,
		                       first = ev$occurrence_first, char_first = ev$char_first, stringsAsFactors = FALSE)
		# the one printed mark of the two that folded
		place <- .mark_printed(fold, r, ev$char_first, ev$occurrence_first)
		g <- place$char
		if (!isTRUE(ann$is_main[r])) {
			# Layer-row fold (a shared seam mark): crossed a break when
			# the two matched main marks render on different lines.
			seam <- mm_matches[mm_matches$layer_row == r &
			                   mm_matches$char == g &
			                   mm_matches$layer_occurrence %in% place$occurrence, , drop = FALSE]
			if (nrow(seam) < 2) next
			lines_hit <- rep(NA_integer_, 2)
			rows_hit <- rep(NA_integer_, 2)
			for (m in 1:2) {
				main_row <- seam$main_row[m]
				cache_m <- preliminary[[main_row]]
				if (is.null(cache_m)) break
				pos <- cache_m$positions[cache_m$positions$char == g &
				                         cache_m$positions$occurrence == seam$main_occurrence[m], ,
				                         drop = FALSE]
				if (nrow(pos) == 0) break
				lines_hit[m] <- pos$line[1]
				rows_hit[m] <- main_row
			}
			if (anyNA(lines_hit)) next
			if (rows_hit[1] != rows_hit[2] || lines_hit[1] != lines_hit[2]) {
				out[[length(out) + 1]] <- unfolded
			}
			next
		}
		cache <- preliminary[[r]]
		if (is.null(cache)) next
		merged_occ <- place$occurrence
		hit <- cache$positions[cache$positions$char == g &
		                       cache$positions$occurrence == merged_occ, ,
		                       drop = FALSE]
		if (nrow(hit) == 0) next
		# A word-internal fold stays folded: unfolding would put the hard
		# break inside the word and tear it apart ("l%eVA:Nta" ->
		# "l%" / "%eVA:Nta"). Only clusters with a word boundary on at
		# least one side may unfold (user mock-up 207_024, 2026-08-17).
		graphemes_r <- helper_text_graphemes_split(ann$text[r])
		merged_index <- .mark_place(graphemes_r, g, merged_occ)
		if (!is.na(merged_index)) {
			cluster_chars <- c(anchor_char_set, "=")
			left_index <- merged_index
			while (left_index > 1L &&
			       graphemes_r[left_index - 1L] %in% cluster_chars) {
				left_index <- left_index - 1L
			}
			right_index <- merged_index
			while (right_index < length(graphemes_r) &&
			       graphemes_r[right_index + 1L] %in% cluster_chars) {
				right_index <- right_index + 1L
			}
			word_left <- left_index > 1L &&
				.grapheme_in_word(graphemes_r, left_index - 1L)
			word_right <- right_index < length(graphemes_r) &&
				.grapheme_in_word(graphemes_r, right_index + 1L)
			if (word_left && word_right) next
			# A seam does not force a line break (user decision 2026-12-06):
			# the fold is undone only where the line breaks anyway - the
			# cluster is the first or the last thing on its printed line.
			# Undone in the middle of a line, every seam of a long turn
			# became a hard break and the lines began and ended with marks
			# (203_002: four rounds, thirteen breaks, a line of one mark).
			if (!.cluster_at_line_edge(cache$lines[hit$line[1]],
			                           hit$col[1] - (merged_index - left_index),
			                           hit$col[1] + (right_index - merged_index),
			                           nchar(ann$prefix_cont[r]))) next
			# At the END of a line that the turn continues below, the opening
			# half would start its description at the edge with nothing above
			# it: the mark stands twice, closing here, opening on the next line
			# (user decision P20, 08.12.2026).
			if (hit$line[1] < length(cache$lines) &&
			    .cluster_ends_line(cache$lines[hit$line[1]],
			                       hit$col[1] + (right_index - merged_index))) {
				out[[length(out) + 1]] <- unfolded
				next
			}
		}
		# The closing half may sit on EITHER of the two folded
		# occurrences - the matcher assigns them by time, not by order.
		candidates <- mm_matches[mm_matches$main_row == r &
		                         mm_matches$char == g &
		                         mm_matches$main_occurrence %in% merged_occ, , drop = FALSE]
		for (cm in seq_len(nrow(candidates))) {
			layer_row <- candidates$layer_row[cm]
			layer_occ <- candidates$layer_occurrence[cm]
			before <- .mark_neighbor(helper_text_graphemes_split(ann$content[layer_row]), g, layer_occ, -1L)
			if (before$occurrence < 1L) next
			open_match <- mm_matches[mm_matches$layer_row == layer_row &
			                         mm_matches$char == before$char &
			                         mm_matches$layer_occurrence %in%
			                         	before$occurrence, , drop = FALSE]
			if (nrow(open_match) == 0 || open_match$main_row[1] != r) next
			open_hit <- cache$positions[cache$positions$char == before$char &
			                            cache$positions$occurrence == open_match$main_occurrence[1], ,
			                            drop = FALSE]
			if (nrow(open_hit) == 0) next
			if (hit$line[1] > open_hit$line[1]) {
				out[[length(out) + 1]] <- unfolded
				break
			}
		}
	}
	if (length(out) == 0) return(empty)
	do.call(rbind, out)
}

# An unfolded pair stands as two marks of one tier: the first closes the
# earlier action, the second opens the next. The matcher puts each layer
# symbol on the typed mark nearest in time and may put both on ONE of the
# two; then the other mark stands alone, and the hard break between the
# halves leaves the closing description on the wrong line (203_002, the
# square of stuf1, 2026-12-06). Only the matches of this layout run change;
# compute_mm_symbol_matches() and helper_layout_symbol_matches() keep theirs.
.unfold_roles <- function(mm_matches, no_fold, ann) {
	same <- list(ann = ann, mm = mm_matches, no_fold = no_fold)
	if (is.null(no_fold) || nrow(no_fold) == 0 || is.null(mm_matches) ||
	    nrow(mm_matches) == 0) return(same)
	# the frame of a round has no rendered text yet: the role is read from
	# the content
	read <- ann
	if (is.null(read$text)) read$text <- read$content
	old <- lapply(ann$content, function(x) if (is.na(x)) character(0) else helper_text_graphemes_split(x))
	new <- old
	main_at <- .mark_places(old, mm_matches$main_row, mm_matches$char, mm_matches$main_occurrence)
	layer_at <- .mark_places(old, mm_matches$layer_row, mm_matches$char, mm_matches$layer_occurrence)
	given <- main_at
	first_chars <- .no_fold_first(no_fold)
	for (k in seq_len(nrow(no_fold))) {
		row <- no_fold$row[k]
		if (!isTRUE(ann$is_main[row])) next
		if (anyNA(c(no_fold$first[k], no_fold$occurrence[k]))) next
		closing <- .mark_place(old[[row]], first_chars[k], no_fold$first[k])
		opening <- .mark_place(old[[row]], no_fold$char[k], no_fold$occurrence[k])
		if (is.na(closing) || is.na(opening)) next
		for (m in which(mm_matches$main_row == row & given %in% c(closing, opening))) {
			opens <- .description_after_symbol(read, mm_matches$layer_row[m],
			                                   mm_matches$char[m],
			                                   mm_matches$layer_occurrence[m]) > 0L
			main_at[m] <- if (opens) opening else closing
			# the layer mark carries the identity of the half it belongs to
			if (!is.na(layer_at[m])) new[[mm_matches$layer_row[m]]][layer_at[m]] <- old[[row]][main_at[m]]
		}
	}
	followed <- .mark_follow(ann, mm_matches, old, new, NULL, main_at, layer_at)
	list(ann = followed$ann, mm = followed$mm, no_fold = .no_fold_rename(no_fold, old, new))
}

# Is the cluster in columns first_col..last_col the first or the last thing
# on its printed line (nothing but blanks between the prefix and the
# cluster, or behind it)?
.cluster_at_line_edge <- function(line, first_col, last_col, pad) {
	if (is.na(line) || is.na(first_col) || is.na(last_col)) return(FALSE)
	graphemes <- helper_text_graphemes_split(line)
	before <- if (first_col - 1L > pad) graphemes[(pad + 1L):(first_col - 1L)] else character(0)
	behind <- if (last_col < length(graphemes)) graphemes[(last_col + 1L):length(graphemes)] else character(0)
	blank <- function(x) length(x) == 0L || all(stringr::str_detect(x, "^\\s$"))
	blank(before) || blank(behind)
}

# Is nothing but blanks behind column `last_col` of the printed line?
.cluster_ends_line <- function(line, last_col) {
	if (is.na(line) || is.na(last_col)) return(FALSE)
	graphemes <- helper_text_graphemes_split(line)
	if (last_col >= length(graphemes)) return(TRUE)
	all(stringr::str_detect(graphemes[(last_col + 1L):length(graphemes)], "^\\s$"))
}

# Does the grapheme at `index` belong to a word? Letters and digits do; a
# sign that does not end a word (mark, lengthening colon, bracket, "!",
# "<<...>", parentheses inside a word) does when a letter is reached through
# such signs ("aFLO:" is one word with what follows, 203_002, 2026-12-06;
# "FRE$:n[o" is one word, user 09.12.2026).
.grapheme_in_word <- function(graphemes, index) {
	if (index < 1L || index > length(graphemes)) return(FALSE)
	letter <- function(g) stringr::str_detect(g, "^[\\p{L}\\p{N}\\ue000]$")
	if (letter(graphemes[index])) return(TRUE)
	if (.word_boundary_at(graphemes, index)) return(FALSE)
	for (step in c(-1L, 1L)) {
		at <- index + step
		while (at >= 1L && at <= length(graphemes) && !letter(graphemes[at]) &&
		       !.word_boundary_at(graphemes, at)) {
			at <- at + step
		}
		if (at >= 1L && at <= length(graphemes) && letter(graphemes[at])) return(TRUE)
	}
	FALSE
}

# Does a word end at `index`? Blanks, "=", "/", ">", the quiet sign, the final
# signs ". , ; ? -" and the parentheses of a pause or comment ("(0.4)", "(.)",
# "((laughs))") end a word; "_" joins words ("o_sea" is one, user 09.12.2026).
.word_boundary_at <- function(graphemes, index) {
	g <- graphemes[index]
	# the quiet sign that closes or opens in the middle of a word is no end of it ("M\u00c1\u00b0*S.", 204_004)
	if (identical(g, "\u00b0") && index > 1L && index < length(graphemes) &&
	    stringr::str_detect(graphemes[index - 1L], "^[\\p{L}\\p{N}]$")) {
		at <- index + 1L
		while (at < length(graphemes) && !stringr::str_detect(graphemes[at], "^[\\p{L}\\p{N}\\s]$") &&
		       !(graphemes[at] %in% c("=", "/", ">", "\u00b0", ".", ",", ";", "?", "-", "(", ")", HARD_BREAK_CHAR))) at <- at + 1L
		if (stringr::str_detect(graphemes[at], "^[\\p{L}\\p{N}]$")) return(FALSE)
	}
	if (stringr::str_detect(g, "^\\s$") ||
	    g %in% c("=", "/", ">", "\u00b0", ".", ",", ";", "?", "-", HARD_BREAK_CHAR)) {
		return(TRUE)
	}
	if (identical(g, "_")) {
		# "_" between two marks is typed room, not a joint ("sin|%&_|%&ms", 208_001)
		left <- index - 1L
		while (left >= 1L && graphemes[left] == "_") left <- left - 1L
		right <- index + 1L
		while (right <= length(graphemes) && graphemes[right] == "_") right <- right + 1L
		word_sign <- function(at) {
			at >= 1L && at <= length(graphemes) &&
				(stringr::str_detect(graphemes[at], "^[\\p{L}\\p{N}\\ue000]$") ||
				 graphemes[at] %in% c(":", "[", "]", "(", ")", "!", "<"))
		}
		return(!word_sign(left) && !word_sign(right))
	}
	in_pause <- function(h) stringr::str_detect(h, "^\\p{N}$") || h %in% c(".", "-", "(", ")")
	if (identical(g, "(")) return(index < length(graphemes) && in_pause(graphemes[index + 1L]))
	if (identical(g, ")")) return(index > 1L && in_pause(graphemes[index - 1L]))
	FALSE
}

# Two layer symbols that were matched to the SAME main symbol denote the
# same point in time. When only whitespace separates them, that whitespace
# is dropped so they become textually adjacent - the cluster merge then
# folds them into one symbol (user rule 2026-08-13).

collapse_equivalent_layer_gaps <- function(ann, mm_matches, anchor_char_set,
                                           time_tolerance = 0.5,
                                           point_chars = character(0),
                                           time_tolerance_point = 0.2) {
	if (nrow(mm_matches) == 0) return(ann)
	for (i in seq_len(nrow(ann))) {
		chars <- ann$align_chars[i]
		if (is.na(chars) || nchar(chars) == 0 || is.na(ann$align_mode[i])) next
		char_vector <- strsplit(chars, "")[[1]]
		my_matches <- mm_matches[mm_matches$layer_row == i, , drop = FALSE]
		if (nrow(my_matches) < 2) next
		graphemes <- helper_text_graphemes_split(ann$content[i])
		positions <- symbol_positions_in_text(ann$content[i], char_vector)
		if (nrow(positions) < 2) next
		positions <- positions[order(positions$index), , drop = FALSE]

		match_of <- function(char, occurrence) {
			hit <- my_matches[my_matches$char == char &
			                  my_matches$layer_occurrence == occurrence, , drop = FALSE]
			if (nrow(hit) == 0) return(NULL)
			hit[1, , drop = FALSE]
		}
		# Same point in time = same marker cluster in the main AND the two
		# main symbols actually pass the merge guard.
		same_point <- function(char_a, occurrence_a, char_b, occurrence_b) {
			hit_a <- match_of(char_a, occurrence_a)
			hit_b <- match_of(char_b, occurrence_b)
			if (is.null(hit_a) || is.null(hit_b)) return(FALSE)
			if (hit_a$main_row[1] != hit_b$main_row[1]) return(FALSE)
			main_row <- hit_a$main_row[1]
			cluster_a <- .symbol_cluster_start(ann$content[main_row],
			                                   anchor_char_set, char_a,
			                                   hit_a$main_occurrence[1])
			cluster_b <- .symbol_cluster_start(ann$content[main_row],
			                                   anchor_char_set, char_b,
			                                   hit_b$main_occurrence[1])
			if (is.na(cluster_a) || is.na(cluster_b) || cluster_a != cluster_b) {
				return(FALSE)
			}
			time_a <- .layer_time_for_main(ann, mm_matches, main_row, hit_a$char[1], hit_a$main_occurrence[1])
			time_b <- .layer_time_for_main(ann, mm_matches, main_row, hit_b$char[1], hit_b$main_occurrence[1])
			if (is.na(time_a) || is.na(time_b)) return(TRUE)
			abs(time_a - time_b) <= (if (char_a %in% point_chars) time_tolerance_point else time_tolerance)
		}

		drop <- integer(0)
		for (k in seq_len(nrow(positions) - 1L)) {
			if (.mark_kind(positions$char[k]) != .mark_kind(positions$char[k + 1L])) next
			between <- seq_len(0)
			if (positions$index[k + 1L] > positions$index[k] + 1L) {
				between <- (positions$index[k] + 1L):(positions$index[k + 1L] - 1L)
			}
			if (length(between) == 0) next
			if (!all(stringr::str_detect(graphemes[between], "^\\s$"))) next
			if (!same_point(positions$char[k], positions$occurrence[k],
			                positions$char[k + 1L], positions$occurrence[k + 1L])) next
			drop <- c(drop, between)
		}
		if (length(drop) > 0) {
			ann$content[i] <- paste(graphemes[-drop], collapse = "")
		}
	}
	ann
}

remap_symbol_occurrence <- function(merge_map, row, char, occurrence) {
	if (is.null(merge_map)) return(occurrence)
	map_row <- merge_map[[row]]
	if (is.null(map_row) || is.null(map_row[[char]])) return(occurrence)
	if (is.na(occurrence) || occurrence > length(map_row[[char]])) return(occurrence)
	map_row[[char]][occurrence]
}

# Guard for the cluster merge (user rule 2026-08-13): two identical main
# symbols may only be folded into one when the non-verbal annotations that
# reference them denote the SAME point in time. Two stills marks that carry
# two different pictures, or two gesture boundaries with a real gap between
# them, keep their own mark. Without matches on either side the purely
# textual rule applies (adjacent identical symbols = same point).

.layer_symbol_time <- function(ann, row, char, occurrence) {
	table_row <- if (!is.null(ann$symbol_times_table)) {
		ann$symbol_times_table[[row]]
	} else {
		NULL
	}
	if (!is.null(table_row)) {
		hit <- table_row[table_row$char == char &
		                 table_row$occurrence == occurrence, , drop = FALSE]
		if (nrow(hit) > 0) return(hit$time[1])
	}
	graphemes <- helper_text_graphemes_split(ann$content[row])
	hits <- which(graphemes == char)
	if (length(hits) < occurrence) return(NA_real_)
	duration <- max(ann$endsec[row] - ann$startsec[row], 0)
	ann$startsec[row] +
		duration * (hits[occurrence] - 1L) / max(length(graphemes) - 1L, 1L)
}

.layer_time_for_main <- function(ann, mm_matches, main_row, char, occurrence) {
	if (is.null(mm_matches) || nrow(mm_matches) == 0) return(NA_real_)
	hit <- mm_matches[mm_matches$main_row == main_row &
	                  mm_matches$char == char &
	                  mm_matches$main_occurrence == occurrence, , drop = FALSE]
	if (nrow(hit) == 0) return(NA_real_)
	.layer_symbol_time(ann, hit$layer_row[1], char, hit$layer_occurrence[1])
}

.symbol_cluster_start <- function(text, char_vector, char, occurrence) {
	graphemes <- helper_text_graphemes_split(text)
	seen <- 0L
	cluster_start <- NA_integer_
	for (g_idx in seq_along(graphemes)) {
		if (!(graphemes[g_idx] %in% char_vector)) {
			if (graphemes[g_idx] == "=") next
			cluster_start <- NA_integer_
			next
		}
		if (is.na(cluster_start)) cluster_start <- g_idx
		if (graphemes[g_idx] == char) {
			seen <- seen + 1L
			if (seen == occurrence) return(cluster_start)
		}
	}
	NA_integer_
}


# ===== CLUSTER CLOSE/OPEN REORDER (user rule 2026-08-17, 207_024 K0) =====
# When closing and opening marks of different gestures meet in ONE marker
# cluster, the CLOSING marks come first (each stretched later to the end
# of its description by the span stretch), the OPENING marks follow - so
# a line break inside the cluster falls between them and every
# description closes on the line it runs on. Marks are only reordered
# when their times lie within the fold tolerance (near-simultaneous).

apply_cluster_close_open_reorder <- function(ann, mm_matches, preliminary,
                                             all_anchor_chars,
                                             time_tolerance = 0.5,
                                             point_chars = character(0),
                                             time_tolerance_point = 0.2) {
	if (nrow(mm_matches) == 0) return(ann)
	for (main_row in unique(mm_matches$main_row)) {
		if (!isTRUE(ann$is_main[main_row])) next
		graphemes <- helper_text_graphemes_split(ann$text[main_row])
		if (length(graphemes) == 0) next
		occ_counter <- list()
		marks <- list()
		cluster_id <- 0L
		in_cluster <- FALSE
		for (g_idx in seq_along(graphemes)) {
			g <- graphemes[g_idx]
			if (g %in% all_anchor_chars) {
				if (!in_cluster) {
					cluster_id <- cluster_id + 1L
					in_cluster <- TRUE
				}
				n <- occ_counter[[g]]
				if (is.null(n)) n <- 0L
				occ_counter[[g]] <- n + 1L
				marks[[length(marks) + 1]] <- list(
					char = g, occurrence = n + 1L, index = g_idx,
					cluster = cluster_id)
			} else if (g == "=") {
				# latch is transparent inside a cluster
			} else {
				in_cluster <- FALSE
			}
		}
		if (length(marks) < 2) next
		clusters <- split(marks, vapply(marks, function(m) m$cluster, integer(1)))
		changed <- FALSE
		for (cl in clusters) {
			if (length(cl) < 2) next
			info <- lapply(cl, function(m) {
				hit <- mm_matches[mm_matches$main_row == main_row & mm_matches$char == m$char &
				                  mm_matches$main_occurrence == m$occurrence, , drop = FALSE]
				if (nrow(hit) == 0) return(NULL)
				layer_row <- hit$layer_row[1]
				lay_g <- helper_text_graphemes_split(ann$content[layer_row])
				at <- .mark_place(lay_g, hit$char[1], hit$layer_occurrence[1])
				if (is.na(at)) return(NULL)
				# Role from the direct neighbours, so marks in the middle
				# of a concatenated layer row are classified as well: a
				# description follows directly = open, text directly in
				# front = close (user mock-up 207_024, 2026-08-17).
				follows <- if (at < length(lay_g)) lay_g[at + 1L] else " "
				precedes <- if (at > 1L) lay_g[at - 1L] else " "
				opens <- !stringr::str_detect(follows, "^[[:space:]]$") &&
					!(follows %in% all_anchor_chars)
				role <- if (opens) "open"
					else if (!stringr::str_detect(precedes, "^[[:space:]]$")) "close"
					else NA_character_
				if (is.na(role)) return(NULL)
				lay_time <- .layer_symbol_time(ann, layer_row, hit$char[1], hit$layer_occurrence[1])
				# estimated end column of the description: the open mark of
				# the SAME layer annotation in the preliminary layout plus
				# the description length
				desc_end <- NA_real_
				before <- .mark_neighbor(lay_g, hit$char[1], hit$layer_occurrence[1], -1L)
				if (identical(role, "close") && before$occurrence >= 1L) {
					open_hit <- mm_matches[mm_matches$layer_row == layer_row &
					                       mm_matches$char == before$char &
					                       mm_matches$layer_occurrence %in% before$occurrence, ,
					                       drop = FALSE]
					if (nrow(open_hit) > 0 && !is.null(preliminary)) {
						cache <- preliminary[[main_row]]
						if (!is.null(cache)) {
							p_hit <- cache$positions[cache$positions$char == open_hit$char[1] &
							                         cache$positions$occurrence == open_hit$main_occurrence[1], , drop = FALSE]
							if (nrow(p_hit) > 0) {
								desc_end <- p_hit$col[1] + (at - before$index)
							}
						}
					}
				}
				c(m, list(role = role, time = lay_time, desc_end = desc_end))
			})
			if (any(vapply(info, is.null, logical(1)))) next
			roles <- vapply(info, function(x) x$role, character(1))
			if (!any(roles == "close") || !any(roles == "open")) next
			times <- vapply(info, function(x) x$time, numeric(1))
			if (any(is.na(times))) next
			tol <- min(vapply(info, function(x) {
				if (x$char %in% point_chars) time_tolerance_point else time_tolerance
			}, numeric(1)))
			if (diff(range(times)) > tol) next
			ends <- vapply(info, function(x) {
				if (is.na(x$desc_end)) Inf else x$desc_end
			}, numeric(1))
			ord <- order(roles != "close", ifelse(roles == "close", ends, times))
			if (identical(ord, seq_along(info))) next
			idx <- vapply(info, function(x) x$index, integer(1))
			graphemes[sort(idx)] <- .marks_kind_order_kept(graphemes[sort(idx)], vapply(info[ord], function(x) x$char, character(1)))
			changed <- TRUE
		}
		if (changed) {
			ann$text[main_row] <- paste(graphemes, collapse = "")
		}
	}
	ann
}

# ===== CLUSTER ORDER (user decisions 2026-12-06, 2026-12-08) =====
# Marks that stand side by side without text between them are printed in
# one order, whatever order they were typed in: the order of the lines of
# their tiers in the block (.block_row_order) - the speaker's own, then the
# other persons, a still mark last - also where a tier's line is not
# printed in this block. The order the caller names only breaks a tie
# (marks without a tier). Since 08.12.2026 this replaces "closing marks
# first". The annotation file keeps its order. An overlap bracket is no
# mark of a layer and ends a cluster. Equal marks cannot change places:
# the n-th one in the text is the n-th one of its matches.

apply_cluster_symbol_order <- function(ann, mm_matches, mm_anchor_chars, symbol_order,
                                       point_chars = character(0),
                                       no_fold = NULL,
                                       layer_order = NULL,
                                       layer_rows = "person") {
	if (is.null(ann$text)) return(ann)
	for (main_row in which(ann$is_main %in% TRUE)) {
		graphemes <- helper_text_graphemes_split(ann$text[main_row])
		is_mark <- graphemes %in% mm_anchor_chars
		if (sum(is_mark) < 2L) next
		speaker <- tolower(sub("#.*$", "", ann$tierName[main_row]))
		unfolded <- if (is.null(no_fold)) NULL else no_fold[no_fold$row == main_row, , drop = FALSE]
		closing_half <- opening_half <- integer(0)
		if (!is.null(unfolded) && nrow(unfolded) > 0) {
			closing_half <- .unfold_half_index(graphemes, unfolded, unfolded$first, main_row, chars = .no_fold_first(unfolded))
			opening_half <- .unfold_half_index(graphemes, unfolded, unfolded$occurrence, main_row)
		}
		# a latch is transparent inside a cluster
		cluster <- cumsum(!is_mark & graphemes != "=")
		reordered <- graphemes
		for (id in unique(cluster[is_mark])) {
			at <- which(is_mark & cluster == id)
			if (length(at) < 2L) next
			rows <- lapply(at, function(index) {
				own <- .main_symbol_rows(mm_matches, main_row, graphemes, index)
				if (length(own) > 0) return(.pass_part_whole_rows(own))
				# a mark without a partner takes the place of the tiers that use
				# it in their text - the align chars of a layer are the same for
				# every person (706_002: "%" of StuF2 sorted as one of TeaF)
				.pass_part_mark_rows(ann, graphemes[index])
			})
			candidates <- unique(unlist(rows))
			place <- match(candidates, .block_row_order(.pass_part_frame(ann), candidates, speaker,
			                                            layer_order, layer_rows))
			key <- vapply(rows, function(r) {
				if (length(r) == 0) return(length(candidates) + 1)
				min(place[match(r, candidates)])
			}, numeric(1))
			picture <- graphemes[at] %in% point_chars
			# An unfolded seam breaks the line between its halves
			# (.apply_unfold_breaks): what ends stays in front of the break,
			# with the closing half, the rest goes behind it (212_001 line 06,
			# 08.12.2026: the closing star of StuM went into the next block).
			side <- rep(1L, length(at))
			if (any(at %in% closing_half) && any(at %in% opening_half)) {
				side <- vapply(at, function(index) {
					if (index %in% closing_half) return(1L)
					if (index %in% opening_half || graphemes[index] %in% point_chars) return(2L)
					if (.main_symbol_closes(ann, mm_matches, main_row,
					                        graphemes, index, mm_anchor_chars)) 1L else 2L
				}, integer(1))
			}
			rank <- match(.mark_kind(graphemes[at]), symbol_order,
			              nomatch = length(symbol_order) + 1L)
			reordered[at] <- .marks_kind_order_kept(graphemes[at], graphemes[at][order(side, picture, key, rank, at)])
		}
		if (!identical(reordered, graphemes)) {
			ann$text[main_row] <- paste(reordered, collapse = "")
		}
	}
	ann
}

# A mark beside a latch sign stands on the side of its role (user rule
# 2026-12-26): what closes stands before "=", what opens behind it; a mark
# that does both stands once, before it. A picture mark and a mark without
# partner keep their typed place. Equal marks never change places, so a
# cluster that holds a mark twice is left as typed.
apply_latch_mark_sides <- function(ann, mm_matches, mm_anchor_chars,
                                   point_chars = character(0)) {
	if (is.null(ann$text)) return(ann)
	for (main_row in which(ann$is_main %in% TRUE)) {
		graphemes <- helper_text_graphemes_split(ann$text[main_row])
		is_mark <- graphemes %in% mm_anchor_chars
		if (!any(is_mark) || !any(graphemes == "=")) next
		cluster <- cumsum(!is_mark & graphemes != "=")
		cluster[!(is_mark | graphemes == "=")] <- NA
		reordered <- graphemes
		for (id in unique(cluster[!is.na(cluster)])) {
			at <- which(cluster %in% id)
			latch <- at[graphemes[at] == "="]
			marks <- at[graphemes[at] != "="]
			if (length(latch) != 1L || length(marks) == 0L || anyDuplicated(.mark_kind(graphemes[marks]))) next
			role <- vapply(marks, function(index) {
				if (graphemes[index] %in% point_chars) return("keep")
				.main_symbol_role(ann, mm_matches, main_row, graphemes, index, mm_anchor_chars)
			}, character(1))
			left <- (marks < latch & role != "open") | (marks > latch & role %in% c("close", "both"))
			# a row begins with its latch sign: the mark there is the lower half of a boundary set twice at the break
			if (at[1L] == 1L) left <- marks < latch & role %in% c("keep", "none")
			reordered[at] <- c(graphemes[marks[left]], "=", graphemes[marks[!left]])
		}
		if (!identical(reordered, graphemes)) ann$text[main_row] <- paste(reordered, collapse = "")
	}
	ann
}

# "close", "open", "both" or "none" (no partner), from the layer marks matched to this printed mark
.main_symbol_role <- function(ann, mm_matches, main_row, graphemes, at, anchor_chars = character(0)) {
	g <- graphemes[at]
	rendered_occurrence <- sum(graphemes[seq_len(at)] == g)
	candidates <- mm_matches[mm_matches$main_row == main_row & mm_matches$char == g, , drop = FALSE]
	# a folded mark is the close of one action and the open of the next
	if (paste(main_row, g, rendered_occurrence) %in% .MARK$folded) return("both")
	opens <- FALSE
	closes <- FALSE
	for (k in seq_len(nrow(candidates))) {
		mapped <- candidates$main_occurrence[k]
		if (is.na(mapped) || mapped != rendered_occurrence) next
		if (.layer_symbol_opens(ann, candidates$layer_row[k], g, candidates$layer_occurrence[k], anchor_chars)) opens <- TRUE else closes <- TRUE
		# a mark inside a joined layer row ends the description before it as well
		if (.layer_symbol_inner(ann, candidates$layer_row[k], g, candidates$layer_occurrence[k], anchor_chars)) closes <- TRUE
	}
	if (opens && closes) "both" else if (opens) "open" else if (closes) "close" else "none"
}

# A printed mark that stands for two typed ones: the end of one action and the start of the next.
.main_symbol_folded <- function(main_row, graphemes, at) {
	paste(main_row, graphemes[at], .mark_number_at(graphemes, at)) %in% .MARK$folded
}

# The layer rows a mark of a verbal row stands for: the matches whose
# occurrence, folded as in the printed text, is this mark.
.main_symbol_rows <- function(mm_matches, main_row, graphemes, at) {
	g <- graphemes[at]
	rendered_occurrence <- sum(graphemes[seq_len(at)] == g)
	candidates <- mm_matches[mm_matches$main_row == main_row &
	                         mm_matches$char == g, , drop = FALSE]
	if (nrow(candidates) == 0) return(integer(0))
	unique(candidates$layer_row[!is.na(candidates$main_occurrence) & candidates$main_occurrence == rendered_occurrence])
}

# The order of the lines of one block (P19, user decision 08.12.2026): the
# block speaker's own rows first, pictures last; "person" = every other
# person keeps its place of the file, within a person the layer order;
# "start" = the layer order, then the earlier row (before 08.12.2026 the
# only order). Rows and marks of a block take their place only from here.
.block_row_order <- function(frame, rows, speaker, layer_order = NULL,
                             layer_rows = "person") {
	if (length(rows) < 2) return(rows)
	actor <- tolower(sub("#.*$", "", frame$tierName[rows]))
	layer <- sub("^[^#]*#?", "", frame$tierName[rows])
	layer_rank <- if (is.null(layer_order)) rep(0L, length(layer)) else
		.layer_order_rank(layer, layer_order)
	is_picture <- vapply(rows, function(r) identical(frame$align_mode[r], "point"), logical(1))
	other <- actor != speaker
	if (identical(layer_rows, "start") || is.null(frame$person_rank)) {
		return(rows[order(is_picture, other, layer_rank, rows)])
	}
	rows[order(is_picture, other, frame$person_rank[rows], layer_rank, rows)]
}

# The order of marks that stand side by side, as single characters. NULL
# when the caller names none: the marks then keep the order of the file.
.layout_symbol_order <- function(symbolOrder) {
	if (is.null(symbolOrder)) return(NULL)
	if (!is.character(symbolOrder)) {
		stop("Parameter 'symbolOrder' needs to be a vector of character strings.")
	}
	chars <- unlist(lapply(symbolOrder[!is.na(symbolOrder)],
	                       helper_text_graphemes_split))
	chars <- unique(chars[!stringr::str_detect(chars, "^\\s*$")])
	if (length(chars) == 0) return(NULL)
	chars
}

# ===== MULTIMODAL SPAN STRETCH (main widening) =====
# When the layer stretch between two consecutive symbols is LONGER than the
# corresponding span in the main text, the MAIN is widened: spaces are
# inserted before the symbol cluster containing the closing symbol.
# (User decision 2026-08-10, from the 208_001 review.)

# Rows collected as lists of single values become one data frame (a data.frame() per row and one rbind() of them
# took a third of the span step, 28.12.2026); the columns come out as rbind() would give them.
.rows_as_frame <- function(rows) {
	columns <- names(rows[[1L]])
	out <- lapply(columns, function(name) unlist(lapply(rows, function(row) row[[name]])))
	names(out) <- columns
	as.data.frame(out, stringsAsFactors = FALSE)
}
# The span step on a table it worked before in the same call gives what it gave (205_005 mondada: 211 calls, 90
# different ones, 28.12.2026). Besides its arguments it reads the early breaks that are switched off and the
# kinds of the marks; the early breaks it notes are noted again.
apply_mm_span_stretch <- function(ann, mm_matches, all_anchor_chars,
                                  preliminary = NULL,
                                  text_body_width = Inf, early_off = NULL) {
	memo <- .PASS$memo
	if (is.null(memo)) return(.apply_mm_span_stretch_work(ann, mm_matches, all_anchor_chars, preliminary, text_body_width, early_off = early_off))
	key <- paste0("stretch", digest::digest(list(ann, mm_matches, all_anchor_chars, preliminary, text_body_width,
		early_off, .PASS$pairs, .MARK$kind, .MARK$folded, .MARK$edge_blanks), algo = "md5"))
	kept <- memo[[key]]
	if (!is.null(kept)) {
		for (note in kept$notes) .search_early_break_note(note$main_row, note$chars)
		.MARK$edge_blanks <- kept$edge_blanks
		return(kept$value)
	}
	.PASS$notes <- list()
	on.exit(.PASS$notes <- NULL, add = TRUE)
	value <- .apply_mm_span_stretch_work(ann, mm_matches, all_anchor_chars, preliminary, text_body_width, early_off = early_off)
	assign(key, list(value = value, notes = .PASS$notes, edge_blanks = .MARK$edge_blanks), envir = memo)
	value
}

# The blanks between a word and the closing mark of span `sp` that nothing needs any more: the word begins its printed
# line, the description fits on the line of its opening mark, and no other description ends in the same group of
# marks. Indices into the text of the row; blanks that were typed stay.
.stale_mark_room <- function(ann, spans, sp, main_row, preliminary, positions, index, mark_chars, width) {
	cache <- if (is.null(preliminary)) NULL else preliminary[[main_row]]
	if (is.null(cache) || is.na(spans$description[sp])) return(integer(0))
	at_a <- .frame_rows(cache$positions, cache$positions$char == spans$char_a[sp] & cache$positions$occurrence == spans$occurrence_a[sp])
	at_b <- .frame_rows(cache$positions, cache$positions$char == spans$char_b[sp] & cache$positions$occurrence == spans$occurrence_b[sp])
	if (length(at_a[[1L]]) == 0L || length(at_b[[1L]]) == 0L || at_b$line[1] <= at_a$line[1]) return(integer(0))
	if (nchar(stringr::str_squish(spans$description[sp])) + 2L > width - at_a$col[1]) return(integer(0))
	head <- stringr::str_sub(cache$lines[at_b$line[1]], nchar(ann$prefix_cont[main_row]) + 1L, at_b$col[1] - 1L)
	head <- helper_text_graphemes_split(head)
	word <- stringr::str_trim(paste(head[!(head %in% mark_chars)], collapse = ""))
	if (!nzchar(word) || stringr::str_detect(word, " ") || !stringr::str_detect(word, "\\p{L}")) return(integer(0))
	graphemes <- helper_text_graphemes_split(ann$text[main_row])
	first <- index
	while (first > 1L && graphemes[first - 1L] %in% mark_chars) first <- first - 1L
	last <- index
	while (last < length(graphemes) && graphemes[last + 1L] %in% mark_chars) last <- last + 1L
	blanks <- 0L
	while (first - blanks > 1L && graphemes[first - blanks - 1L] == " ") blanks <- blanks + 1L
	if (blanks == 0L || first - blanks <= 1L || !.grapheme_in_word(graphemes, first - blanks - 1L)) return(integer(0))
	others <- which(spans$main_row == main_row & seq_len(nrow(spans)) != sp)
	for (q in others) {
		at <- positions$index[positions$char == spans$char_b[q] & positions$occurrence == spans$occurrence_b[q]]
		if (length(at) > 0L && at[1] >= first && at[1] <= last) return(integer(0))
	}
	typed <- helper_text_graphemes_split(ann$content[main_row])
	typed_at <- which(typed == spans$char_b[sp])
	if (length(typed_at) < spans$occurrence_b[sp] || sum(graphemes == spans$char_b[sp]) != length(typed_at)) return(integer(0))
	typed_first <- typed_at[spans$occurrence_b[sp]]
	while (typed_first > 1L && typed[typed_first - 1L] %in% mark_chars) typed_first <- typed_first - 1L
	typed_blanks <- 0L
	while (typed_first - typed_blanks > 1L && typed[typed_first - typed_blanks - 1L] == " ") typed_blanks <- typed_blanks + 1L
	if (blanks <= typed_blanks) return(integer(0))
	seq.int(first - (blanks - typed_blanks), first - 1L)
}

# No break set for a description falls inside an overlap bracket: the line below then began with the closing
# bracket (206_003 '[es' / 'M]U:', user rule: no line begins with a closing bracket by the print). The text of
# the row without the breaks this step set between '[' and the end of the word that holds its ']'; breaks that
# stood there before the step (typed ones) stay.
.breaks_out_of_brackets <- function(text, text_before) {
	inside_of <- function(graphemes) {
		depth <- cumsum(graphemes == "[") - cumsum(graphemes == "]")
		open <- depth > 0L
		# the rest of the word behind the closing bracket belongs to it
		for (k in which(graphemes == "]")) {
			end <- k
			while (end < length(graphemes) && !(graphemes[end + 1L] %in% c(" ", HARD_BREAK_CHAR))) end <- end + 1L
			open[k:end] <- TRUE
		}
		open
	}
	now <- helper_text_graphemes_split(text)
	breaks <- which(now == HARD_BREAK_CHAR & inside_of(now) & seq_along(now) < max(c(0L, which(now == "]"))))
	if (length(breaks) == 0L) return(text)
	before <- helper_text_graphemes_split(text_before)
	if (any(before == HARD_BREAK_CHAR & inside_of(before))) return(text)
	paste(now[-breaks], collapse = "")
}

# Room set in front of a mark moves an overlap bracket behind it to the right, and the talk of the other speaker
# begins under that bracket: pushed too far, its bracket with the word that holds the closing bracket no longer
# fits on the line and the next line begins with the closing bracket (206_003 '[es' / 'M]U:'). TRUE where the
# room this step gave the row does that to a bracket that fits today.
.widening_tears_bracket <- function(ann, pairs, main_row, cache, text_before, width) {
	if (is.null(pairs) || nrow(pairs) == 0L || is.null(cache) || !is.finite(width)) return(FALSE)
	mine <- pairs[pairs$i_row == main_row, , drop = FALSE]
	if (nrow(mine) == 0L) return(FALSE)
	# only where the row is one printed line: there the place in the text is the column
	if (length(cache$lines) != 1L) return(FALSE)
	positions <- cache$positions
	before <- helper_text_graphemes_split(text_before)
	now <- helper_text_graphemes_split(ann$text[main_row])
	for (k in seq_len(nrow(mine))) {
		at_before <- which(before == "[")[mine$i_occurrence[k]]
		at_now <- which(now == "[")[mine$i_occurrence[k]]
		if (is.na(at_before) || is.na(at_now) || at_now <= at_before) next
		if (sum(before[seq_len(at_before)] == HARD_BREAK_CHAR) != sum(now[seq_len(at_now)] == HARD_BREAK_CHAR)) next
		here <- which(positions$char == "[" & positions$occurrence == mine$i_occurrence[k])
		if (length(here) != 1L) next
		above <- now[at_now:length(now)]
		upper_width <- which(above == "]")[1]
		below <- helper_text_graphemes_split(ann$text[mine$j_row[k]])
		from <- which(below == "[")[mine$j_occurrence[k]]
		if (is.na(from)) next
		to <- which(below == "]" & seq_along(below) > from)
		if (length(to) == 0L) next
		end <- to[1]
		while (end < length(below) && !(below[end + 1L] %in% c(" ", HARD_BREAK_CHAR))) end <- end + 1L
		# the two brackets are set to one width; behind the closing bracket stands the rest of its word
		inside <- max(sum(below[from:to[1]] != HARD_BREAK_CHAR), if (is.na(upper_width)) 0L else upper_width) + (end - to[1])
		col <- positions$col[here]
		# the line breaks in front of the word that holds the opening bracket and keeps the bracket whole: a bracket that
		# leaves the line this way begins the next line, and nothing is torn
		head <- at_now
		while (head > 1L && !(now[head - 1L] %in% c(" ", HARD_BREAK_CHAR))) head <- head - 1L
		tail <- if (is.na(upper_width)) at_now else at_now + upper_width - 1L
		while (tail < length(now) && !(now[tail + 1L] %in% c(" ", HARD_BREAK_CHAR))) tail <- tail + 1L
		if (col + (at_now - at_before) + (tail - at_now) > width) next
		if (col + inside - 1L <= width && col + (at_now - at_before) + inside - 1L > width) return(TRUE)
	}
	FALSE
}

.apply_mm_span_stretch_work <- function(ann, mm_matches, all_anchor_chars,
                                  preliminary = NULL,
                                  text_body_width = Inf, early_off = NULL) {
	ann <- .edge_blanks_take(ann, all_anchor_chars)
	lead_first <- if (is.null(ann$lead_first)) rep(FALSE, nrow(ann)) else ann$lead_first
	first_main <- .pass_part_first_main(ann)
	if (nrow(mm_matches) == 0) return(ann)
	# Widening only helps when both symbols end up on the SAME rendered
	# line - across a line break the layer text has the full width anyway
	# and the inserted spaces would only tear the verbal line apart
	# (user rule 2026-08-14, measured in pass 1).
	# How many columns the layer really has between two symbols. On one
	# line that is simply the distance; across a line break it is the rest
	# of the first line PLUS the start of the next one up to the symbol -
	# so a description running over the break gets room as well
	# (user rule 2026-08-14).
	available_columns <- function(main_row, char_a, occurrence_a,
	                              char_b, occurrence_b, fallback,
	                              prefix_width) {
		if (is.null(preliminary) || !is.finite(text_body_width)) return(fallback)
		cache <- preliminary[[main_row]]
		if (is.null(cache) || nrow(cache$positions) == 0) return(fallback)
		positions <- cache$positions
		hit_a <- .frame_rows(positions, positions$char == char_a &
		                   positions$occurrence == occurrence_a)
		hit_b <- .frame_rows(positions, positions$char == char_b &
		                   positions$occurrence == occurrence_b)
		if (length(hit_a[[1L]]) == 0 || length(hit_b[[1L]]) == 0) return(fallback)
		if (hit_a$line[1] == hit_b$line[1]) {
			available <- hit_b$col[1] - hit_a$col[1]
			attr(available, "same_line") <- TRUE
			attr(available, "close_col") <- hit_b$col[1]
			return(available)
		}
		if (hit_b$line[1] < hit_a$line[1]) return(Inf)
		rest_of_first <- text_body_width - hit_a$col[1]
		start_of_last <- hit_b$col[1] - prefix_width - 1L
		# full lines in between carry the description as well
		full_lines <- max(0L, hit_b$line[1] - hit_a$line[1] - 1L) *
			max(0L, text_body_width - prefix_width)
		rest_of_first + full_lines + start_of_last
	}
	# ---- phase 1: collect every layer span requirement ----
	# Several layer rows may anchor into the SAME pair of main symbols; the
	# span has to hold the WIDEST description, and the shrink pass must not
	# go below that either (user comment K11, 2026-08-15).
	# (collected once per call for the same layer rows and pairs: the verbal rows it does not read change from step to step)
	collect_spans <- function() {
		span_list <- list()
		for (i in seq_len(nrow(ann))) {
			chars <- ann$align_chars[i]
			if (is.na(chars) || nchar(chars) == 0 || is.na(ann$align_mode[i])) next
			char_vector <- strsplit(chars, "")[[1]]
			layer_positions <- symbol_positions_in_text(ann$text[i], char_vector)
			if (nrow(layer_positions) < 1) next
			my_matches <- mm_matches[mm_matches$layer_row == i, , drop = FALSE]
			if (nrow(my_matches) == 0) next

			my_char <- my_matches$char
			my_occurrence <- my_matches$layer_occurrence
			my_plain <- !anyNA(my_char) && !anyNA(my_occurrence)
			match_of <- function(k) {
				if (my_plain) return(my_matches[my_char == layer_positions$char[k] & my_occurrence == layer_positions$occurrence[k], , drop = FALSE])
				hits <- my_matches[my_matches$char == layer_positions$char[k], , drop = FALSE]
				if (nrow(hits) == 0) return(hits)
				hits[hits$layer_occurrence == layer_positions$occurrence[k], , drop = FALSE]
			}

			# The row that leads the transcript needs the columns in front of
			# its first mark: `needed` is the column that mark has when the
			# description starts at the left edge of the text (decision E6).
			if (isTRUE(lead_first[i]) && layer_positions$index[1] > 1L) {
				match_b <- match_of(1L)
				if (nrow(match_b) > 0 && isTRUE(match_b$main_row[1] == first_main)) {
					occurrence_b <- match_b$main_occurrence[1]
					span_list[[length(span_list) + 1]] <- list(
						main_row = match_b$main_row[1],
						char_a = match_b$char[1], occurrence_a = occurrence_b,
						char_b = match_b$char[1], occurrence_b = occurrence_b,
						needed = nchar(ann$prefix_cont[i]) + layer_positions$index[1],
						char_set = chars, cross = FALSE, lead = TRUE,
						open_row = NA_integer_,
						open_char = NA_character_,
						open_occurrence = NA_integer_,
						description = NA_character_, layer_prefix = NA_integer_)
				}
			}
			if (nrow(layer_positions) < 2) next
			for (k in seq_len(nrow(layer_positions) - 1L)) {
				match_a <- match_of(k)
				match_b <- match_of(k + 1L)
				if (nrow(match_a) == 0 || nrow(match_b) == 0) next
				if (match_a$main_row[1] != match_b$main_row[1]) {
					# Marks in DIFFERENT main rows (the GAT standard case):
					# the closing row is widened so the description does not
					# shrivel to a crumb before its symbol - the symbol moves
					# right through spaces in the verbal line (user comment
					# K4, decision 2026-08-17). The opening side is recorded
					# too: phase 2 subtracts the room the description already
					# has from the opening symbol to the transcript width, so
					# only the genuine REST widens the closing row (user
					# reports 2026-08-24).
					occurrence_b <- match_b$main_occurrence[1]
					occurrence_a_open <- match_a$main_occurrence[1]
					span_list[[length(span_list) + 1]] <- list(
						main_row = match_b$main_row[1],
						char_a = match_b$char[1], occurrence_a = occurrence_b,
						char_b = match_b$char[1], occurrence_b = occurrence_b,
						needed = layer_positions$index[k + 1L] -
							layer_positions$index[k],
						char_set = chars, cross = TRUE, lead = FALSE,
						open_row = match_a$main_row[1],
						open_char = match_a$char[1],
						open_occurrence = occurrence_a_open,
						description = paste(helper_text_graphemes_split(ann$text[i])[seq.int(
							layer_positions$index[k] + 1L,
							length.out = layer_positions$index[k + 1L] -
								layer_positions$index[k] - 1L)], collapse = ""),
						layer_prefix = NA_integer_)
					next
				}
				main_row <- match_a$main_row[1]
				occurrence_a <- match_a$main_occurrence[1]
				occurrence_b <- match_b$main_occurrence[1]
				span_list[[length(span_list) + 1]] <- list(
					main_row = main_row,
					char_a = match_a$char[1], occurrence_a = occurrence_a,
					char_b = match_b$char[1], occurrence_b = occurrence_b,
					needed = layer_positions$index[k + 1L] - layer_positions$index[k],
					char_set = chars, cross = FALSE, lead = FALSE,
					open_row = NA_integer_,
					open_char = NA_character_,
					open_occurrence = NA_integer_,
					description = if (identical(ann$align_mode[i], "point")) NA_character_ else
						paste(helper_text_graphemes_split(ann$text[i])[seq.int(
							layer_positions$index[k] + 1L,
							length.out = layer_positions$index[k + 1L] -
								layer_positions$index[k] - 1L)], collapse = ""),
					layer_prefix = nchar(ann$prefix_cont[i]))
			}
		}
		if (length(span_list) == 0) return(NULL)
		.rows_as_frame(span_list)
	}
	span_rows <- intersect(which(!is.na(ann$align_chars) & !is.na(ann$align_mode)), mm_matches$layer_row)
	spans <- .pass_memo_digest("spans", list(span_rows, ann$text[span_rows], ann$align_chars[span_rows], ann$align_mode[span_rows],
		ann$prefix_cont[span_rows], lead_first[span_rows], first_main, mm_matches), collect_spans)
	if (is.null(spans)) return(ann)
	# Cross-row spans aggregate per ROW: one widening moves the whole
	# closing cluster, several would tear it apart and overflow the line.
	# the keys are sorted and the spans worked in that order: kind and number of the kind, not the place
	span_key <- ifelse(spans$cross,
	                   paste("cross", spans$main_row),
	                   paste(ifelse(spans$lead, "lead", ""),
	                         spans$main_row, .mark_kind(spans$char_a),
	                         .mark_typed_numbers(ann$text, spans$main_row, spans$char_a, spans$occurrence_a),
	                         .mark_kind(spans$char_b),
	                         .mark_typed_numbers(ann$text, spans$main_row, spans$char_b, spans$occurrence_b)))
	# Columns the mark of a leading row stands right of the place it needs
	# (NA: not on the first printed line, or not measured).
	lead_surplus <- function(o) {
		if (is.null(preliminary)) return(NA_integer_)
		cache <- preliminary[[spans$main_row[o]]]
		if (is.null(cache) || nrow(cache$positions) == 0) return(NA_integer_)
		hit <- cache$positions[cache$positions$char == spans$char_b[o] &
		                       cache$positions$occurrence == spans$occurrence_b[o], ,
		                       drop = FALSE]
		if (nrow(hit) == 0 || hit$line[1] != 1L) return(NA_integer_)
		as.integer(hit$col[1] - spans$needed[o])
	}
	keep_max <- vapply(split(seq_len(nrow(spans)), span_key), function(rows) {
		rows[which.max(spans$needed[rows])]
	}, integer(1))
	spans <- spans[keep_max, , drop = FALSE]

	# a description that prints as a rectangle keeps its form
	as_rectangle <- function(main_row, mark) {
		rows <- unique(mm_matches$layer_row[mm_matches$main_row == main_row & mm_matches$char == mark])
		if (length(rows) == 0L) return(FALSE)
		signs <- if (is.null(ann$rect_sign_lines)) rep(NA_integer_, length(rows)) else ann$rect_sign_lines[rows]
		automatic <- as.integer(getOption("act.layout.rectangle.max.lines", 1L)) >= 2L
		any(ifelse(is.na(signs), automatic, signs >= 2L))
	}
	# ---- phase 2: widen or shrink each span on the main row ----
	text_before <- ann$text
	for (sp in seq_len(nrow(spans))) {
		main_row <- spans$main_row[sp]
		# A row that never wraps (a GAT line of pauses) is widened like any
		# other, so its marks stand above their counterparts (user
		# 2026-12-15) - but only inside the width, see the end of the loop
		if (!isTRUE(ann$wrap[main_row]) && !is.finite(text_body_width)) next
		char_vector <- strsplit(spans$char_set[sp], "")[[1]]
		if (isTRUE(spans$lead[sp])) {
			# Only while the mark stays on the first printed line: pushed
			# over the edge it would wrap away and the description had
			# nothing to reach (it then breaks under the first line).
			surplus <- lead_surplus(sp)
			if (is.na(surplus) || surplus >= 0L || !is.finite(text_body_width)) next
			if (spans$needed[sp] > text_body_width) next
			positions_b <- symbol_positions_in_text(ann$text[main_row], char_vector)
			b <- .frame_rows(positions_b, positions_b$char == spans$char_b[sp] &
			                 positions_b$occurrence == spans$occurrence_b[sp])
			if (length(b[[1L]]) == 0) next
			widened <- .main_text_widened(ann, mm_matches, main_row,
			                              b$index[1], -surplus, all_anchor_chars)
			if (!is.null(widened)) ann$text[main_row] <- widened
			next
		}
		if (isTRUE(spans$cross[sp])) {
			# widen the CLOSING row: push the symbol right so the final
			# description line gets room. Only for rows that render to a
			# single line (the index-to-column mapping is exact there).
			if (is.null(preliminary) || !is.finite(text_body_width)) next
			cache <- preliminary[[main_row]]
			if (is.null(cache) || length(cache$lines) != 1L) next
			positions_b <- symbol_positions_in_text(ann$text[main_row],
			                                        char_vector)
			b <- .frame_rows(positions_b, positions_b$char == spans$char_b[sp] &
			                 positions_b$occurrence == spans$occurrence_b[sp])
			if (length(b[[1L]]) == 0) next
			prefix_b <- nchar(ann$prefix_cont[main_row])
			# The description already runs from its opening symbol to the
			# transcript width in the opening block - only the rest that
			# does not fit there may push the closing symbol right (user
			# reports 2026-08-24, revising the blanket K4 widening).
			needed_rest <- spans$needed[sp]
			open_row <- spans$open_row[sp]
			if (!is.na(open_row) && !is.null(preliminary[[open_row]])) {
				positions_a <- preliminary[[open_row]]$positions
				hit_open <- positions_a[positions_a$char == spans$open_char[sp] &
				                        positions_a$occurrence ==
				                        	spans$open_occurrence[sp], ,
				                        drop = FALSE]
				if (nrow(hit_open) > 0) {
					room_opening <- text_body_width - hit_open$col[1]
					needed_rest <- max(0L, needed_rest - room_opening)
					# The opening row breaks between words and keeps two columns
					# for its arrow: with the rest counted in characters the
					# closing mark came to stand inside the rest, which then took
					# a row of its own (205_005 GAT line 58, user 2026-12-15).
					pieces <- if (is.na(spans$description[sp])) character(0) else
						.plain_part_chunks(stringr::str_squish(spans$description[sp]),
						                   room_opening - 2L)
					# not for a mark that begins its row: the rest stays in the block
					# where it begins and the verbal line keeps its column (rule A)
					ahead <- helper_text_graphemes_split(ann$text[main_row])[seq_len(b$index[1] - 1L)]
					if (length(pieces) == 2L && !all(ahead %in% c(all_anchor_chars, " "))) {
						needed_rest <- max(needed_rest, nchar(pieces[2]) + 1L)
					}
				}
			}
			target_index <- min(needed_rest,
			                    text_body_width - prefix_b - 1L)
			# the row may stand indented under an overlap: the mark is then further right than its place in the
			# text, and blanks counted from the text tore the word over the line (203_023 "MAR_________" / "&ca.")
			indent_b <- 0L
			hit_b <- .frame_rows(cache$positions, cache$positions$char == spans$char_b[sp] & cache$positions$occurrence == spans$occurrence_b[sp])
			if (length(hit_b[[1L]]) > 0) indent_b <- max(0L, hit_b$col[1] - prefix_b - b$index[1])
			insert_n <- target_index - (b$index[1] + indent_b)
			# Room in front of the first word of the row (the mark hangs on that word) is given back too when the opening
			# line has changed since and the whole description stands on it: the step below finds blanks in front of the
			# mark only, and a row with descriptions of its own never gave any back (five blanks stayed in front of
			# "y\u2020\u2606  sePAro.", 706_002). What another description that ends on the same word still needs stays.
			if (insert_n < 0 && needed_rest == 0L && !any(spans$main_row == main_row & spans$lead %in% TRUE)) {
				graphemes <- helper_text_graphemes_split(ann$text[main_row])
				front <- 0L
				while (front < length(graphemes) && graphemes[front + 1L] == " ") front <- front + 1L
				typed_front <- nchar(stringr::str_extract(ann$content[main_row], "^ *"))
				word <- if (b$index[1] > front + 1L) graphemes[seq.int(front + 1L, b$index[1] - 1L)] else character(0)
				if (front > typed_front && length(word) > 0L && !any(word %in% c(" ", HARD_BREAK_CHAR)) && !all(word %in% all_anchor_chars)) {
					keep_n <- 0L
					for (q in which(spans$main_row == main_row & spans$cross %in% TRUE & seq_len(nrow(spans)) != sp)) {
						at <- .frame_rows(positions_b, positions_b$char == spans$char_b[q] & positions_b$occurrence == spans$occurrence_b[q])
						if (length(at[[1L]]) == 0L || any(graphemes[seq.int(front + 1L, at$index[1])] %in% c(" ", HARD_BREAK_CHAR))) next
						rest <- spans$needed[q]
						from <- spans$open_row[q]
						if (!is.na(from) && !is.null(preliminary[[from]])) {
							opened <- preliminary[[from]]$positions
							opened <- opened[opened$char == spans$open_char[q] & opened$occurrence == spans$open_occurrence[q], , drop = FALSE]
							if (nrow(opened) > 0L) rest <- max(0L, rest - (text_body_width - opened$col[1]))
						}
						keep_n <- max(keep_n, min(rest, text_body_width - prefix_b - 1L) - (at$index[1] - front + indent_b))
					}
					drop_n <- front - typed_front - keep_n
					if (drop_n > 0L) ann$text[main_row] <- paste(graphemes[-seq_len(drop_n)], collapse = "")
					next
				}
			}
			# Room given on an earlier layout is taken back when the opening line has changed since and the whole
			# description now stands on it (a break set behind this step: nine blanks stayed in front of "+" in the
			# pause line, 402_009). Only where no other description of this row could have asked for it. A rest that
			# still comes down keeps its room: counted in characters it is shorter than its words need.
			if (insert_n < 0 && needed_rest == 0L &&
			    !any(spans$main_row == main_row & seq_len(nrow(spans)) != sp & !(spans$cross %in% TRUE))) {
				graphemes <- helper_text_graphemes_split(ann$text[main_row])
				first <- b$index[1]
				while (first > 1L && graphemes[first - 1L] %in% all_anchor_chars) first <- first - 1L
				blanks <- 0L
				while (first - blanks > 1L && graphemes[first - blanks - 1L] == " ") blanks <- blanks + 1L
				typed <- helper_text_graphemes_split(ann$content[main_row])
				typed_at <- which(typed == spans$char_b[sp])
				typed_blanks <- NA_integer_
				if (length(typed_at) >= spans$occurrence_b[sp] && sum(graphemes == spans$char_b[sp]) == length(typed_at)) {
					typed_first <- typed_at[spans$occurrence_b[sp]]
					while (typed_first > 1L && typed[typed_first - 1L] %in% all_anchor_chars) typed_first <- typed_first - 1L
					typed_blanks <- 0L
					while (typed_first - typed_blanks > 1L && typed[typed_first - typed_blanks - 1L] == " ") typed_blanks <- typed_blanks + 1L
				}
				drop_n <- if (is.na(typed_blanks)) 0L else min(blanks - typed_blanks, -insert_n)
				if (drop_n > 0L && first - blanks > 1L) {
					ann$text[main_row] <- paste(graphemes[-seq(first - drop_n, first - 1L)], collapse = "")
				}
				next
			}
			if (insert_n <= 0) next
			graphemes <- helper_text_graphemes_split(ann$text[main_row])
			insert_at <- b$index[1] - 1L
			while (insert_at > 0L &&
			       graphemes[insert_at] %in% all_anchor_chars) {
				insert_at <- insert_at - 1L
			}
			# Never tear a word apart with blanks ("CLA   &|ro."): the
			# insertion moves in front of the word when a space is
			# available there; otherwise the gap is written with
			# underscores so the word stays readable (user rule
			# 2026-08-17, same behaviour as the same-line branch).
			insert_char <- " "
			row_front <- FALSE
			cluster_end <- b$index[1]
			while (cluster_end < length(graphemes) &&
			       graphemes[cluster_end + 1L] %in% all_anchor_chars) {
				cluster_end <- cluster_end + 1L
			}
			if (.gap_in_word(graphemes, insert_at, cluster_end, all_anchor_chars)) {
				earlier_anchor <- which(
					graphemes[seq_len(insert_at)] %in% all_anchor_chars)
				lower_bound <- if (length(earlier_anchor) > 0) {
					max(earlier_anchor)
				} else {
					0L
				}
				space_positions <- .word_bounds(graphemes)
				candidates <- space_positions[space_positions > lower_bound &
				                              space_positions <= insert_at]
				if (length(candidates) > 0) {
					insert_at <- max(candidates)
				} else {
					if (lower_bound == 0L && !any(stringr::str_detect(graphemes[seq_len(insert_at)], "^\\s$"))) insert_at <- 0L else insert_char <- "_"
				}
			} else if (insert_at >= 1L && !(graphemes[insert_at] %in% c(" ", HARD_BREAK_CHAR, all_anchor_chars))) {
				# the mark hangs on its word: the room goes in front of that word (3.8)
				blank <- which(graphemes == " ")
				earlier_anchor <- which(graphemes[seq_len(insert_at)] %in% all_anchor_chars)
				blank <- blank[blank <= insert_at & blank > (if (length(earlier_anchor) > 0L) max(earlier_anchor) else 0L)]
				# the first word of the row: the room stands in front of the row ('uno| dos tres' under '>> walks to the door|')
				if (length(blank) > 0L) {
					insert_at <- max(blank)
				} else if (length(earlier_anchor) == 0L && .grapheme_in_word(graphemes, insert_at)) {
					insert_at <- 0L
					row_front <- TRUE
				}
			}
			if ((identical(insert_char, "_") || (insert_at == 0L && !row_front)) && insert_n > 12L) next
			graphemes <- append(graphemes, rep(insert_char, insert_n),
			                    after = insert_at)
			ann$text[main_row] <- paste(graphemes, collapse = "")
			next
		}
		main_positions <- symbol_positions_in_text(ann$text[main_row], char_vector)
		a <- .frame_rows(main_positions, main_positions$char == spans$char_a[sp] &
		                    main_positions$occurrence == spans$occurrence_a[sp])
		b <- .frame_rows(main_positions, main_positions$char == spans$char_b[sp] &
		                    main_positions$occurrence == spans$occurrence_b[sp])
		if (length(a[[1L]]) == 0 || length(b[[1L]]) == 0) next
		if (b$index[1] <= a$index[1]) next
		needed    <- spans$needed[sp]
		available <- available_columns(main_row, spans$char_a[sp],
		                               spans$occurrence_a[sp],
		                               spans$char_b[sp], spans$occurrence_b[sp],
		                               fallback = b$index[1] - a$index[1],
		                               prefix_width = nchar(ann$prefix_cont[main_row]))
		# the room is measured on the layout before this pass: what another span of the pass has already
		# inserted between the two marks counts, or two spans that share a gap both widen it (208_037 "+&")
		if (isTRUE(attr(available, "same_line"))) {
			positions_0 <- symbol_positions_in_text(text_before[main_row], char_vector)
			a0 <- positions_0$index[positions_0$char == spans$char_a[sp] & positions_0$occurrence == spans$occurrence_a[sp]][1]
			b0 <- positions_0$index[positions_0$char == spans$char_b[sp] & positions_0$occurrence == spans$occurrence_b[sp]][1]
			if (!is.na(a0) && !is.na(b0)) {
				grown <- (b$index[1] - a$index[1]) - (b0 - a0)
				if (grown > 0L) {
					close_before <- attr(available, "close_col")
					available <- available + grown
					if (!is.null(close_before)) attr(available, "close_col") <- close_before + grown
					# served by what the other span inserted: nothing to widen and nothing to give back
					if (needed <= available) next
				}
			}
		}
		if (needed < available && isTRUE(attr(available, "same_line"))) {
			# Overshoot: an earlier cross-line estimate widened the main
			# further than the widest description needs. Give the surplus
			# back by shrinking multi-space runs between the two symbols -
			# never below a single space, so natural word gaps survive
			# (user comment K11, 2026-08-15).
			surplus <- available - needed
			graphemes <- helper_text_graphemes_split(ann$text[main_row])
			span_idx <- seq(a$index[1] + 1L, b$index[1] - 1L)
			is_fill <- graphemes %in% c(" ", "_")
			# a typed '_' between marks is room the transcriber set, not fill of a widening ('sin|%&_|%&ms', 208_001)
			for (u in which(graphemes == "_")) {
				left <- u - 1L; while (left >= 1L && graphemes[left] == "_") left <- left - 1L
				right <- u + 1L; while (right <= length(graphemes) && graphemes[right] == "_") right <- right + 1L
				in_word <- left >= 1L && right <= length(graphemes) && stringr::str_detect(graphemes[left], "\\p{L}") &&
					stringr::str_detect(graphemes[right], "\\p{L}")
				if (!in_word) is_fill[u] <- FALSE
			}
			# the blanks that made a pair of overlap brackets equally wide are not fill of a span
			bracket_no <- cumsum(graphemes == "[")
			in_bracket <- bracket_no - cumsum(graphemes == "]") > 0L
			pair_fill <- if (is.null(ann$bracket_fill)) NULL else ann$bracket_fill[[main_row]]
			plain <- helper_text_graphemes_split(ann$content[main_row])
			plain_no <- cumsum(plain == "[")
			plain_in <- plain_no - cumsum(plain == "]") > 0L
			taken_in <- integer(0)
			bracket_cap <- function(run_start_idx) {
				k <- bracket_no[run_start_idx]
				if (!in_bracket[run_start_idx] || is.null(pair_fill) || is.na(pair_fill[as.character(k)])) return(Inf)
				max(0L, sum(is_fill & in_bracket & bracket_no == k) - sum(taken_in == k) -
				        sum(plain %in% c(" ", "_") & plain_in & plain_no == k) - pair_fill[[as.character(k)]])
			}
			# Fill left of ANOTHER span's closing symbol is load-bearing:
			# removing it pulls that symbol left of its description end.
			# Each run may only shrink by the smallest surplus of every
			# span whose closing symbol sits at or right of the run while
			# its opening symbol sits left of it (user mock-up 207_024,
			# 2026-08-17).
			# The marks of the other spans are found once per step, not once
			# per run: per run the lookups took a quarter of the print time
			# of 706_002 (measured 2026-12-08).
			other_spans <- which(seq_len(nrow(spans)) != sp & spans$main_row == main_row &
			                     !spans$cross %in% TRUE)
			other_a <- rep(NA_integer_, nrow(spans))
			other_b <- rep(NA_integer_, nrow(spans))
			for (o in other_spans) {
				other_positions <- symbol_positions_in_text(
					ann$text[main_row], strsplit(spans$char_set[o], "")[[1]])
				other_a[o] <- other_positions$index[
					other_positions$char == spans$char_a[o] &
					other_positions$occurrence == spans$occurrence_a[o]][1]
				other_b[o] <- other_positions$index[
					other_positions$char == spans$char_b[o] &
					other_positions$occurrence == spans$occurrence_b[o]][1]
			}
			other_span_cap <- function(run_start_idx) {
				cap <- Inf
				for (o in other_spans) {
					if (isTRUE(spans$lead[o])) {
						# the room in front of a leading row's mark
						if (is.na(other_b[o]) || other_b[o] < run_start_idx) next
						room <- lead_surplus(o)
						cap <- min(cap, if (is.na(room)) Inf else max(0L, room))
						next
					}
					if (is.na(other_a[o]) || is.na(other_b[o])) next
					if (other_a[o] >= run_start_idx ||
					    other_b[o] < run_start_idx) next
					cap <- min(cap,
					           max(0L, (other_b[o] - other_a[o]) -
					                   spans$needed[o]))
				}
				cap
			}
			drop <- integer(0)
			run_start <- NA_integer_
			for (g_idx in c(span_idx, b$index[1])) {
				if (g_idx %in% span_idx && is_fill[g_idx]) {
					if (is.na(run_start)) run_start <- g_idx
				} else if (!is.na(run_start)) {
					run_len <- g_idx - run_start
					# Next to a symbol or a pause bracket the symbol itself
					# is the separator, so the run may vanish completely;
					# between two words one space survives (user comment
					# K5, 2026-08-17).
					before <- if (run_start > 1L) graphemes[run_start - 1L] else " "
					after <- graphemes[g_idx]
					side_free <- function(g_before, g_after) {
						(g_before %in% all_anchor_chars || g_before == ")") &&
						(g_after %in% all_anchor_chars || g_after == "(")
					}
					# two pauses keep their blank (rule 1.3), and so does an overlap bracket: only a mark is a separator of its own
					keep_min <- if (side_free(before, after) && !(before == ")" && after == "(") && !(before %in% c("[", "]")) && !(after %in% c("[", "]"))) 0L else 1L
					# the blank between a mark that hangs on the talk and the pause behind it is typed or set by rule
					# ('do,& (.)', `.typed_blanks_set()`), it is no fill
					if (keep_min == 0L && before %in% all_anchor_chars && after == "(") {
						typed <- helper_text_graphemes_split(ann$content[main_row])
						nth <- sum(graphemes[seq_len(run_start - 1L)] == before)
						typed_at <- which(typed == before)
						if (length(typed_at) == sum(graphemes == before) && length(typed_at) >= nth &&
						    typed_at[nth] + 2L <= length(typed) && typed[typed_at[nth] + 1L] == " " && typed[typed_at[nth] + 2L] == "(") keep_min <- 1L
					}
					take <- min(surplus, run_len - keep_min,
					            other_span_cap(run_start), bracket_cap(run_start))
					if (take > 0L) {
						drop <- c(drop, seq(run_start, length.out = take))
						if (in_bracket[run_start]) taken_in <- c(taken_in, rep(bracket_no[run_start], take))
						surplus <- surplus - take
					}
					run_start <- NA_integer_
					if (surplus == 0L) break
				}
			}
			if (length(drop) > 0) {
				ann$text[main_row] <- paste(graphemes[-drop], collapse = "")
			}
			next
		}
		# The word with the closing mark came down (a break in front of it, set after the widening): the description stands
		# on the line above, and the blanks the widening put between word and mark are given back. Left there they moved in
		# front of the word (`.keep_marks_on_words()`) and the line began with a blank (' trasla:DA+# el|', 210_004).
		if (!isTRUE(attr(available, "same_line")) && is.finite(text_body_width)) {
			drop <- .stale_mark_room(ann, spans, sp, main_row, preliminary, main_positions, b$index[1], all_anchor_chars, text_body_width)
			if (length(drop) > 0L) {
				ann$text[main_row] <- paste(helper_text_graphemes_split(ann$text[main_row])[-drop], collapse = "")
				next
			}
		}
		# an opening mark that ends its printed line opens the next line: the description has its line already
		marks_settled <- FALSE
		if (!is.null(preliminary) && !is.null(preliminary[[main_row]])) {
			cache_a <- preliminary[[main_row]]
			at_a <- .frame_rows(cache_a$positions, cache_a$positions$char == spans$char_a[sp] & cache_a$positions$occurrence == spans$occurrence_a[sp])
			if (length(at_a[[1L]]) > 0) {
				marks_settled <- at_a$col[1] >= nchar(stringr::str_trim(cache_a$lines[at_a$line[1]], side = "right"))
			}
		}
		# a closing mark that begins its printed line closes the line above (rule W3)
		if (!marks_settled && !is.null(preliminary) && !is.null(preliminary[[main_row]])) {
			at_b <- .frame_rows(cache_a$positions, cache_a$positions$char == spans$char_b[sp] & cache_a$positions$occurrence == spans$occurrence_b[sp])
			if (length(at_b[[1L]]) > 0) {
				head_b <- helper_text_graphemes_split(stringr::str_sub(cache_a$lines[at_b$line[1]], nchar(ann$prefix_cont[main_row]) + 1L, at_b$col[1] - 1L))
				marks_settled <- all(head_b %in% c(all_anchor_chars, " "))
			}
		}
		if (!marks_settled && !isTRUE(attr(available, "same_line")) && !is.null(preliminary) && is.finite(text_body_width)) {
			cache <- preliminary[[main_row]]
			if (as_rectangle(main_row, spans$char_a[sp]) || is.null(cache) || is.na(spans$description[sp])) next
			hit_a <- .frame_rows(cache$positions, cache$positions$char == spans$char_a[sp] &
			                         cache$positions$occurrence == spans$occurrence_a[sp])
			hit_b <- .frame_rows(cache$positions, cache$positions$char == spans$char_b[sp] &
			                         cache$positions$occurrence == spans$occurrence_b[sp])
			if (length(hit_a[[1L]]) == 0 || length(hit_b[[1L]]) == 0 || hit_b$line[1] != hit_a$line[1] + 1L) next
			prefix_width <- nchar(ann$prefix_cont[main_row])
			# the opening line takes the words that fit, the rest resumes below
			words <- strsplit(stringr::str_squish(spans$description[sp]), " ", fixed = TRUE)[[1]]
			first <- sum(cumsum(nchar(words) + 1L) - 1L <= text_body_width - hit_a$col[1] - 2L)
			if (first == 0L || first == length(words)) next
			insert_n <- prefix_width + nchar(paste(words[-seq_len(first)], collapse = " ")) + 1L - hit_b$col[1]
			if (insert_n <= 0L || insert_n > 12L) next
			graphemes <- helper_text_graphemes_split(ann$text[main_row])
			# first character of the printed line that holds the closing mark
			line_start <- b$index[1] - (hit_b$col[1] - prefix_width - 1L)
			word_start <- line_start
			while (line_start - word_start < insert_n) {
				step <- word_start - 2L
				while (step > a$index[1] && graphemes[step] != " ") step <- step - 1L
				if (step <= a$index[1]) { word_start <- NA_integer_; break }
				word_start <- step + 1L
			}
			moved <- if (is.na(word_start)) character(0) else graphemes[word_start:(line_start - 1L)]
			# the word comes down only when it leaves at most two fill characters (user 22.12.2026)
			if (length(moved) > 0L && any(stringr::str_detect(moved, "\\p{L}")) && length(moved) - insert_n <= 2L &&
			    !any(moved %in% c(all_anchor_chars, HARD_BREAK_CHAR, "[", "]")) &&
			    nchar(cache$lines[hit_b$line[1]]) + length(moved) <= text_body_width) {
				graphemes <- append(graphemes, HARD_BREAK_CHAR, after = word_start - 1L)
			} else {
				# otherwise blanks in front of the word that holds the closing mark
				if (nchar(cache$lines[hit_b$line[1]]) + insert_n > text_body_width) next
				insert_at <- b$index[1] - 1L
				while (insert_at > a$index[1] && graphemes[insert_at] != " ") insert_at <- insert_at - 1L
				if (insert_at <= a$index[1] || graphemes[insert_at] != " ") next
				# the closing mark hangs on a pause that begins its printed line: blanks in front of it stand at the
				# line break and do not print, so every pass set them again ("Y:," + 32 blanks / "(0.3)|", 208_001;
				# the unfolded mark behind it was folded back and its typed "|" left the talk). The line breaks in front of
				# the word with the opening mark instead, as where widening
				# would push the closing mark beyond the edge: both marks stand on the new line. Never inside an
				# overlap bracket, and never where the line above would be left with pauses and marks only (308_003).
				word_end <- insert_at + 1L
				while (word_end < length(graphemes) && !(graphemes[word_end + 1L] %in% c(" ", HARD_BREAK_CHAR))) word_end <- word_end + 1L
				if (insert_at + 1L <= line_start &&
				    .is_pause_only_content(paste(graphemes[(insert_at + 1L):word_end], collapse = ""), all_anchor_chars)) {
					at <- a$index[1]
					while (at > 1L && !(graphemes[at - 1L] %in% c(" ", HARD_BREAK_CHAR))) at <- at - 1L
					before <- graphemes[seq_len(max(0L, at - 1L))]
					upper <- before[seq_along(before) > max(c(0L, which(before == HARD_BREAK_CHAR)))]
					if (sum(before == "[") <= sum(before == "]") && any(stringr::str_detect(upper, "^\\p{L}$")) &&
					    !.is_pause_only_content(paste(upper, collapse = ""), all_anchor_chars) &&
					    !as_rectangle(main_row, spans$char_a[sp]) &&
					    prefix_width + nchar(stringr::str_squish(spans$description[sp])) + 2L <= text_body_width && at > 2L &&
					    !any(graphemes[(at - 2L):(at - 1L)] == HARD_BREAK_CHAR)) {
						graphemes <- append(graphemes, HARD_BREAK_CHAR, after = at - 1L)
						ann$text[main_row] <- paste(graphemes, collapse = "")
					}
					next
				}
				graphemes <- append(graphemes, rep(" ", insert_n), after = insert_at)
			}
			ann$text[main_row] <- paste(graphemes, collapse = "")
			next
		}
		if (needed <= available) next
		# Widening is EXACT only when both symbols sit on one rendered
		# line. Across a line break, inserting pushes the closing symbol
		# into the wrap and the shortfall never closes - every pass would
		# insert again (runaway seen 2026-08-16). The layer wraps there
		# anyway and the interleaver distributes its lines.
		if (!isTRUE(attr(available, "same_line")) &&
		    !is.null(preliminary) && is.finite(text_body_width)) next
		# Same rule when the widening would push the CLOSING symbol out of
		# the line: it wraps away and the premise breaks. Text behind the
		# symbol may wrap freely, so only the symbol column is capped
		# (user comment K3, 2026-08-16).
		close_col <- attr(available, "close_col")
		if (isTRUE(attr(available, "same_line")) && !is.null(close_col) &&
		    is.finite(text_body_width) &&
		    close_col + (needed - available) > text_body_width) {
			prefix_width <- nchar(ann$prefix_cont[main_row])
			graphemes <- helper_text_graphemes_split(ann$text[main_row])
			at <- a$index[1]
			# never inside a word: the whole word with its marks comes down
			while (at > 1L && !(graphemes[at - 1L] %in% c(" ", HARD_BREAK_CHAR))) at <- at - 1L
			# a seam typed once at the end of a word ("abre el+ HOMbre": the mark ends one description and begins this
			# one) stays with its word, which belongs to the description above; the line breaks behind it, where the
			# seam rule sets the mark at both line edges (with the word the description above was torn, 208_032)
			if (at < a$index[1] && .grapheme_in_word(graphemes, a$index[1] - 1L) && a$index[1] < length(graphemes) &&
			    graphemes[a$index[1] + 1L] == " " &&
			    identical(.main_symbol_role(ann, mm_matches, main_row, graphemes, a$index[1], all_anchor_chars), "both") &&
			    # only where the description above ends at this mark in this row: one that ends in the talk of another speaker
			    # leaves nothing to close here, and the mark alone at the line end tore its own description (207_024 'vu]elvo a|')
			    any(spans$main_row == main_row & spans$char_b == spans$char_a[sp] & spans$occurrence_b == spans$occurrence_a[sp] &
			        !(spans$lead %in% TRUE) & !(spans$cross %in% TRUE) & seq_len(nrow(spans)) != sp)) {
				at <- a$index[1] + 2L
			}
			if (!as_rectangle(main_row, spans$char_a[sp]) && prefix_width + needed + 1L <= text_body_width && at > 1L &&
			    !.search_early_break_off(main_row, spans$char_a[sp], early_off) &&
			    !any(graphemes[seq_len(at - 1L)][max(1L, at - 2L):(at - 1L)] == HARD_BREAK_CHAR) &&
			    !all(graphemes[seq_len(at - 1L)] == " ")) {
				graphemes <- append(graphemes, HARD_BREAK_CHAR, after = at - 1L)
				# asked again on the finished print like an early break: the room of a translation may begin the line further
				# left afterwards, and the two marks then fit behind the line above (203_047 'en principio Es' / '(.) el giRAR.')
				.search_early_break_note(main_row, spans$char_a[sp])
				ann$text[main_row] <- paste(graphemes, collapse = "")
			}
			next
		}

		graphemes <- helper_text_graphemes_split(ann$text[main_row])
		insert_at <- b$index[1] - 1L
		# Never step back BEYOND the opening symbol: inside a marker
		# cluster like "|#|#" the space has to go between the two marks,
		# otherwise the whole cluster shifts and the distance stays the
		# same (2026-08-14). Closing marks of the cluster move along: marks
		# side by side mark one moment, a blank between them would read as
		# time passing (user decision 08.12.2026, replaces the stop at a
		# closing mark of 2026-08-17).
		while (insert_at > a$index[1] &&
		       graphemes[insert_at] %in% all_anchor_chars) {
			insert_at <- insert_at - 1L
		}
		insert_char <- " "
		cluster_end <- b$index[1]
		while (cluster_end < length(graphemes) &&
		       graphemes[cluster_end + 1L] %in% all_anchor_chars) {
			cluster_end <- cluster_end + 1L
		}
		# a closing mark typed at the end of a word hangs on it: the room goes in front of the word, also where a sign of
		# the word follows the mark ("aHI+?": the blanks stood between word and mark and the line broke there, 208_032)
		in_word <- .gap_in_word(graphemes, insert_at, cluster_end, all_anchor_chars)
		# (only there. A mark at the end of its word with a blank or the end of the line behind it gets its room in front of
		# the word in the wrapped line, `.keep_marks_on_words()`: set here, the blanks fell into the line break and the
		# description under them came apart, 208_032 'trasladarse' / 'aTRAS,>')
		hangs <- !in_word && insert_at + 1L == b$index[1] && .grapheme_in_word(graphemes, insert_at) &&
			cluster_end < length(graphemes) && !(graphemes[cluster_end + 1L] %in% c(" ", HARD_BREAK_CHAR))
		if (hangs || in_word) {
			# for the word that carries the mark only a blank counts: a mark typed in front of it belongs to it too
			space_positions <- if (hangs) which(graphemes == " ") else .word_bounds(graphemes)
			candidates <- space_positions[space_positions > a$index[1] &
			                              space_positions <= insert_at]
			if (length(candidates) > 0) {
				insert_at <- max(candidates)
			} else {
				# no blank between the marks. Where the opening mark begins its word, the room stands behind it and the word
				# stays whole ('+          apadrion+'); underscores only where both marks stand inside the word (5.1)
				open_end <- a$index[1]
				while (open_end < b$index[1] - 1L && graphemes[open_end + 1L] %in% all_anchor_chars) open_end <- open_end + 1L
				open_start <- a$index[1]
				while (open_start > 1L && graphemes[open_start - 1L] %in% all_anchor_chars) open_start <- open_start - 1L
				if (open_start == 1L || graphemes[open_start - 1L] %in% c(" ", HARD_BREAK_CHAR)) insert_at <- open_end else if (!hangs) insert_char <- "_"
			}
		}
		# room given on an earlier layout in front of the word that carries the closing mark is added to, not answered
		# with a second gap behind the word ("mover un      poQUIto>? +", 212_001)
		if (!hangs && !in_word && insert_at > a$index[1] + 2L && graphemes[insert_at] != " ") {
			front <- insert_at
			while (front > a$index[1] && !(graphemes[front] %in% c(" ", HARD_BREAK_CHAR, all_anchor_chars))) front <- front - 1L
			# (blanks inside an overlap bracket are its padding, not room of this description)
			if (front > a$index[1] + 1L && graphemes[front] == " " && graphemes[front - 1L] == " " &&
			    !any(graphemes[front:insert_at] %in% c("[", "]")) &&
			    sum(graphemes[seq_len(front)] == "[") == sum(graphemes[seq_len(front)] == "]")) insert_at <- front
		}
		# Word-internal widening is capped: a handful of underscores keeps
		# the word readable (CLA___ro), forty of them tear it apart and
		# push the tail into a line break. Beyond the cap the span is not
		# widened - the description continues with an arrow instead
		# (user report 205_005 line 54, 2026-08-18).
		if (identical(insert_char, "_") && (needed - available) > 12L) next
		graphemes <- append(graphemes, rep(insert_char, needed - available),
		                    after = insert_at)
		ann$text[main_row] <- paste(graphemes, collapse = "")
	}
	for (row in which((ann$is_main %in% TRUE) & ann$text != text_before)) {
		if (!is.null(preliminary) && .widening_tears_bracket(ann, .PASS$pairs, row, preliminary[[row]], text_before[row], text_body_width)) ann$text[row] <- text_before[row]
		ann$text[row] <- .breaks_out_of_brackets(ann$text[row], text_before[row])
	}
	# A row that never wraps would run far past the width with the blanks
	# (205_005 GAT line 55: 145 columns, measured 2026-12-15): it stays as it was.
	fixed_rows <- which(!(ann$wrap %in% TRUE) & ann$text != text_before)
	for (row in fixed_rows) {
		if (nchar(ann$prefix_first[row]) + nchar(ann$text[row]) > text_body_width) {
			ann$text[row] <- text_before[row]
		}
	}
	ann
}

# The verbal text with `count` blanks in front of the cluster of marks that
# holds the mark at `index`. The whole cluster moves, closing marks too
# (marks side by side mark one moment, user decision 08.12.2026); a word is
# not torn apart: the blanks go in front of it, or the gap is written with a
# few underscores. NULL when that would take more than twelve underscores.
.main_text_widened <- function(ann, mm_matches, main_row, index,
                               count, all_anchor_chars) {
	graphemes <- helper_text_graphemes_split(ann$text[main_row])
	insert_at <- index - 1L
	while (insert_at > 0L && graphemes[insert_at] %in% all_anchor_chars) {
		insert_at <- insert_at - 1L
	}
	cluster_end <- index
	while (cluster_end < length(graphemes) &&
	       graphemes[cluster_end + 1L] %in% all_anchor_chars) {
		cluster_end <- cluster_end + 1L
	}
	insert_char <- " "
	row_front <- FALSE
	if (.gap_in_word(graphemes, insert_at, cluster_end, all_anchor_chars)) {
		spaces <- .word_bounds(graphemes)
		spaces <- spaces[spaces <= insert_at]
		if (length(spaces) > 0) {
			insert_at <- max(spaces)
		} else {
			if (!any(stringr::str_detect(graphemes[seq_len(insert_at)], "^\\s$"))) insert_at <- 0L else insert_char <- "_"
		}
	} else if (insert_at >= 1L && !(graphemes[insert_at] %in% c(" ", HARD_BREAK_CHAR, all_anchor_chars))) {
		blank <- which(graphemes == " ")
		earlier_anchor <- which(graphemes[seq_len(insert_at)] %in% all_anchor_chars)
		blank <- blank[blank <= insert_at & blank > (if (length(earlier_anchor) > 0L) max(earlier_anchor) else 0L)]
		# the first word of the row: the room stands in front of the row ('uno| dos tres' under '>> walks to the door|')
		# (a word only: the row of a pause keeps its fill behind the pause, '(0.3)       |', it does not begin with blanks)
		if (length(blank) > 0L) {
			insert_at <- max(blank)
		} else if (length(earlier_anchor) == 0L && .grapheme_in_word(graphemes, insert_at)) {
			insert_at <- 0L
			row_front <- TRUE
		}
	}
	if ((identical(insert_char, "_") || (insert_at == 0L && !row_front)) && count > 12L) return(NULL)
	paste(append(graphemes, rep(insert_char, count), after = insert_at),
	      collapse = "")
}

# Does the gap in front of the mark cluster that ends at `cluster_end` lie in
# a word? Then the blanks of a widening go in front of the word, never into
# it ("o_sea&=   FRE$:n[o", user 09.12.2026, 206_003 line 124).
.gap_in_word <- function(graphemes, left, cluster_end, marks) {
	# a gap between two marks splits a cluster, not a word ("y&   &TAC.", 211_002)
	if (left >= 1L && graphemes[left] %in% marks) return(FALSE)
	.grapheme_in_word(graphemes, left) && .grapheme_in_word(graphemes, cluster_end + 1L)
}

# Behind which graphemes a word may begin.
.word_bounds <- function(graphemes) {
	which(vapply(seq_along(graphemes), function(index) .word_boundary_at(graphemes, index), logical(1)))
}

# Which anchors of a layer row close a description at the start of their
# printed verbal line: only blanks and marks stand in front of the mark there
# (decision A, 09.12.2026).
.anchors_line_start <- function(anchors, rendered_cache, ann) {
	if (is.null(anchors) || nrow(anchors) == 0) return(logical(0))
	vapply(seq_len(nrow(anchors)), function(k) {
		if (!identical(anchors$domain[k], "multimodal") ||
		    !(anchors$type[k] %in% c("close", "both")) ||
		    is.na(anchors$target_col[k]) || is.na(anchors$target_line[k]) ||
		    is.na(anchors$source_row[k])) {
			return(FALSE)
		}
		cache <- rendered_cache[[anchors$source_row[k]]]
		if (is.null(cache) || anchors$target_line[k] > length(cache$lines)) return(FALSE)
		line_g <- helper_text_graphemes_split(cache$lines[anchors$target_line[k]])
		mark_cols <- cache$positions$col[cache$positions$line == anchors$target_line[k]]
		front <- seq_len(anchors$target_col[k] - 1L)
		front <- front[front > nchar(ann$prefix_cont[anchors$source_row[k]])]
		all(front <= length(line_g) & (line_g[front] == " " | front %in% mark_cols))
	}, logical(1))
}

# A line break typed at a mark, in the verbal line or in front of the mark of a
# layer description: the verbal line breaks at that mark, and where one
# description ends and the next begins there the mark closes the upper line and
# opens the lower one, also when it is typed once and whatever the closing
# description holds ("+...+" and "<break>+BA swd+", 706_002, user 16.12.2026).
# Returns the changed frame and matches, the marks kept from folding and their
# seams (layer_row, char, layer_close).
.typed_breaks_at_marks <- function(ann, mm_matches, anchor_chars) {
	out <- list(ann = ann, mm = mm_matches, no_fold = NULL, done = NULL)
	if (is.null(mm_matches) || nrow(mm_matches) == 0) return(out)
	if (!any(stringr::str_detect(ann$content, stringr::fixed(HARD_BREAK_CHAR)), na.rm = TRUE)) return(out)
	marks <- setdiff(anchor_chars, "[")
	between_ok <- function(g) all(g %in% c(anchor_chars, "=", HARD_BREAK_CHAR) | stringr::str_detect(g, "^\\s$"))
	span <- function(g, from, to) if (to >= from) g[from:to] else character(0)
	seams <- unique(mm_matches[, c("layer_row", "char", "layer_occurrence")])
	for (s in seq_len(nrow(seams))) {
		mm <- out$mm
		layer_row <- seams$layer_row[s]
		char <- seams$char[s]
		layer_occurrence <- seams$layer_occurrence[s]
		if (!(char %in% marks) || identical(ann$align_mode[layer_row], "point")) next
		of_layer <- mm$layer_row == layer_row & mm$char == char
		opening <- mm[of_layer & mm$layer_occurrence == layer_occurrence, , drop = FALSE]
		if (nrow(opening) != 1L) next
		row <- opening$main_row
		occurrence <- opening$main_occurrence
		if (!isTRUE(out$ann$is_main[row]) || !isTRUE(out$ann$wrap[row])) next
		layer <- helper_text_graphemes_split(out$ann$content[layer_row])
		open_at <- .mark_place(layer, char, layer_occurrence)
		if (is.na(open_at)) next
		plain <- out$ann
		plain$text <- stringr::str_remove_all(plain$content, stringr::fixed(HARD_BREAK_CHAR))
		if (!.layer_symbol_opens(plain, layer_row, char, layer_occurrence, anchor_chars)) next
		close_at <- if (layer_occurrence > 1L) .mark_place(layer, char, layer_occurrence - 1L) else NA_integer_
		is_seam <- !is.na(close_at) && between_ok(span(layer, close_at + 1L, open_at - 1L)) &&
			!.layer_symbol_opens(plain, layer_row, char, layer_occurrence - 1L, anchor_chars)
		# the break of the layer: between the two marks, or in front of the cluster of the opening one
		first <- open_at
		while (first > 1L && layer[first - 1L] %in% c(anchor_chars, "=")) first <- first - 1L
		layer_break <- if (is_seam) HARD_BREAK_CHAR %in% span(layer, close_at + 1L, open_at - 1L) else
			first > 1L && layer[first - 1L] == HARD_BREAK_CHAR
		twice <- FALSE
		verbal <- helper_text_graphemes_split(out$ann$content[row])
		at <- .mark_place(verbal, char, occurrence)
		if (is.na(at)) next
		from <- at
		if (is_seam) {
			closing <- mm[of_layer & mm$layer_occurrence == layer_occurrence - 1L, , drop = FALSE]
			if (nrow(closing) > 0 && !all(closing$main_row == row & closing$main_occurrence == occurrence)) {
				# typed twice: both marks of the verbal line stand side by side
				if (nrow(closing) != 1L || closing$main_row != row || closing$main_occurrence != occurrence - 1L) next
				from <- .mark_place(verbal, char, occurrence - 1L)
				if (is.na(from) || !between_ok(span(verbal, from + 1L, at - 1L))) next
				twice <- TRUE
			}
		}
		# the breaks typed at the cluster of the verbal line
		region <- c(anchor_chars, "=", HARD_BREAK_CHAR)
		left <- from
		while (left > 1L && (verbal[left - 1L] %in% region || stringr::str_detect(verbal[left - 1L], "^\\s$"))) left <- left - 1L
		right <- at
		while (right < length(verbal) &&
		       (verbal[right + 1L] %in% region || stringr::str_detect(verbal[right + 1L], "^\\s$"))) right <- right + 1L
		typed <- left - 1L + which(verbal[left:right] == HARD_BREAK_CHAR)
		if (!layer_break && length(typed) == 0L) next
		# nothing follows in the turn: the mark would stand alone on its line (203_047, "*releases LH from StuF*")
		if (right >= length(verbal) || all(verbal[(right + 1L):length(verbal)] %in% c("]", " "))) next
		if (!is_seam) {
			# no description ends here: the verbal line breaks in front of the cluster, never inside a word
			if (length(typed) > 0L) next
			first <- at
			while (first > 1L && verbal[first - 1L] %in% c(anchor_chars, "=")) first <- first - 1L
			if (first <= 1L || !stringr::str_detect(verbal[first - 1L], "^[\\s.,;?)-]$")) next
			out$ann <- .content_edit(out$ann, row, first, insert = HARD_BREAK_CHAR)
			next
		}
		# one break between the halves, in the text from the start: the first measurement must see it
		for (b in rev(typed)) out$ann <- .content_edit(out$ann, row, b)
		if (twice) {
			out$no_fold <- rbind(out$no_fold,
				data.frame(row = row, char = char, occurrence = occurrence, first = occurrence - 1L, stringsAsFactors = FALSE),
				data.frame(row = layer_row, char = char, occurrence = layer_occurrence, first = layer_occurrence - 1L,
				           stringsAsFactors = FALSE))
		} else {
			split <- data.frame(row = row, char = char, occurrence = occurrence, layer_row = layer_row,
			                    layer_close = layer_occurrence - 1L, stringsAsFactors = FALSE)
			applied <- .seam_split_apply(out$ann, out$mm, out$no_fold, split)
			if (is.null(applied)) next
			out$ann <- applied$ann
			out$mm <- applied$mm
			out$no_fold <- applied$no_fold
			occurrence <- occurrence + 1L
		}
		lower <- .mark_place(helper_text_graphemes_split(out$ann$content[row]), char, occurrence)
		out$ann <- .content_edit(out$ann, row, lower, insert = HARD_BREAK_CHAR)
		out$done <- rbind(out$done, data.frame(layer_row = layer_row, char = char, layer_close = layer_occurrence - 1L,
		                                       stringsAsFactors = FALSE))
	}
	out
}

# `content` without the line breaks typed at the edges of an annotation, beside
# its marks or alone; a break inside the text stays.
.edge_breaks_dropped <- function(content, marks) {
	vapply(content, function(text) {
		if (is.na(text) || !stringr::str_detect(text, stringr::fixed(HARD_BREAK_CHAR))) return(text)
		g <- helper_text_graphemes_split(text)
		edge <- g %in% c(marks, "=", HARD_BREAK_CHAR) | stringr::str_detect(g, "^\\s$")
		if (all(edge)) return(text)
		inside <- range(which(!edge))
		side <- list(seq_len(inside[1] - 1L), seq_along(g)[seq_along(g) > inside[2]])
		drop <- unlist(lapply(side, function(at) at[g[at] == HARD_BREAK_CHAR]))
		if (length(drop) == 0L) text else paste(g[-drop], collapse = "")
	}, character(1), USE.NAMES = FALSE)
}

# One grapheme of the verbal text of `row` taken away (`insert` NULL) or put in
# front of `index`, in the content, its fragment and the times of its symbols.
.content_edit <- function(ann, row, index, insert = NULL) {
	change <- function(graphemes, at) paste(if (is.null(insert)) graphemes[-at] else append(graphemes, insert, after = at - 1L),
	                                        collapse = "")
	by <- if (is.null(insert)) -1L else 1L
	ann$content[row] <- change(helper_text_graphemes_split(ann$content[row]), index)
	fragments <- if (!is.null(ann$fragments)) ann$fragments[[row]] else NULL
	if (is.data.frame(fragments)) {
		offset <- 0L
		for (f in seq_len(nrow(fragments))) {
			separator <- length(helper_text_graphemes_split(fragments$sep_before[f]))
			content <- if (is.na(fragments$content[f])) character(0) else helper_text_graphemes_split(fragments$content[f])
			at <- index - offset - separator
			if (at >= 1L && at <= length(content)) {
				fragments$content[f] <- change(content, at)
				ann$fragments[[row]] <- fragments
				break
			}
			offset <- offset + separator + length(content)
		}
	}
	times <- if (!is.null(ann$symbol_times_table)) ann$symbol_times_table[[row]] else NULL
	if (!is.null(times) && nrow(times) > 0) {
		later <- times$index >= index
		if (any(later)) {
			self <- which(later)[which.min(times$index[later])]
			here <- exists("at", inherits = FALSE) && at >= 1L
			same <- here & later & times$fragment_start == times$fragment_start[self] &
				times$fragment_end == times$fragment_end[self] & times$fragment_index >= at
			times$fragment_index[same] <- times$fragment_index[same] + by
			times$index[later] <- times$index[later] + by
			ann$symbol_times_table[[row]] <- times
		}
	}
	ann
}

# The seams that stand at a line edge: a mark typed once in the verbal line that
# pairs with two marks of a layer row meeting there ("band%" + "%..."). Typed
# once, the fold logic never unfolds it, so "%...->" began at the end of the
# upper line and "-%" the lower one (706_002 12-08b lines 24-26, 08.12.2026).
.seams_at_line_edge <- function(ann, ann_base, mm_matches_base, fold, preliminary,
                                anchor_chars) {
	empty <- data.frame(row = integer(0), char = character(0), occurrence = integer(0),
	                    layer_row = integer(0), layer_close = integer(0),
	                    stringsAsFactors = FALSE)
	if (is.null(preliminary) || is.null(mm_matches_base) || nrow(mm_matches_base) == 0) return(empty)
	marks <- setdiff(anchor_chars, "[")
	cluster_chars <- c(anchor_chars, "=")
	base_text <- ann_base
	if (is.null(base_text$text)) base_text$text <- base_text$content
	found <- list()
	for (m in seq_len(nrow(mm_matches_base))) {
		row <- mm_matches_base$main_row[m]
		char <- mm_matches_base$char[m]
		if (!(char %in% marks)) next
		if (!isTRUE(ann$is_main[row]) || !isTRUE(ann$wrap[row])) next
		occurrence <- mm_matches_base$main_occurrence[m]
		layer_row <- mm_matches_base$layer_row[m]
		layer_occurrence <- mm_matches_base$layer_occurrence[m]
		if (is.na(layer_occurrence) || layer_occurrence <= 1L ||
		    identical(ann$align_mode[layer_row], "point")) next
		layer_graphemes <- helper_text_graphemes_split(ann_base$content[layer_row])
		at <- which(layer_graphemes == char)
		if (length(at) < layer_occurrence) next
		close_at <- at[layer_occurrence - 1L]
		open_at <- at[layer_occurrence]
		between <- if (open_at - close_at > 1L) layer_graphemes[(close_at + 1L):(open_at - 1L)] else character(0)
		if (!all(between %in% cluster_chars | stringr::str_detect(between, "^\\s$"))) next
		if (!.layer_symbol_opens(base_text, layer_row, char, layer_occurrence, anchor_chars)) next
		# a closing mark of its own in the verbal line: typed twice, the folds handle it
		other <- mm_matches_base[mm_matches_base$layer_row == layer_row & mm_matches_base$char == char &
		                         mm_matches_base$layer_occurrence == layer_occurrence - 1L, , drop = FALSE]
		if (nrow(other) > 0 && !all(other$main_row == row & other$main_occurrence == occurrence)) next
		before_close <- layer_graphemes[seq_len(close_at - 1L)]
		previous_mark <- max(c(0L, which(before_close %in% anchor_chars)))
		description <- before_close[seq_along(before_close) > previous_mark]
		# (a run of dots or commas is a description as well: '%...%' ended on no line where its mark had gone down, 706_002
		# 'brAzos;' / '%ade#LANte?'; rule: a shared border at a line break stands twice)
		if (!any(stringr::str_detect(description, "^[\\p{L}\\p{N}.,]$"))) next
		# folded with another typed mark: typed twice, the folds handle it
		if (.mark_printed(fold, row, char, occurrence)$shared > 1L) next
		cache <- preliminary[[row]]
		if (is.null(cache)) next
		hit <- .seam_mark_hit(cache, fold, row, char, occurrence)
		if (nrow(hit) == 0) next
		line_graphemes <- helper_text_graphemes_split(cache$lines[hit$line[1]])
		first_col <- hit$col[1]
		while (first_col > 1L && line_graphemes[first_col - 1L] %in% cluster_chars) first_col <- first_col - 1L
		last_col <- hit$col[1]
		while (last_col < length(line_graphemes) && line_graphemes[last_col + 1L] %in% cluster_chars) {
			last_col <- last_col + 1L
		}
		pad <- nchar(ann$prefix_cont[row])
		at_end <- hit$line[1] < length(cache$lines) &&
			.cluster_ends_line(cache$lines[hit$line[1]], last_col)
		ahead <- if (first_col - 1L > pad) line_graphemes[(pad + 1L):(first_col - 1L)] else character(0)
		# beginning its line, whatever opened the description stands on a line
		# above, typed or placed by time (variant 2 of the mockup, user GO 08.12.2026)
		at_start <- !at_end && hit$line[1] > 1L && previous_mark > 0L &&
			all(stringr::str_detect(ahead, "^\\s$"))
		if (!at_end && !at_start) next
		found[[length(found) + 1L]] <- data.frame(row = row, char = char, occurrence = occurrence,
		                                          layer_row = layer_row,
		                                          layer_close = layer_occurrence - 1L,
		                                          stringsAsFactors = FALSE)
	}
	if (length(found) == 0) return(empty)
	found <- do.call(rbind, found)
	found[!duplicated(paste(found$row, found$char, found$occurrence)), , drop = FALSE]
}

# The printed place of occurrence `occurrence` of `char` in row `row`.
.seam_mark_hit <- function(cache, fold, row, char, occurrence) {
	place <- .mark_printed(fold, row, char, occurrence)
	cache$positions[cache$positions$char == place$char &
	                cache$positions$occurrence %in% place$occurrence, ,
	                drop = FALSE]
}

# One split: the verbal text gets the mark a second time behind the first; the
# first pairs with the closing layer mark, the second with the opening one, and
# both are kept from folding again. NULL when the split does not apply.
.seam_split_apply <- function(ann_base, mm_matches_base, no_fold, split) {
	row <- split$row
	char <- split$char
	occurrence <- split$occurrence
	graphemes <- helper_text_graphemes_split(ann_base$content[row])
	index <- .mark_place(graphemes, char, occurrence)
	if (is.na(index)) return(NULL)
	ann_base$content[row] <- paste(append(graphemes, char, after = index), collapse = "")
	fragments <- if (!is.null(ann_base$fragments)) ann_base$fragments[[row]] else NULL
	if (is.data.frame(fragments) && nrow(fragments) > 0) {
		offset <- 0L
		for (fragment in seq_len(nrow(fragments))) {
			separator_length <- length(helper_text_graphemes_split(fragments$sep_before[fragment]))
			content_graphemes <- if (is.na(fragments$content[fragment])) character(0) else
				helper_text_graphemes_split(fragments$content[fragment])
			fragment_from <- offset + separator_length + 1L
			fragment_to <- offset + separator_length + length(content_graphemes)
			if (index >= fragment_from && index <= fragment_to) {
				fragments$content[fragment] <- paste(append(content_graphemes, char,
				                                            after = index - offset - separator_length),
				                                     collapse = "")
				ann_base$fragments[[row]] <- fragments
				break
			}
			offset <- fragment_to
		}
	}
	if (!is.null(ann_base$symbol_times_table)) {
		times <- ann_base$symbol_times_table[[row]]
		if (!is.null(times) && nrow(times) > 0) {
			self <- which(times$char == char & times$occurrence == occurrence)
			if (length(self) == 1L) {
				same_fragment <- times$fragment_start == times$fragment_start[self] &
					times$fragment_end == times$fragment_end[self] &
					times$fragment_index > times$fragment_index[self]
				times$fragment_index[same_fragment] <- times$fragment_index[same_fragment] + 1L
			}
			times$index[times$index > index] <- times$index[times$index > index] + 1L
			later <- times$char == char & times$occurrence > occurrence
			times$occurrence[later] <- times$occurrence[later] + 1L
			if (length(self) == 1L) {
				copy <- times[self, , drop = FALSE]
				copy$occurrence <- occurrence + 1L
				copy$index <- index + 1L
				copy$fragment_index <- copy$fragment_index + 1L
				times <- rbind(times, copy)
				times <- times[order(times$index), , drop = FALSE]
			}
			ann_base$symbol_times_table[[row]] <- times
		}
	}
	mine <- mm_matches_base$main_row == row & mm_matches_base$char == char
	later <- mine & mm_matches_base$main_occurrence > occurrence
	mm_matches_base$main_occurrence[later] <- mm_matches_base$main_occurrence[later] + 1L
	opening <- which(mine & mm_matches_base$main_occurrence == occurrence &
	                 mm_matches_base$layer_row == split$layer_row &
	                 mm_matches_base$layer_occurrence == split$layer_close + 1L)
	if (length(opening) == 0L) return(NULL)
	mm_matches_base$main_occurrence[opening] <- occurrence + 1L
	closing <- mm_matches_base$layer_row == split$layer_row & mm_matches_base$char == char &
		mm_matches_base$layer_occurrence == split$layer_close
	if (!any(closing)) {
		copy <- mm_matches_base[opening[1], , drop = FALSE]
		copy$layer_occurrence <- split$layer_close
		copy$main_occurrence <- occurrence
		kept <- attributes(mm_matches_base)
		mm_matches_base <- rbind(mm_matches_base, copy)
		attr(mm_matches_base, "ann_updated") <- kept$ann_updated
	}
	no_fold <- .no_fold_shift(no_fold, row, char, occurrence)
	no_fold <- .no_fold_bind(no_fold,
		data.frame(row = row, char = char, occurrence = occurrence + 1L, first = occurrence,
		           stringsAsFactors = FALSE),
		data.frame(row = split$layer_row, char = char, occurrence = split$layer_close + 1L,
		           first = split$layer_close, stringsAsFactors = FALSE))
	list(ann = ann_base, mm = mm_matches_base, no_fold = no_fold)
}

# Rows of no_fold (or of the folds kept) after a mark `char` was added behind
# occurrence `occurrence` of `row`: the later occurrences count one more.
.no_fold_shift <- function(frame, row, char, occurrence) {
	if (is.null(frame) || nrow(frame) == 0) return(frame)
	same <- frame$row == row & frame$char == char
	frame$occurrence[same & frame$occurrence > occurrence] <-
		frame$occurrence[same & frame$occurrence > occurrence] + 1L
	same_first <- frame$row == row & .no_fold_first(frame) == char
	frame$first[same_first & frame$first > occurrence] <- frame$first[same_first & frame$first > occurrence] + 1L
	frame
}

# The keys ("row char occurrence") of no_fold that the seam splits in `done`
# made, in the verbal and in the layer rows: a seam is typed once, rule R2 does
# not hold for it.
.seam_no_fold_keys <- function(done, mm_matches_base) {
	if (is.null(done) || nrow(done) == 0) return(character(0))
	# typed twice, the opening half is a mark of its own
	open_char <- if (is.null(done$char_open)) done$char else done$char_open
	open_at <- if (is.null(done$layer_open)) done$layer_close + 1L else done$layer_open
	c(paste(done$layer_row, open_char, open_at),
	  unlist(lapply(seq_len(nrow(done)), function(i) {
		opening <- mm_matches_base[mm_matches_base$layer_row == done$layer_row[i] &
		                           mm_matches_base$char == open_char[i] &
		                           mm_matches_base$layer_occurrence %in% open_at[i], , drop = FALSE]
		paste(opening$main_row, opening$char, opening$main_occurrence)
	  })))
}

# Unfolded marks of the verbal rows whose closing half stands on a printed line
# that holds nothing but pauses and the cluster of that half, as rows of no_fold.
# Typed twice, such a mark stays folded (user rule R2, 09.12.2026): unfolded,
# 402_009 line 05 held nothing but the "+" of "++", line 06 only "(0.5)|+". A
# line with more marks keeps them: folded there, the marks of 205_005 line 29
# left their descriptions.
.unfold_halves_alone <- function(no_fold, measured, ann, fold, mark_chars,
                                 skip = character(0)) {
	if (nrow(no_fold) == 0) return(no_fold)
	first_chars <- .no_fold_first(no_fold)
	alone <- vapply(seq_len(nrow(no_fold)), function(k) {
		row <- no_fold$row[k]
		char <- no_fold$char[k]
		if (paste(row, char, no_fold$occurrence[k]) %in% skip ||
		    !isTRUE(ann$is_main[row]) || !isTRUE(ann$wrap[row])) return(FALSE)
		cache <- measured[[row]]
		if (is.null(cache)) return(FALSE)
		hit <- .seam_mark_hit(cache, fold, row, first_chars[k], no_fold$first[k])
		if (nrow(hit) == 0) return(FALSE)
		line_g <- helper_text_graphemes_split(cache$lines[hit$line[1]])
		pad <- nchar(ann$prefix_cont[row])
		first <- hit$col[1]
		while (first - 1L > pad && line_g[first - 1L] %in% mark_chars) first <- first - 1L
		last <- hit$col[1]
		while (last < length(line_g) && line_g[last + 1L] %in% mark_chars) last <- last + 1L
		line_g[first:last] <- " "
		.is_pause_only_content(paste(line_g[seq_along(line_g) > pad], collapse = ""), character(0))
	}, logical(1))
	no_fold[alone, , drop = FALSE]
}

# A split stays only where the layout keeps its halves at the break: the closing
# half ends a line that holds text, the opening half begins the next line. A
# closing half that wrapped down alone made a line of one mark (402_009 "08 |").
.seam_splits_misplaced <- function(done, mm_matches_base, fold, measured, ann, anchor_chars) {
	cluster_chars <- c(anchor_chars, "=")
	vapply(seq_len(nrow(done)), function(i) {
		char <- done$char[i]
		closing <- mm_matches_base[mm_matches_base$layer_row == done$layer_row[i] & mm_matches_base$char == char &
		                           mm_matches_base$layer_occurrence == done$layer_close[i], , drop = FALSE]
		opening <- mm_matches_base[mm_matches_base$layer_row == done$layer_row[i] & mm_matches_base$char == char &
		                           mm_matches_base$layer_occurrence == done$layer_close[i] + 1L, , drop = FALSE]
		if (nrow(closing) == 0 || nrow(opening) == 0) return(TRUE)
		row <- closing$main_row[1]
		cache <- measured[[row]]
		if (is.null(cache)) return(TRUE)
		hit_close <- .seam_mark_hit(cache, fold, row, char, closing$main_occurrence[1])
		hit_open <- .seam_mark_hit(cache, fold, row, char, opening$main_occurrence[1])
		if (nrow(hit_close) == 0 || nrow(hit_open) == 0) return(TRUE)
		if (hit_open$line[1] != hit_close$line[1] + 1L) return(TRUE)
		line_close <- helper_text_graphemes_split(cache$lines[hit_close$line[1]])
		last_col <- hit_close$col[1]
		while (last_col < length(line_close) && line_close[last_col + 1L] %in% cluster_chars) {
			last_col <- last_col + 1L
		}
		if (!.cluster_ends_line(cache$lines[hit_close$line[1]], last_col)) return(TRUE)
		pad <- nchar(ann$prefix_cont[row])
		before <- line_close[seq_along(line_close) > pad & seq_along(line_close) < hit_close$col[1]]
		if (!any(stringr::str_detect(before, "^[\\p{L}\\p{N}]$"))) return(TRUE)
		line_open <- helper_text_graphemes_split(cache$lines[hit_open$line[1]])
		first_col <- hit_open$col[1]
		while (first_col > 1L && line_open[first_col - 1L] %in% cluster_chars) first_col <- first_col - 1L
		lead <- line_open[seq_along(line_open) > pad & seq_along(line_open) < first_col]
		!all(stringr::str_detect(lead, "^\\s$"))
	}, logical(1))
}

# The splits that stay, applied again to the frame without any split.
.seam_splits_rebuild <- function(ann_base, mm_matches_base, done, no_fold = NULL) {
	for (i in seq_len(if (is.null(done)) 0L else nrow(done))) {
		opening <- mm_matches_base[mm_matches_base$layer_row == done$layer_row[i] &
		                           mm_matches_base$char == done$char[i] &
		                           mm_matches_base$layer_occurrence == done$layer_close[i] + 1L, , drop = FALSE]
		if (nrow(opening) == 0) next
		split <- data.frame(row = opening$main_row[1], char = done$char[i],
		                    occurrence = opening$main_occurrence[1], layer_row = done$layer_row[i],
		                    layer_close = done$layer_close[i], stringsAsFactors = FALSE)
		applied <- .seam_split_apply(ann_base, mm_matches_base, no_fold, split)
		if (is.null(applied)) next
		ann_base <- applied$ann
		mm_matches_base <- applied$mm
		no_fold <- applied$no_fold
	}
	list(ann = ann_base, mm = mm_matches_base, no_fold = no_fold)
}

# Running per-character counts in original order, without the factor and
# data.frame overhead of stats::ave.
.running_occurrence <- function(chars) {
	group <- match(chars, unique(chars))
	occurrence <- integer(length(group))
	occurrence[order(group, seq_along(group))] <- sequence(tabulate(group))
	occurrence
}

.SYMBOL_POSITIONS_CACHE <- new.env(parent = emptyenv(), hash = TRUE)

symbol_positions_in_text <- function(text, char_vector) {
	key <- paste0(text, "\u0001", paste(char_vector, collapse = ""))
	remember <- .memo_key_fits(key)
	if (remember) {
		cached <- .SYMBOL_POSITIONS_CACHE[[key]]
		if (!is.null(cached)) return(cached)
	}
	graphemes <- helper_text_graphemes_split(text)
	hits <- which(graphemes %in% char_vector)
	result <- if (length(hits) == 0) {
		data.frame(char = character(0), occurrence = integer(0),
		           index = integer(0))
	} else {
		chars <- graphemes[hits]
		data.frame(char = chars,
		           occurrence = .running_occurrence(chars),
		           index = hits)
	}
	if (!remember) return(result)
	if (length(.SYMBOL_POSITIONS_CACHE) > 100000L) {
		rm(list = ls(.SYMBOL_POSITIONS_CACHE, all.names = TRUE),
		   envir = .SYMBOL_POSITIONS_CACHE)
	}
	.SYMBOL_POSITIONS_CACHE[[key]] <- result
	result
}

# Two-branch filler autodetect (same logic as fixed act code):
# - always: arrow pattern at segment end -> stem char
# - phase_chars = TRUE (multimodal): trailing Mondada phase chars . , -
detect_bracket_filler_new <- function(bracket_content, default_filler,
                                      phase_chars = FALSE) {
	if (is.na(default_filler) || default_filler == "") default_filler <- " "
	if (is.na(bracket_content) || nchar(bracket_content) < 3) return(default_filler)
	inner <- substr(bracket_content, 2L, nchar(bracket_content) - 1L)
	if (nchar(inner) == 0) return(default_filler)
	arrow_match <- stringr::str_match(inner, "([-=])\\1*>+$")
	if (!is.na(arrow_match[1, 1])) return(arrow_match[1, 2])
	if (phase_chars) {
		phase_match <- stringr::str_match(inner, "([.,-])\\1*$")
		if (!is.na(phase_match[1, 1])) return(phase_match[1, 2])
	}
	default_filler
}

# ======================================================================
# ==== source module: prepare_annotations.R ====

# ===== ANNOTATION PREPARATION (ported from act:::.docx_prerender_prep) =====
# Builds the engine's ann frame from an act::transcript and a resolved layout (.style_layout).
# Deliberately OMITS from the legacy prep: legacy .align_brackets() /
# .align_layers() calls, the leading-space cleanup (both replaced by the
# engine) and the translation indent (moved into the engine, computed
# against the RENDERED main line). Everything else is a faithful copy.

prepare_annotations_new <- function(t, l, layout_mode = "gat",
                                    fig_replace = TRUE,
                                    fig_zero = "name",
                                    fig_tier_regex = getOption("act.tier.stills.name.regex", "^stills(#|$)"),
                                    main_tier_names = NULL,
                                    align_chars = NULL,
                                    align_modes = NULL,
                                    number_width_min = 0L,
                                    mm_tier_regex = getOption("act.tier.multimodal.name.regex", "#mm[0-9]*$"),
                                    arrow_startsec = NA_real_,
                                    arrow_endsec = NA_real_,
                                    arrow_tier = NA_character_,
                                    table_marks_used = NULL) {
	ann <- t@annotations
	ann$tierName <- as.character(ann$tierName)

	# ===== MAIN TIERS =====
	# Precedence: explicit parameter > styles table > standalone default.
	# A styles table only counts as a source of the main flag when at least
	# one of its rows sets is.main.tier TRUE. Otherwise every tier is a
	# main tier, minus the rows a style row explicitly marks FALSE - inert
	# and correct for purely verbal corpora (user decision 2026-08-18,
	# PLAN_alignment_main_tier).
	styles_user <- l[["docx.styles.user"]]
	styles_have_main <- !is.null(styles_user) && nrow(styles_user) > 0 &&
		!is.null(styles_user$is.main.tier) &&
		any(styles_user$is.main.tier %in% TRUE)
	if (!is.null(main_tier_names)) {
		ann$format.is.main <- ann$tierName %in% main_tier_names
	} else {
		ann$format.is.main <- !styles_have_main
		if (!is.null(styles_user) && nrow(styles_user) > 0) {
			ann$format.style.matched <- FALSE
			# asked from the bottom: the last matching row wins, as in get_style_user()
			for (row_idx in rev(seq_len(nrow(styles_user)))) {
				style_row <- styles_user[row_idx, ]
				matched <- rep(FALSE, nrow(ann))
				if (!is.na(style_row$match.regex)) {
					matched <- matched | grepl(style_row$match.regex, ann$tierName, perl = TRUE)
				}
				unset <- !ann$format.style.matched & matched
				ann$format.style.matched[unset] <- TRUE
				if (!is.null(style_row$is.main.tier)) {
					is_main_value <- as.logical(style_row$is.main.tier)
					if (!is.na(is_main_value)) {
						ann$format.is.main[unset] <- is_main_value
					}
				}
			}
			ann$format.style.matched <- NULL
		}
	}

	# ===== START OF THE NUMBERING =====
	ann <- .number_start_split(ann)
	ann <- .table_mark_split(ann, table_marks_used)
	table_marks <- attr(ann, "table_marks")

	# ===== SORT: time + tier order =====
	tier_order <- match(ann$tierName, t@tiers$name)
	tier_order[is.na(tier_order)] <- 999L
	ann <- ann[order(ann$startsec, tier_order), ]

	# ===== PREFIX PARTS =====
	space_width <- l[["spacesbefore"]]
	# ===== HIT ARROW =====
	# EVERY line gets room for the arrow, so the hit line stays in its
	# column also when the layout reserves no spaces before the number.
	# The arrow itself is written into the finished plan (.layout_arrow_apply):
	# only there is known which printed line holds the hit once turns are merged
	arrow_wanted <- length(arrow_startsec) == 1 && length(arrow_endsec) == 1 &&
		!is.na(arrow_startsec) && !is.na(arrow_endsec) &&
		length(l[["arrow.shape"]]) == 1 && !is.na(l[["arrow.shape"]]) && nzchar(l[["arrow.shape"]])
	if (arrow_wanted) space_width <- max(space_width, nchar(l[["arrow.shape"]]) + 1L)
	ann$spacebefore <- strrep(" ", space_width)

	style_default_name <- .layout_style_base_get(l, "transcript.default")$docx.template.name
	ann$format.show            <- TRUE
	ann$format.style           <- style_default_name
	ann$format.line.nr.show    <- isTRUE(l[["line.nr.show"]])
	# known main tiers: layer rows take no number of their own unless a
	# style row asks for it (without a styles table they counted 01, 03, 04)
	if (!is.null(main_tier_names)) ann$format.line.nr.show[!ann$format.is.main] <- FALSE
	ann$format.acronym.show    <- TRUE
	ann$format.acronym.case    <- NA_character_
	ann$format.acronym.search  <- NA_character_
	ann$format.acronym.replace <- NA_character_
	ann$format.acronym.extract <- NA_character_
	ann$format.acronym.width   <- 0L
	ann$format.acronym.ending  <- NA_character_
	ann$format.space.after     <- NA_character_
	ann$format.content.wrap    <- TRUE
	ann$format.filler.inside   <- NA_character_
	ann$format.align.char      <- NA_character_
	ann$format.align.mode      <- NA_character_
	ann$format.content.indent  <- NA_character_
	ann$format.indent.skip     <- NA_character_
	ann$format.align.arrow     <- NA_character_
	ann$format.join            <- FALSE
	ann$format.join.separator  <- NA_character_
	ann$format.rectangle      <- 0L

	for (tier_name in unique(ann$tierName)) {
		format_tier <- get_style_user(l, name = tier_name)
		rows <- which(ann$tierName == tier_name)
		if (!is.na(format_tier$show))               ann$format.show[rows]            <- format_tier$show
		if (!is.na(format_tier$line.nr.show))       ann$format.line.nr.show[rows]    <- format_tier$line.nr.show
		if (!is.na(format_tier$acronym.show))       ann$format.acronym.show[rows]    <- format_tier$acronym.show
		if (!is.na(format_tier$docx.template.name)) ann$format.style[rows]           <- format_tier$docx.template.name
		if (!is.na(format_tier$acronym.case))       ann$format.acronym.case[rows]    <- format_tier$acronym.case
		if (!is.na(format_tier$acronym.search))     ann$format.acronym.search[rows]  <- format_tier$acronym.search
		if (!is.na(format_tier$acronym.replace))    ann$format.acronym.replace[rows] <- format_tier$acronym.replace
		if (!is.null(format_tier$acronym.extract) &&
		    !is.na(format_tier$acronym.extract))    ann$format.acronym.extract[rows] <- format_tier$acronym.extract
		if (!is.na(format_tier$acronym.width))      ann$format.acronym.width[rows]   <- format_tier$acronym.width
		if (!is.na(format_tier$acronym.ending))     ann$format.acronym.ending[rows]  <- format_tier$acronym.ending
		if (!is.na(format_tier$space.after))        ann$format.space.after[rows]     <- format_tier$space.after
		if (!is.na(format_tier$content.wrap))       ann$format.content.wrap[rows]    <- format_tier$content.wrap
		if (!is.na(format_tier$content.indent.align.filler.inside)) ann$format.filler.inside[rows] <- format_tier$content.indent.align.filler.inside
		if (!is.na(format_tier$content.indent.align.char)) ann$format.align.char[rows] <- format_tier$content.indent.align.char
		if (!is.na(format_tier$content.indent.align.mode)) ann$format.align.mode[rows] <- format_tier$content.indent.align.mode
		if (!is.na(format_tier$content.indent))     ann$format.content.indent[rows]  <- format_tier$content.indent
		if (!is.na(format_tier$content.indent.text.skip)) ann$format.indent.skip[rows] <- format_tier$content.indent.text.skip
		if (!is.null(format_tier$content.indent.align.arrow) &&
		    !is.na(format_tier$content.indent.align.arrow)) {
			ann$format.align.arrow[rows] <- format_tier$content.indent.align.arrow
		}
		if (isTRUE(format_tier$content.join)) ann$format.join[rows] <- TRUE
		if (!is.null(format_tier$content.join.separator) && !is.na(format_tier$content.join.separator))
			ann$format.join.separator[rows] <- format_tier$content.join.separator
		if (!is.null(format_tier$content.rectangle) && isTRUE(format_tier$content.rectangle > 0))
			ann$format.rectangle[rows] <- as.integer(format_tier$content.rectangle)
	}

	# a profile that shows no acronyms at all: no tier style can bring them back
	if (!is.null(.layout_style(l)) && !isTRUE(.layout_style(l)$acronym$show)) {
		ann$format.acronym.show <- FALSE
	}

	# Explicit anchor characters win over the styles table, per tier. The
	# other tiers keep whatever the styles table said.
	align_from_param <- rep(FALSE, nrow(ann))
	if (!is.null(align_chars) && length(align_chars) > 0 &&
	    !is.null(names(align_chars))) {
		idx <- match(ann$tierName, names(align_chars))
		hit <- which(!is.na(idx) & !is.na(align_chars[idx]) &
		             nzchar(align_chars[idx]))
		if (length(hit) > 0) {
			ann$format.align.char[hit]     <- unname(align_chars[idx[hit]])
			ann$format.content.indent[hit] <- "align"
			ann$format.align.mode[hit]     <- ifelse(
				is.na(ann$format.align.mode[hit]), "bracket",
				ann$format.align.mode[hit])
			align_from_param[hit] <- TRUE
		}
	}
	if (!is.null(align_modes) && length(align_modes) > 0 &&
	    !is.null(names(align_modes))) {
		mode_idx <- match(ann$tierName, names(align_modes))
		mode_hit <- which(!is.na(mode_idx) & !is.na(align_modes[mode_idx]) &
		                  nzchar(align_modes[mode_idx]))
		if (length(mode_hit) > 0) {
			ann$format.align.mode[mode_hit] <- unname(align_modes[mode_idx[mode_hit]])
		}
	}

	# in front of the mark for the start of the numbering no line is numbered
	ann$format.line.nr.show[ann$format.before.numbering] <- FALSE

	# ===== LINE NUMBERS =====
	ann$line <- ""
	numbered_rows <- which(ann$format.line.nr.show == TRUE)
	if (length(numbered_rows) > 0) {
		nums <- as.character(seq_along(numbered_rows))
		nums[seq_len(min(length(nums), 9))] <- stringr::str_pad(
			nums[seq_len(min(length(nums), 9))], width = 2, side = "left", pad = "0")
		ann$line[numbered_rows] <- nums
	}

	# ===== SPEAKER ACRONYMS =====
	ann$speaker <- ann$tierName
	trppauses_pos <- stringr::str_detect(ann$content, options()$act.pauseIdentifierGATRegEx)
	trppauses_pos[is.na(trppauses_pos)] <- FALSE
	# A pause stays a pause when annotation symbols stand in it ("(0.2)+(0.3)"):
	# the plain pattern above took such a line for talk and gave it the
	# speaker's sigle (user rule 2026-12-01).
	pause_marks <- unique(unlist(strsplit(
		ann$format.align.char[!is.na(ann$format.align.char)], "")))
	# the layout marks (line break, keep together, rectangle) are no talk
	pause_text <- ann$content
	for (control_char in c(getOption("act.layout.linebreak.char", HARD_BREAK_CHAR),
	                       HARD_BREAK_CHAR,
	                       getOption("act.layout.keeptogether.char", "\u203f"))) {
		if (nzchar(control_char)) {
			pause_text <- stringr::str_replace_all(pause_text,
				stringr::fixed(control_char), "")
		}
	}
	rectangle_mark <- getOption("act.layout.rectangle.char", "\u25ad")
	if (nzchar(rectangle_mark)) {
		pause_text <- stringr::str_replace_all(pause_text,
			paste0("\\Q", rectangle_mark, "\\E[0-9]*"), "")
	}
	marked_pause <- ann$format.is.main & !is.na(pause_text) &
		nzchar(stringr::str_trim(pause_text)) &
		vapply(pause_text, .is_pause_only_content, logical(1),
		       anchor_char_set = pause_marks, USE.NAMES = FALSE)
	marked_pause[is.na(marked_pause)] <- FALSE
	trppauses_pos <- trppauses_pos | marked_pause
	if (length(trppauses_pos) > 0) {
		ann$speaker[trppauses_pos] <- "%TRPPAUSE%$(\u00a7($&\u00a7%/%"
	}

	is_main_tier <- ann$format.is.main
	last_main_speaker <- ""
	current_main_speaker <- ""
	ann$speaker_base <- ""
	ann_prev_main_speaker <- character(nrow(ann))
	for (i in seq_len(nrow(ann))) {
		ann_prev_main_speaker[i] <- last_main_speaker
		if (is_main_tier[i]) {
			current_main_speaker <- ann$tierName[i]
			if (trppauses_pos[i]) {
				last_main_speaker <- ""
			} else {
				last_main_speaker <- current_main_speaker
			}
		}
		ann$speaker_base[i] <- current_main_speaker
	}
	sameSpeaker_pos <- tolower(ann_prev_main_speaker) == tolower(ann$speaker_base) & is_main_tier
	# the row after a table names its speaker again
	sameSpeaker_pos[ann$format.table.break %in% TRUE] <- FALSE
	if (isTRUE(l[["speaker.repeat"]])) {
		sameSpeaker_pos <- rep(FALSE, length(sameSpeaker_pos))
	}
	ann$speaker[sameSpeaker_pos] <- ""
	included_speakers_pos <- !sameSpeaker_pos
	if (length(trppauses_pos) > 0) {
		ann$speaker[trppauses_pos] <- ""
		included_speakers_pos[which(trppauses_pos)] <- FALSE
	}

	# the place of a person in the file: the first of its tiers in the tier
	# order (P19, line order "person")
	tier_person <- unique(tolower(sub("#.*$", "", as.character(t@tiers$name))))
	ann_person <- tolower(sub("#.*$", "", ann$tierName))
	ann$person_rank <- match(ann_person, tier_person)
	ann$person_rank[is.na(ann$person_rank)] <- length(tier_person) + 1L

	profile <- .layout_style(l)
	for (i in which(included_speakers_pos)) {
		ann$speaker[i] <- .layout_profile_acronym(profile, ann, i)
	}
	acronym_core <- vapply(seq_len(nrow(ann)), function(i) {
		.layout_profile_acronym(profile, ann, i, text = ann$tierName[i], ending = FALSE)
	}, character(1))
	acronym_same <- .layout_acronym_same(acronym_core, ann, ann_person, profile,
	                                     file_tiers = as.character(t@tiers$name))

	text_body_width_speaker <- nchar(l[["speaker.ending"]])
	if (any(included_speakers_pos)) {
		text_body_width_speaker <- max(nchar(ann$speaker[included_speakers_pos]))
	}
	ann$speaker <- stringr::str_pad(ann$speaker, width = text_body_width_speaker,
	                                side = "right", pad = " ")

	# ===== LINE NUMBER + ACRONYM PADDING, PREFIX =====
	any_line_nr_shown <- any(ann$format.line.nr.show)
	line_nr_width <- if (any_line_nr_shown && any(ann$line != "")) {
		max(nchar(ann$line[ann$line != ""]))
	} else {
		0
	}
	# score mode numbers PRINTED lines, which can outnumber the annotations
	# the width above is derived from; the caller passes the digit count it
	# found after a first rendering and the slot is widened before wrapping
	if (any_line_nr_shown) line_nr_width <- max(line_nr_width, number_width_min)
	# shorter numbers are filled with spaces BEHIND them, so the speaker
	# column stays straight from line 100 on (user decision 2026-10-05)
	ann$format.line.nr <- ifelse(ann$format.line.nr.show,
	                             stringr::str_pad(ann$line, width = line_nr_width, side = "right", pad = " "),
	                             strrep(" ", line_nr_width))
	if (identical(layout_mode, "mondada")) {
		# Score mode numbers per PRINTED verbal line (apply_score_line_numbers
		# writes into this slot after rendering); the per-annotation numbers
		# would be misleading, so the slot stays blank at prep time.
		ann$format.line.nr <- strrep(" ", line_nr_width)
		ann$line <- ""
	}
	ann$format.acronym <- ifelse(ann$format.acronym.show & !sameSpeaker_pos,
	                             ann$speaker,
	                             strrep(" ", text_body_width_speaker))
	line_sep <- if (line_nr_width > 0) " " else ""
	ann$format.prefix <- paste0(ann$spacebefore, ann$format.line.nr, line_sep,
	                            ann$format.acronym)

	# ===== BLOCK SPACE (space.after) =====
	ann$format.insert.space.after <- FALSE
	visible_rows <- which(ann$format.show)
	if (length(visible_rows) > 0) {
		for (vi in seq_along(visible_rows)) {
			i <- visible_rows[vi]
			space_after_val <- ann$format.space.after[i]
			if (is.na(space_after_val) || space_after_val == "no") next
			if (space_after_val == "always") {
				ann$format.insert.space.after[i] <- TRUE
			} else if (space_after_val == "block") {
				if (vi == length(visible_rows)) {
					ann$format.insert.space.after[i] <- TRUE
				} else {
					i_next <- visible_rows[vi + 1]
					if (ann$format.is.main[i_next]) {
						ann$format.insert.space.after[i] <- TRUE
					}
				}
			}
		}
	}

	# ===== CONTENT =====
	ann$content_render <- ifelse(ann$format.is.main,
	                             stringr::str_trim(ann$content), ann$content)
	ann$content_render <- stringr::str_replace_all(ann$content_render, "\\r?\n", "")
	# the engine counts a tab as one column, Word and txt jump to a tab stop;
	# the print has blanks only (user 08.12.2026)
	ann$content_render <- stringr::str_replace_all(ann$content_render, "\t", " ")
	linebreak_char <- getOption("act.layout.linebreak.char", HARD_BREAK_CHAR)
	if (!identical(linebreak_char, HARD_BREAK_CHAR) && nzchar(linebreak_char)) {
		ann$content_render <- stringr::str_replace_all(ann$content_render,
			stringr::fixed(linebreak_char), HARD_BREAK_CHAR)
	}
	keep_char <- getOption("act.layout.keeptogether.char", "\u203f")
	if (nzchar(keep_char)) {
		keep_quoted <- paste0("\\Q", keep_char, "\\E")
		ann$content_render <- stringr::str_replace_all(ann$content_render,
			paste0(" +", keep_quoted, " *|", keep_quoted, " +"),
			KEEP_TOGETHER_CHAR)
		ann$content_render <- stringr::str_replace_all(ann$content_render,
			stringr::fixed(keep_char), "")
	}
	# The rectangle marker and its number are stripped BEFORE any width or
	# anchor is computed - they must never occupy a column. The stripped
	# positions are kept so the engine frame can resolve them to their
	# symbol segments once the anchor characters are final.
	rectangle_char <- getOption("act.layout.rectangle.char", "\u25ad")
	ann$rect_marks <- rep(list(NULL), nrow(ann))
	ann$rect_sign_lines <- rep(NA_integer_, nrow(ann))
	ann$rect_sign_word <- rep(0L, nrow(ann))
	if (nzchar(rectangle_char)) {
		has_marker <- stringr::str_detect(ann$content_render,
			stringr::fixed(rectangle_char))
		has_marker[is.na(has_marker)] <- FALSE
		for (i in which(has_marker)) {
			stripped <- .strip_rectangle_marks(ann$content_render[i],
				rectangle_char)
			ann$content_render[i] <- stripped$content
			ann$rect_marks[[i]] <- stripped$marks
			asked <- .rectangle_sign_asked(stripped$content, stripped$marks)
			ann$rect_sign_lines[i] <- asked$lines
			ann$rect_sign_word[i] <- asked$word
		}
	}

	# ===== FIGURES: still id -> "#<number>" =====
	# The number is the trailing digit group of the still id, kept EXACTLY
	# as annotated including a leading zero (207_021_01 -> #01, user rule
	# 2026-08-14); rows without digits get a sequential fallback.
	# The "#" then anchors under the main's "#" via the point alignment.
	if (isTRUE(fig_replace)) {
		figure_mark <- getOption("act.layout.figure.char", "#")
		fig_rows <- which(stringr::str_detect(ann$tierName, fig_tier_regex))
		fig_counter <- 0L
		for (i in fig_rows) {
			fig_counter <- fig_counter + 1L
			id_digits <- stringr::str_extract(
				stringr::str_trim(ann$content_render[i]), "[0-9]+$")
			number <- if (!is.na(id_digits)) id_digits else as.character(fig_counter)
			# leading zero of the figure number (profile field fig.zero, user 23.12.2026): "two" always two
			# digits, "none" no leading zero, "name" the digits as the still id has them
			if (!identical(fig_zero, "name")) {
				number <- stringr::str_remove(number, "^0+(?=[0-9])")
				if (!identical(fig_zero, "none")) number <- stringr::str_pad(number, 2L, pad = "0")
			}
			ann$content_render[i] <- paste0(figure_mark, number)
		}
	}

	# ===== PER-ROW LINE-NR WIDTH FOR NON-MAIN ROWS =====
	if (any(!ann$format.is.main)) {
		for (i in which(!ann$format.is.main)) {
			main_candidates <- which(ann$format.is.main[seq_len(i)])
			if (length(main_candidates) == 0) next
			main_idx <- max(main_candidates)
			main_line_width <- if (nzchar(ann$line[main_idx])) nchar(ann$format.line.nr[main_idx]) else 0L
			if (main_line_width <= 0 || main_line_width == nchar(ann$format.line.nr[i])) next
			ann$format.line.nr[i] <- strrep(" ", main_line_width)
			ann$format.prefix[i]  <- paste0(ann$spacebefore[i], ann$format.line.nr[i],
			                                line_sep, ann$format.acronym[i])
		}
	}

	# ===== CONTENT INDENT "none": minimal prefix =====
	if (any(!ann$format.is.main)) {
		for (i in which(!ann$format.is.main)) {
			if (identical(ann$format.content.indent[i], "none")) {
				none_prefix_parts <- character(0)
				if (ann$format.line.nr.show[i] && ann$line[i] != "") {
					none_prefix_parts <- c(none_prefix_parts, ann$line[i])
				}
				if (ann$format.acronym.show[i] && !sameSpeaker_pos[i]) {
					none_prefix_parts <- c(none_prefix_parts,
					                       stringr::str_trim(ann$speaker[i]))
				}
				ann$format.prefix[i] <- if (length(none_prefix_parts) > 0) {
					paste0(paste(none_prefix_parts, collapse = ""), " ")
				} else {
					""
				}
			}
		}
	}

	# ===== ENGINE FRAME =====
	# transcript.width is the TOTAL width of the printed transcript: the
	# prefix column (line number + sigle) lies INSIDE it, the wrap edge and
	# the page edge are the same value (user decision 2026-08-17).
	engine_width <- if (is.na(l[["transcript.width"]]) || l[["transcript.width"]] == -1) {
		Inf
	} else {
		max(20L, l[["transcript.width"]])
	}

	# Catch-all multimodal tiers (#mm, #mm1, #mm2, ...) carry symbols of
	# SEVERAL sets (e.g. "+&" when two participants act together), so their
	# style row defines no align chars of its own. They anchor on the union
	# of every align char defined for the other multimodal styles.
	align_char_union <- paste(unique(unlist(strsplit(
		ann$format.align.char[!is.na(ann$format.align.char)], ""))),
		collapse = "")
	# The derivation also fires on the parameter path (align chars given
	# without a styles table) so callers need not know the union rule.
	param_align_active <- any(align_from_param)
	derive_rows <- (identical_chr(ann$format.content.indent, "align") |
			(param_align_active & is.na(ann$format.content.indent))) &
		is.na(ann$format.align.char) & nzchar(align_char_union) &
		stringr::str_detect(ann$tierName, mm_tier_regex)
	ann$format.align.char[derive_rows] <- align_char_union
	ann$format.content.indent[derive_rows] <- "align"
	ann$format.align.mode[derive_rows] <-
		ifelse(is.na(ann$format.align.mode[derive_rows]), "bracket",
		       ann$format.align.mode[derive_rows])
	if (param_align_active) {
		align_from_param <- align_from_param | derive_rows
	}

	# Filler default (user rule 2026-08-19): verbal brackets keep the
	# space; symbol spans of parameter or union tiers fill with "-" unless
	# the styles table said otherwise. Everything else keeps the old
	# space default.
	na_filler <- is.na(ann$format.filler.inside)
	ann$format.filler.inside[na_filler & align_from_param] <- "-"
	ann$format.filler.inside[is.na(ann$format.filler.inside)] <- " "

	# profiles carry no skip pattern of their own: what the indent "text"
	# jumps over is fixed, plus whatever symbols this transcript anchors on
	text_rows <- identical_chr(ann$format.content.indent, "text") & is.na(ann$format.indent.skip)
	ann$format.indent.skip[text_rows] <- .layout_indent_text_skip(align_char_union)

	block_height <- profile$advanced$block.height
	ann$rect_directives <- rep(list(NULL), nrow(ann))
	for (i in seq_len(nrow(ann))) {
		marks <- ann$rect_marks[[i]]
		if (is.null(marks) || nrow(marks) == 0) next
		align_chars_i <- ann$format.align.char[i]
		if (is.na(align_chars_i) || !nzchar(align_chars_i)) next
		ann$rect_directives[i] <- list(.resolve_rectangle_marks(
			ann$content_render[i], marks, align_chars_i,
			block_height))
	}

	# A space directly after the leading annotation symbol is dropped in
	# layer content - the symbol sits glued to its description (user
	# comment 206_003 K1, 2026-08-17).
	for (i in which(!ann$format.is.main & !is.na(ann$format.align.char))) {
		chars <- strsplit(ann$format.align.char[i], "")[[1]]
		g <- helper_text_graphemes_split(ann$content_render[i])
		if (length(g) >= 3 && g[1] %in% chars && g[2] == " ") {
			ann$content_render[i] <- paste(g[-2], collapse = "")
		}
	}

	bracket_marks <- setdiff(unique(unlist(strsplit(paste(align_char_union, collapse = ""), ""))), c("[", "]", " ", ""))
	if (length(bracket_marks) > 0L) {
		mark_class <- paste0("[", paste0("\\Q", bracket_marks, "\\E", collapse = ""), "]+")
		main_rows <- which(ann$format.is.main & !is.na(ann$content_render))
		ann$content_render[main_rows] <- stringr::str_replace_all(ann$content_render[main_rows],
			paste0("(\\]+)(", mark_class, ")(?= |$)"), "\\2\\1")
		ann$content_render[main_rows] <- stringr::str_replace_all(ann$content_render[main_rows],
			paste0("(?<=^| )(", mark_class, ")(\\[+)"), "\\2\\1")
	}
	if (length(bracket_marks) > 0L) {
		one_mark <- paste0("[", paste0("\\Q", bracket_marks, "\\E", collapse = ""), "]")
		layer_rows <- which(!ann$format.is.main & !is.na(ann$content_render))
		ann$content_render[layer_rows] <- stringr::str_replace(ann$content_render[layer_rows],
			paste0("(?<=[\\p{L}\\p{N}]) +(?=", one_mark, "$)"), "")
		ann$content_render[layer_rows] <- stringr::str_replace(ann$content_render[layer_rows],
			paste0("(?<=^", one_mark, ") +(?=[\\p{L}\\p{N}])"), "")
	}
	engine_ann <- data.frame(
		annotationID  = if (!is.null(ann$annotationID)) ann$annotationID else NA_integer_,
		tierName      = ann$tierName,
		content       = ann$content_render,
		startsec      = ann$startsec,
		endsec        = ann$endsec,
		is_main       = ann$format.is.main,
		line_number   = ifelse(nzchar(ann$line), ann$line, NA_character_),
		prefix_first  = ann$format.prefix,
		prefix_cont   = strrep(" ", nchar(ann$format.prefix)),
		wrap          = ann$format.content.wrap,
		align_chars   = ifelse(identical_chr(ann$format.content.indent, "align"),
		                       ann$format.align.char, NA_character_),
		align_mode    = ifelse(identical_chr(ann$format.content.indent, "align"),
		                       ann$format.align.mode, NA_character_),
		filler_inside = ann$format.filler.inside,
		indent_mode   = ann$format.content.indent,
		indent_skip   = ann$format.indent.skip,
		join          = ann$format.join,
		join_separator = ann$format.join.separator,
		plain_rectangle = ann$format.rectangle,
		rect_sign_lines = ann$rect_sign_lines,
		rect_sign_word = ann$rect_sign_word,
		show          = ann$format.show,
		space_after   = ann$format.insert.space.after,
		style         = ann$format.style,
		number_lines  = ann$format.line.nr.show & ann$format.is.main,
		number_start_extra = ann$format.number.start.extra,
		table_break   = ann$format.table.break,
		sigle         = ifelse(ann$format.is.main, ann$format.acronym, NA_character_),
		sigle_start   = nchar(ann$spacebefore) + nchar(ann$format.line.nr) +
			nchar(line_sep) + 1L,
		pause_only    = ann$format.is.main & trppauses_pos,
		person_rank   = ann$person_rank
	)
	engine_ann$rect_directives <- ann$rect_directives

	arrow_modes <- ann$format.align.arrow[!is.na(ann$format.align.arrow)]
	arrow_mode <- if (length(arrow_modes) > 0 && arrow_modes[1] == "space") "space" else "stem"

	list(
		engine_ann    = engine_ann,
		engine_width  = engine_width,
		arrow_mode    = arrow_mode,
		number_offset = space_width,
		arrow_field   = if (arrow_wanted) stringr::str_pad(l[["arrow.shape"]], width = space_width,
		                                                   side = "right", pad = " ") else NULL,
		number_width  = max(2L, line_nr_width),
		acronym_same  = acronym_same,
		table_marks   = table_marks
	)
}

identical_chr <- function(x, value) {
	!is.na(x) & x == value
}

# Acronym of annotation row i when the layout comes from a style profile:
# the values of the tier style, and where it leaves one open, the profile.
.layout_profile_acronym <- function(profile, ann, i, text = ann$speaker[i], ending = TRUE,
                                    width_profile = profile$acronym$width) {
	a <- profile$acronym
	case <- switch(as.character(ann$format.acronym.case[i]),
	               tolower = "lower", toupper = "upper", capitalize = "capitalize", a$case)
	own_search <- !is.na(ann$format.acronym.search[i])
	width <- ann$format.acronym.width[i]
	.style_acronym_text(
		text,
		case    = case,
		search  = if (own_search) ann$format.acronym.search[i] else a$search,
		replace = if (own_search) { if (is.na(ann$format.acronym.replace[i])) "" else ann$format.acronym.replace[i] } else a$replace,
		extract = if (is.na(ann$format.acronym.extract[i])) a$extract else ann$format.acronym.extract[i],
		width   = if (is.na(width) || width == 0) width_profile else width,
		ending  = if (!isTRUE(ending)) "" else if (is.na(ann$format.acronym.ending[i])) a$ending else ann$format.acronym.ending[i])
}

# Persons that print the same acronym (case aside; user decision 08.12.2026:
# the acronyms stay as the profile makes them, only a warning names them).
# Persons in the order of the file; a person's acronym is the one of its
# first main row with a label, else of its first row with one. Rows that
# print no acronym take no part. One sentence per acronym.
.layout_acronym_same <- function(core, ann, person, profile, file_tiers = character(0)) {
	tier_names <- ann$tierName
	is_main <- ann$format.is.main
	person_rank <- ann$person_rank
	labelled <- which(ann$format.acronym.show %in% TRUE)
	if (length(labelled) == 0) return(character(0))
	persons <- unique(person[labelled][order(person_rank[labelled], labelled)])
	first <- vapply(persons, function(p) {
		at <- labelled[person[labelled] == p]
		own <- at[is_main[at] %in% TRUE]
		if (length(own) > 0) own[1] else at[1]
	}, integer(1))
	# the warning names a person by its own tier, also when only its layer
	# lines are printed (212_001: StuF1, not stuf1)
	own_tiers <- file_tiers[!grepl("#", file_tiers, fixed = TRUE)]
	names_shown <- own_tiers[match(persons, tolower(own_tiers))]
	names_shown[is.na(names_shown)] <- sub("#.*$", "", tier_names[first])[is.na(names_shown)]
	acronyms <- core[first]
	key <- tolower(acronyms)
	same <- unique(key[duplicated(key) & nzchar(key)])
	out <- vapply(same, function(k) {
		at <- which(key == k)
		paste0("Same acronym '", acronyms[at[1]], "' for ", paste(names_shown[at], collapse = ", "))
	}, character(1), USE.NAMES = FALSE)
	# what to change and where (user 08.12.2026): the caller words it, act
	# gives the profile width that separates the persons
	width_now <- as.integer(profile$acronym$width)
	attr(out, "width") <- vapply(same, function(k) {
		.layout_acronym_width_needed(first[key == k], ann, profile, width_now)
	}, integer(1), USE.NAMES = FALSE)
	attr(out, "width_now") <- width_now
	attr(out, "profile") <- if (is.null(profile$id)) profile$label else profile$id
	out
}

# The smallest width of the profile at which these rows print different
# acronyms. NA when the profile sets no width, when a row has a width of its
# own (the profile does not reach it) or when no width separates them.
.layout_acronym_width_needed <- function(rows, ann, profile, width_now) {
	if (is.na(width_now) || width_now <= 0) return(NA_integer_)
	own <- ann$format.acronym.width[rows]
	if (any(!is.na(own) & own != 0)) return(NA_integer_)
	longest <- max(nchar(ann$tierName[rows]))
	if (width_now >= longest) return(NA_integer_)
	for (width in seq(width_now + 1L, longest)) {
		cores <- vapply(rows, function(i) {
			.layout_profile_acronym(profile, ann, i, text = ann$tierName[i], ending = FALSE,
			                        width_profile = width)
		}, character(1))
		if (!anyDuplicated(tolower(cores))) return(as.integer(width))
	}
	NA_integer_
}

.layout_indent_text_skip <- function(align_chars) {
	parts <- .STYLE_INDENT_TEXT_SKIP
	chars <- strsplit(align_chars, "")[[1]]
	if (length(chars) > 0) {
		# a blank typed behind a mark does not end the head: with "% (0.6)" the
		# digits of the pause counted as talk, the pause became a boundary for
		# the translation before it and the indent stopped at "<<f>"
		# (706_002 line 23, 402_009 line 06; 14.12.2026)
		parts <- c(parts, paste0("[", paste(stringr::str_escape(chars), collapse = ""), "]\\s*"))
	}
	paste0("^(", paste(parts, collapse = "|"), ")*")
}

# ======================================================================
# ==== source module: alignment_report.R ====

# ===== ALIGNMENT REPORT =====
# Writes a plain-text report next to the exported transcript listing every
# inconsistency the alignment run detected. Findings are grouped into three
# types (user decision 2026-08-14):
#   A  the annotation needs to be changed in ELAN
#   B  technically caused by the layout (width, description length)
#   C  informational - what the engine did on its own
# Each finding shows the rendered block it occurs in, marks the spot with
# "^" and states what to do.

# Report path derived from the exported file: same folder, same base name,
# suffix "__alignment.txt" (user decision 2026-08-14). When no output file
# is written the caller has to name the report explicitly.
alignment_report_path <- function(path_output) {
	if (is.null(path_output) || is.na(path_output)) return(NULL)
	base <- tools::file_path_sans_ext(path_output)
	paste0(base, "__alignment.txt")
}

build_alignment_report <- function(result, plan, transcript_name,
                                   layout_mode, text_body_width,
                                   time_tolerance) {
	findings <- c(
		.report_findings_unmatched(result),
		.report_findings_foreign_symbol(result),
		.report_findings_spare_marks(result),
		.report_findings_merge_blocked(result),
		.report_findings_unpaired_bracket(result),
		.report_findings_empty_bracket_pair(result),
		.report_findings_cluster_split(result),
		.report_findings_number_start(result),
		.report_findings_mixed_wrap(result),
		.report_findings_degraded(result),
		.report_findings_overflow(result, text_body_width),
		.report_findings_info(result)
	)
	order_key <- vapply(findings, function(f) f$id, character(1))
	findings <- findings[order(order_key)]

	types <- substr(vapply(findings, function(f) f$id, character(1)), 1, 1)
	lines <- c(
		strrep("=", 78),
		sprintf("ALIGNMENT REPORT   %s", transcript_name),
		sprintf("Layout: %s | width: %s | simultaneity tolerance: %.2f s",
		        layout_mode,
		        if (is.finite(text_body_width)) text_body_width else "unlimited",
		        time_tolerance),
		strrep("=", 78),
		sprintf("SUMMARY   check annotation: %d   technical: %d   notes: %d",
		        sum(types == "A"), sum(types == "B"), sum(types == "C")),
		""
	)
	if (length(findings) == 0) {
		lines <- c(lines, "No inconsistencies found.", "")
		return(lines)
	}
	lines <- c(lines, .report_format_blocks(findings, result, plan))
	lines <- c(lines,
		strrep("-", 78),
		"LEGEND",
		"  A  the annotation should be corrected in ELAN",
		"  B  caused by the layout - shorten the description or widen the transcript",
		"  C  note only - what the engine did to make the alignment work",
		"")
	lines
}

# ---- finding constructors -------------------------------------------------

.report_findings_unmatched <- function(result) {
	warnings <- attr(result, "render_warnings")
	if (is.null(warnings) || length(warnings) == 0) return(list())
	out <- list()
	for (w in warnings) {
		if (!identical(w$kind, "unmatched_symbol")) next
		is_stills <- stringr::str_detect(w$tier, getOption("act.tier.stills.name.regex", "^stills(#|$)"))
		out[[length(out) + 1]] <- list(
			id = if (is_stills) "A2" else "A1",
			title = if (is_stills) {
				"Picture mark missing in the verbal line"
			} else {
				"Symbol without counterpart in the verbal line"
			},
			row = w$row, char = w$char, occurrence = w$occurrence,
			tier = w$tier, startsec = w$startsec, endsec = w$endsec,
			description = if (is_stills) {
				sprintf(paste0("The still \"%s\" carries a \"%s\" mark, but the verbal ",
				               "annotation %s\n  has no free \"%s\" at that point."),
				        .report_shorten(w$content, 40), w$char,
				        if (!is.na(w$main_tier)) w$main_tier else "(none)", w$char)
			} else {
				sprintf(paste0("The \"%s\" (occurrence %d) of \"%s\" finds no \"%s\" in the ",
				               "verbal annotation\n  %s \"%s\" (%s - %s)."),
				        w$char, w$occurrence, .report_shorten(w$content, 40), w$char,
				        if (!is.na(w$main_tier)) w$main_tier else "(none)",
				        .report_shorten(w$main_content, 40),
				        helper_time_format(w$main_startsec, format = getOption("act.time.format.transcript", "h:mm:ss.s")),
				        helper_time_format(w$main_endsec, format = getOption("act.time.format.transcript", "h:mm:ss.s")))
			},
			advice = if (is_stills) {
				paste0("Add a \"", w$char, "\" to the verbal annotation at the moment the ",
				       "still\n    was taken, or remove the surplus still.")
			} else {
				paste0("Check in ELAN: is the symbol missing in the verbal annotation, ",
				       "does\n    the layer annotation have one symbol too many, or does it ",
				       "belong to\n    a different turn?")
			})
	}
	out
}

# A symbol belonging to a DIFFERENT set turned up in this tier - typically a
# copy-paste from another participant, or a look-alike character (the
# lozenges and diamonds are hard to tell apart on screen). Such a symbol is
# never aligned, because the tier only knows its own set (2026-08-14).
.report_findings_foreign_symbol <- function(result) {
	own <- unique(unlist(lapply(result$align_chars[!is.na(result$align_chars)],
	                            function(x) strsplit(x, "")[[1]])))
	if (length(own) == 0) return(list())
	out <- list()
	for (i in seq_len(nrow(result))) {
		chars <- result$align_chars[i]
		if (is.na(chars) || nchar(chars) == 0) next
		mine <- strsplit(chars, "")[[1]]
		graphemes <- helper_text_graphemes_split(result$content[i])
		foreign <- unique(graphemes[graphemes %in% own & !(graphemes %in% mine)])
		if (length(foreign) == 0) next
		out[[length(out) + 1]] <- list(
			id = "A6", title = "Symbol of a different set in this tier",
			row = i, char = foreign[1], occurrence = 1L,
			tier = result$tierName[i],
			startsec = result$startsec[i], endsec = result$endsec[i],
			description = sprintf(paste0("This tier is annotated with \"%s\", but the ",
			                             "annotation also contains\n  \"%s\". Such a symbol ",
			                             "cannot be aligned here."),
			                      chars, paste(foreign, collapse = " ")),
			advice = paste0("Either the symbol belongs to another participant (then the ",
			                "annotation\n    belongs in that tier, or in a combined tier), ",
			                "or a look-alike\n    character was typed - check it against the ",
			                "symbol table."))
	}
	out
}

# More position marks in the verbal line than pictures annotated: every "#"
# should have its still. The opposite case (picture without mark) is A2.
.report_findings_spare_marks <- function(result) {
	picture_rows <- which(!is.na(result$align_mode) &
	                      result$align_mode == "point")
	if (length(picture_rows) == 0) return(list())
	mark <- unique(unlist(lapply(result$align_chars[picture_rows],
	                             function(x) strsplit(x, "")[[1]])))[1]
	if (is.na(mark)) return(list())
	pictures <- sum(vapply(picture_rows, function(r) {
		length(which(helper_text_graphemes_split(result$content[r]) == mark))
	}, integer(1)))
	main_rows <- which(result$is_main)
	marks <- sum(vapply(main_rows, function(r) {
		length(which(helper_text_graphemes_split(result$content[r]) == mark))
	}, integer(1)))
	if (marks <= pictures) return(list())
	list(list(
		id = "A7", title = "More position marks than pictures",
		row = main_rows[1], char = NA_character_, occurrence = NA_integer_,
		tier = result$tierName[main_rows[1]],
		startsec = result$startsec[main_rows[1]],
		endsec = result$endsec[main_rows[length(main_rows)]],
		description = sprintf(paste0("The verbal lines carry %d \"%s\" marks, but only %d ",
		                             "pictures are\n  annotated - %d mark%s without a picture."),
		                      marks, mark, pictures, marks - pictures,
		                      if (marks - pictures == 1) "" else "s"),
		advice = paste0("Either pictures are missing in the stills tier, or the surplus ",
		                "marks\n    should be removed from the verbal annotations.")))
}

.report_findings_merge_blocked <- function(result) {
	events <- attr(result, "merge_events")
	if (is.null(events) || nrow(events) == 0) return(list())
	vetoed <- if (is.null(events$vetoed)) rep(FALSE, nrow(events)) else events$vetoed
	blocked <- events[!events$merged & !vetoed &
	                  !is.na(events$time_first) &
	                  !is.na(events$time_second), , drop = FALSE]
	out <- list()
	for (k in seq_len(nrow(blocked))) {
		difference <- abs(blocked$time_second[k] - blocked$time_first[k])
		out[[length(out) + 1]] <- list(
			id = "A3",
			title = "Adjacent marks refer to different points in time",
			row = blocked$row[k], char = blocked$char[k],
			occurrence = blocked$occurrence_first[k],
			tier = result$tierName[blocked$row[k]],
			startsec = result$startsec[blocked$row[k]],
			endsec = result$endsec[blocked$row[k]],
			description = sprintf(paste0("Two \"%s\" marks stand directly next to each other, ",
			                             "but the non-verbal\n  annotations they belong to are ",
			                             "%.2f s apart. The marks were therefore\n  kept ",
			                             "separate."),
			                      blocked$char[k], difference),
			advice = paste0("Either the two annotations should share one moment (align their ",
			                "times\n    in ELAN), or the marks belong at different places in ",
			                "the verbal line."))
	}
	out
}

.report_findings_empty_bracket_pair <- function(result) {
	out <- list()
	for (i in which(result$is_main)) {
		if (is.na(result$content[i])) next
		if (!grepl("[]", result$content[i], fixed = TRUE)) next
		out[[length(out) + 1]] <- list(
			id = "A5", title = "Empty overlap bracket pair",
			row = i, char = "[", occurrence = 1L,
			tier = result$tierName[i],
			startsec = result$startsec[i], endsec = result$endsec[i],
			description = paste0("This annotation contains an empty \"[]\" - a bracket ",
			                     "pair\n  without any text between the brackets."),
			advice = paste0("Remove the empty pair in ELAN, or put the overlapping ",
			                "text\n    between the brackets."))
	}
	out
}

.report_findings_cluster_split <- function(result) {
	splits <- attr(result, "cluster_splits")
	if (is.null(splits) || nrow(splits) == 0) return(list())
	out <- list()
	for (k in seq_len(nrow(splits))) {
		row <- which(result$tierName == splits$tier[k] &
		             result$startsec <= splits$startsec[k] + 1e-6 &
		             result$endsec >= splits$endsec[k] - 1e-6)
		if (length(row) == 0) next
		row <- row[1]
		out[[length(out) + 1]] <- list(
			id = "A8", title = "Symbol cluster split across verbal lines",
			row = row, char = substr(splits$cluster[k], 1, 1), occurrence = 1L,
			tier = splits$tier[k],
			startsec = splits$startsec[k], endsec = splits$endsec[k],
			description = sprintf(paste0("The symbols \"%s\" stand side by side in this ",
			                             "annotation, but no verbal\n  annotation offers the ",
			                             "complete \"%s\" sequence at the matching time. The\n  ",
			                             "symbols were anchored one by one and may end up on ",
			                             "different lines."),
			                      splits$cluster[k], splits$cluster[k]),
			advice = paste0("Add the missing symbols to one verbal annotation in ELAN, ",
			                "or split\n    the cluster in the layer annotation."))
	}
	out
}

.report_findings_number_start <- function(result) {
	if (is.null(result$number_start_extra)) return(list())
	out <- list()
	for (row in which(result$number_start_extra %in% TRUE)) {
		out[[length(out) + 1]] <- list(
			id = "A9", title = "Second mark for the start of the numbering",
			row = row, char = NA_character_, occurrence = NA_integer_,
			tier = result$tierName[row],
			startsec = result$startsec[row], endsec = result$endsec[row],
			description = paste0("The transcript holds more than one mark for the start of ",
			                     "the line numbers.\n  The first one counts, this one was ",
			                     "ignored."),
			advice = "Remove the mark here, or the earlier one, in ELAN.")
	}
	out
}

.report_findings_unpaired_bracket <- function(result) {
	pairs <- attr(result, "bracket_pairs")
	out <- list()
	for (i in which(result$is_main)) {
		if (is.na(result$content[i])) next
		graphemes <- helper_text_graphemes_split(result$content[i])
		positions <- which(graphemes == "[")
		if (length(positions) == 0 || positions[1] > 2L) next
		matched <- if (!is.null(pairs) && nrow(pairs) > 0) {
			any(pairs$j_row == i)
		} else {
			FALSE
		}
		if (matched) next
		out[[length(out) + 1]] <- list(
			id = "A4", title = "Overlap bracket without a partner",
			row = i, char = "[", occurrence = 1L,
			tier = result$tierName[i],
			startsec = result$startsec[i], endsec = result$endsec[i],
			description = paste0("This annotation starts with \"[\", but no other speaker ",
			                     "has an\n  overlapping \"[\" at that time."),
			advice = paste0("Check the times of both annotations in ELAN, or remove the ",
			                "bracket\n    if there is no overlap."))
	}
	out
}

.report_findings_mixed_wrap <- function(result) {
	warnings <- attr(result, "render_warnings")
	if (is.null(warnings) || length(warnings) == 0) return(list())
	out <- list()
	for (w in warnings) {
		if (!identical(w$kind, "mixed_wrap")) next
		out[[length(out) + 1]] <- list(
			id = "B2", title = "Target column beyond the line width",
			row = w$row, char = w$char, occurrence = w$occurrence,
			tier = w$tier, startsec = w$startsec, endsec = w$endsec,
			description = sprintf(paste0("The \"%s\" should sit at column %d, which is beyond ",
			                             "the line width."),
			                      w$char, w$target_col),
			advice = "Enable wrapping for this tier (content.wrap) or widen the transcript.")
	}
	out
}

.report_findings_degraded <- function(result) {
	report <- attr(result, "anchor_report")
	if (is.null(report) || nrow(report) == 0) return(list())
	bad <- report[isTRUE(report$degraded) | report$degraded, , drop = FALSE]
	bad <- bad[!is.na(bad$target_col), , drop = FALSE]
	out <- list()
	for (k in seq_len(nrow(bad))) {
		out[[length(out) + 1]] <- list(
			id = "B1", title = "Symbol could not reach its target column",
			row = bad$row[k], char = bad$char[k], occurrence = bad$occurrence[k],
			tier = result$tierName[bad$row[k]],
			startsec = result$startsec[bad$row[k]],
			endsec = result$endsec[bad$row[k]],
			description = sprintf(paste0("The \"%s\" sits at column %d instead of %d - the ",
			                             "text in front of it is\n  longer than the space up ",
			                             "to the target."),
			                      bad$char[k], bad$placed_col[k], bad$target_col[k]),
			advice = "Shorten the description in ELAN, or widen the transcript.")
	}
	out
}

.report_findings_overflow <- function(result, text_body_width) {
	if (!is.finite(text_body_width)) return(list())
	out <- list()
	for (i in seq_len(nrow(result))) {
		if (!isTRUE(result$wrap[i])) next
		lines <- result$rendered_lines[[i]]
		for (line_index in seq_along(lines)) {
			line_length <- length(helper_text_graphemes_split(lines[line_index]))
			if (line_length <= text_body_width) next
			out[[length(out) + 1]] <- list(
				id = "B3", title = "Line exceeds the transcript width",
				row = i, char = NA_character_, occurrence = NA_integer_,
				line_index = line_index,
				tier = result$tierName[i],
				startsec = result$startsec[i], endsec = result$endsec[i],
				description = sprintf(paste0("This line is %d characters wide, the limit is ",
				                             "%d - a single word cannot\n  be broken."),
				                      line_length, text_body_width),
				advice = "Widen the transcript, or shorten the word in ELAN.")
		}
	}
	out
}

.report_findings_info <- function(result) {
	out <- list()
	report <- attr(result, "anchor_report")
	if (!is.null(report) && nrow(report) > 0) {
		indented <- report[report$note == "aligned_by_indent", , drop = FALSE]
		for (row in unique(indented$row)) {
			out[[length(out) + 1]] <- list(
				id = "C1", title = "Verbal line indented to reach a symbol",
				row = row, char = NA_character_, occurrence = NA_integer_,
				tier = result$tierName[row],
				startsec = result$startsec[row], endsec = result$endsec[row],
				description = paste0("A symbol of this line could not be reached from the ",
				                     "left, so the verbal\n  line was indented until it lined ",
				                     "up."),
				advice = NULL)
		}
	}
	if (!is.null(report) && nrow(report) > 0) {
		wrapped <- report[report$note == "wrapped_to_span", , drop = FALSE]
		for (row in unique(wrapped$row)) {
			out[[length(out) + 1]] <- list(
				id = "C4", title = "Description longer than its span - wrapped early",
				row = row, char = NA_character_, occurrence = NA_integer_,
				tier = result$tierName[row],
				startsec = result$startsec[row], endsec = result$endsec[row],
				description = paste0("The description does not fit between its two marks in the ",
				                     "verbal line.
  It was broken early so its last line ends ",
				                     "exactly at the closing symbol."),
				advice = paste0("Nothing to fix in the layout. Consider shortening the ",
				                "description in ELAN
  if the extra lines disturb the score."))
		}
	}
	if (!is.null(result$lead_lines)) {
		for (row in seq_len(nrow(result))) {
			lead <- result$lead_lines[[row]]
			if (is.null(lead) || length(lead) == 0) next
			# under the first verbal line by convention, nothing to report
			if (isTRUE(result$lead_first[row])) next
			out[[length(out) + 1]] <- list(
				id = "C2", title = "Description placed above the verbal line",
				row = row, char = NA_character_, occurrence = NA_integer_,
				tier = result$tierName[row],
				startsec = result$startsec[row], endsec = result$endsec[row],
				description = paste0("This gesture started before the verbal annotation, so ",
				                     "its description\n  was placed above the verbal line."),
				advice = NULL)
		}
	}
	events <- attr(result, "merge_events")
	if (!is.null(events) && nrow(events) > 0 && any(events$merged)) {
		merged <- events[events$merged, , drop = FALSE]
		for (row in unique(merged$row)) {
			chars <- paste(unique(merged$char[merged$row == row]), collapse = " ")
			out[[length(out) + 1]] <- list(
				id = "C3", title = "Marks merged",
				row = row, char = NA_character_, occurrence = NA_integer_,
				tier = result$tierName[row],
				startsec = result$startsec[row], endsec = result$endsec[row],
				description = sprintf(paste0("Identical marks (%s) standing next to each other ",
				                             "were merged into one,\n  because they denote the ",
				                             "same moment."), chars),
				advice = NULL)
		}
	}
	if (!is.null(events) && nrow(events) > 0 && !is.null(events$vetoed) &&
	    any(events$vetoed)) {
		unfolded <- events[events$vetoed, , drop = FALSE]
		for (row in unique(unfolded$row)) {
			chars <- paste(unique(unfolded$char[unfolded$row == row]),
			               collapse = " ")
			out[[length(out) + 1]] <- list(
				id = "C5", title = "Marks unfolded at the line break",
				row = row, char = NA_character_, occurrence = NA_integer_,
				tier = result$tierName[row],
				startsec = result$startsec[row], endsec = result$endsec[row],
				description = sprintf(paste0("Marks (%s) that denote the same moment were kept ",
				                             "separate: their\n  descriptions end and start on ",
				                             "different lines, so the closing mark\n  stays with ",
				                             "its description and the opening mark starts the ",
				                             "next line."), chars),
				advice = NULL)
		}
	}
	out
}

# ---- formatting -----------------------------------------------------------

# Findings are grouped by the PRINTED verbal line they belong to, so one
# block is shown once with all its markers - matching how the transcript
# reads (user layout request 2026-08-14).

.report_format_blocks <- function(findings, result, plan) {
	is_main_line <- !is.na(plan$group) & plan$row == plan$group
	main_positions <- which(is_main_line)

	located <- lapply(findings, function(f) {
		spot <- .report_spot(f, result, plan)
		f$plan_index <- spot$plan_index
		f$column <- spot$column
		if (is.na(f$plan_index) || length(main_positions) == 0) {
			f$block_start <- NA_integer_
			f$block_end <- NA_integer_
			return(f)
		}
		earlier <- main_positions[main_positions <= f$plan_index]
		anchor <- if (length(earlier) > 0) max(earlier) else min(main_positions)
		f$block_start <- if (length(main_positions[main_positions < anchor]) == 0) {
			1L
		} else {
			anchor
		}
		later <- main_positions[main_positions > anchor]
		f$block_end <- if (length(later) == 0) nrow(plan) else later[1] - 1L
		f
	})

	keys <- vapply(located, function(f) {
		if (is.na(f$block_start)) "zz" else sprintf("%06d", f$block_start)
	}, character(1))

	lines <- character(0)
	for (key in unique(keys)) {
		group <- located[keys == key]
		first <- group[[1]]
		label <- .report_line_label(plan, first$block_start, first$block_end)
		lines <- c(lines,
			strrep("-", 78),
			sprintf("%s | %s - %s | %s",
			        label,
			        helper_time_format(first$startsec),
			        helper_time_format(first$endsec),
			        first$tier),
			strrep("-", 78))

		if (is.na(first$block_start)) {
			lines <- c(lines, paste0("  ", result$rendered_lines[[first$row]]))
		} else {
			for (index in first$block_start:first$block_end) {
				lines <- c(lines, paste0("  ", plan$line[index]))
				marks <- vapply(group, function(f) {
					if (!is.na(f$plan_index) && f$plan_index == index &&
					    !is.na(f$column)) f$column else NA_integer_
				}, integer(1))
				marker <- .report_marker_line(marks, seq_along(group))
				if (!is.null(marker)) lines <- c(lines, paste0("  ", marker))
			}
		}
		lines <- c(lines, "")
		for (k in seq_along(group)) {
			f <- group[[k]]
			lines <- c(lines,
				sprintf("  [%d] %s  %s", k, f$id, f$title),
				paste0("      ", gsub("\n  ", "\n      ", f$description)))
			if (!is.null(f$advice)) {
				lines <- c(lines, paste0("      -> ",
				                         gsub("\n    ", "\n         ", f$advice)))
			}
			lines <- c(lines, "")
		}
	}
	lines
}

.report_marker_line <- function(columns, numbers) {
	valid <- !is.na(columns)
	if (!any(valid)) return(NULL)
	columns <- columns[valid]
	numbers <- numbers[valid]
	order_index <- order(columns)
	columns <- columns[order_index]
	numbers <- numbers[order_index]
	marker <- character(0)
	position <- 1L
	for (k in seq_along(columns)) {
		if (columns[k] < position) next
		marker <- c(marker, strrep(" ", columns[k] - position),
		            "^", as.character(numbers[k]))
		position <- columns[k] + 1L + nchar(as.character(numbers[k]))
	}
	paste(marker, collapse = "")
}

.report_line_label <- function(plan, block_start, block_end) {
	if (is.na(block_start)) return("line -")
	for (index in block_start:block_end) {
		number <- stringr::str_extract(plan$line[index], "^\\s*[0-9]+")
		if (!is.na(number)) {
			return(paste("line", stringr::str_trim(number)))
		}
	}
	"line -"
}

# Position of a finding inside the printed plan: which plan line it sits on
# and at which column.
.report_spot <- function(finding, result, plan) {
	row <- finding$row
	line_index <- finding$line_index
	column <- NA_integer_
	if (!is.na(finding$char)) {
		positions <- extract_anchor_positions(result$rendered_lines[[row]],
		                                      finding$char)
		hit <- positions[positions$char == finding$char &
		                 positions$occurrence == finding$occurrence, , drop = FALSE]
		if (nrow(hit) > 0) {
			line_index <- hit$line[1]
			column <- hit$col[1]
		}
	}
	if (is.null(line_index) || is.na(line_index)) line_index <- 1L
	rows_in_plan <- which(plan$row == row)
	plan_index <- if (length(rows_in_plan) == 0) {
		NA_integer_
	} else {
		rows_in_plan[min(line_index, length(rows_in_plan))]
	}
	list(plan_index = plan_index, column = column)
}

.report_shorten <- function(x, n) {
	if (is.null(x) || length(x) == 0 || is.na(x)) return("")
	if (nchar(x) > n) paste0(substr(x, 1, n - 3), "...") else x
}


# ======================================================================
# ==== public API ====

.layout_filter_transcript <- function(t, l, filterTierNames,
                                      filterSectionStartsec,
                                      filterSectionEndsec) {
	if (is.null(filterTierNames)) {
		filterTierNames <- t@tiers$name
	}
	filterTierNames <- helper_tiers_filter_create(
		tierNames              = filterTierNames,
		filterTierIncludeRegEx = l[["filter.tier.includeRegEx"]],
		filterTierExcludeRegEx = l[["filter.tier.excludeRegEx"]])
	t <- transcripts_filter_single(t,
		filterTierNames       = filterTierNames,
		filterSectionStartsec = filterSectionStartsec,
		filterSectionEndsec   = filterSectionEndsec)
	transcripts_cure_single(t,
		annotationsTimesReversed  = TRUE,
		annotationsOverlap        = TRUE,
		annotationsTimesBelowZero = FALSE,
		transcriptLengthZero      = TRUE,
		annotationsZeroDuration   = TRUE,
		tiersMissing              = FALSE,
		warning                   = FALSE)
}

.layout_mode_of <- function(l) {
	if (identical(l[["layout.mode"]], "mondada")) "mondada" else "gat"
}

.strip_rectangle_marks <- function(text, rectangle_char) {
	graphemes <- helper_text_graphemes_split(text)
	keep <- rep(TRUE, length(graphemes))
	marks_index <- integer(0)
	marks_lines <- integer(0)
	g_idx <- 1L
	kept_count <- 0L
	while (g_idx <= length(graphemes)) {
		if (graphemes[g_idx] == rectangle_char) {
			keep[g_idx] <- FALSE
			digit_end <- g_idx
			while (digit_end + 1L <= length(graphemes) &&
			       grepl("^[0-9]$", graphemes[digit_end + 1L])) {
				digit_end <- digit_end + 1L
				keep[digit_end] <- FALSE
			}
			digits <- if (digit_end > g_idx) {
				as.integer(paste(graphemes[(g_idx + 1L):digit_end],
				                 collapse = ""))
			} else {
				NA_integer_
			}
			marks_index <- c(marks_index, kept_count + 1L)
			marks_lines <- c(marks_lines, digits)
			# a sign typed between two blanks leaves one ("with  def" in a gloss)
			if (g_idx > 1L && graphemes[g_idx - 1L] == " " && digit_end < length(graphemes) &&
			    graphemes[digit_end + 1L] == " ") {
				digit_end <- digit_end + 1L
				keep[digit_end] <- FALSE
			}
			g_idx <- digit_end + 1L
		} else {
			kept_count <- kept_count + 1L
			g_idx <- g_idx + 1L
		}
	}
	list(content = paste(graphemes[keep], collapse = ""),
	     marks = data.frame(index = marks_index, max_lines = marks_lines))
}

# What the first rectangle sign of a verbal, gloss or translation annotation
# asks for (user 14.12.2026): `lines` 0 = no rectangle for the utterance (sign
# with 0 or 1), else the most rows of its rectangle (the number, without one
# RECTANGLE_SIGN_LINES); `word` = the words in front of a sign typed inside
# the text, where the first row ends (0: at the start or the end).
.rectangle_sign_asked <- function(content, marks) {
	lines <- marks$max_lines[1]
	lines <- if (is.na(lines)) RECTANGLE_SIGN_LINES else if (lines <= 1L) 0L else as.integer(lines)
	count <- function(text) {
		text <- stringr::str_squish(text)
		if (nzchar(text)) length(strsplit(text, " ", fixed = TRUE)[[1]]) else 0L
	}
	before <- count(stringr::str_sub(content, 1L, marks$index[1] - 1L))
	list(lines = lines, word = if (before > 0L && before < count(content)) before else 0L)
}

.resolve_rectangle_marks <- function(text, marks, align_chars, option_cap) {
	anchor_set <- strsplit(align_chars, "")[[1]]
	graphemes <- helper_text_graphemes_split(text)
	is_anchor <- graphemes %in% anchor_set
	force_cap <- max(2L, as.integer(option_cap))
	out_char <- character(0)
	out_occurrence <- integer(0)
	out_lines <- integer(0)
	for (k in seq_len(nrow(marks))) {
		from <- marks$index[k]
		candidates <- which(is_anchor & seq_along(graphemes) >= from)
		# a sign typed behind the last symbol counts for the segment in front of it
		if (length(candidates) == 0) candidates <- utils::tail(which(is_anchor), 1L)
		if (length(candidates) == 0) next
		p <- candidates[1]
		close_char <- graphemes[p]
		occurrence <- sum(graphemes[seq_len(p)] == close_char)
		cap <- marks$max_lines[k]
		cap <- if (is.na(cap)) force_cap else max(1L, as.integer(cap))
		out_char <- c(out_char, close_char)
		out_occurrence <- c(out_occurrence, occurrence)
		out_lines <- c(out_lines, cap)
	}
	if (length(out_char) == 0) return(NULL)
	directives <- data.frame(char = out_char, occurrence = out_occurrence,
	                         max_lines = out_lines)
	directives[!duplicated(directives[, c("char", "occurrence")],
	                       fromLast = TRUE), , drop = FALSE]
}

.layout_frame <- function(t, l, layout_mode,
                          mainTierNames = NULL, alignChars = NULL,
                          alignModes = NULL, layer_join = TRUE) {
	advanced <- .layout_style(l)$advanced
	timeToleranceGesture <- advanced$tolerance.gesture
	prep <- prepare_annotations_new(t, l, layout_mode = layout_mode,
	                                fig_replace = advanced$fig.replace,
	                                fig_zero = advanced$fig.zero,
	                                fig_tier_regex = getOption("act.tier.stills.name.regex", "^stills(#|$)"),
	                                main_tier_names = mainTierNames,
	                                align_chars = alignChars,
	                                align_modes = alignModes,
	                                mm_tier_regex = getOption("act.tier.multimodal.name.regex", "#mm[0-9]*$"))
	ann <- prep$engine_ann
	mm_anchor_chars <- unique(unlist(
		lapply(ann$align_chars[!is.na(ann$align_chars)],
		       function(x) strsplit(x, "")[[1]])))
	if (identical(layout_mode, "mondada")) {
		ann <- concatenate_mondada_rows(ann, mm_anchor_chars,
		                                layer_seam = timeToleranceGesture, layer_join = layer_join)
	} else {
		ann <- concatenate_mondada_rows(ann, mm_anchor_chars,
		                                layer_seam = timeToleranceGesture,
		                                pause_only = TRUE,
		                                pause_line_limit = prep$engine_width, layer_join = layer_join)
	}
	list(ann = ann, mm_anchor_chars = mm_anchor_chars, prep = prep)
}

# Writes the figure caption on the finished figure lines (user 22.12.2026):
# every label with the caption when all of a
# line have room (normal, else flipped); else the short labels stay and the
# first one with room carries the caption once. Never a second row, the mark
# keeps its column.
.apply_figure_caption <- function(plan, result, caption, engine_width) {
	if (is.null(plan) || nrow(plan) == 0 || !nzchar(caption)) return(plan)
	mark <- getOption("act.layout.figure.char", "#")
	quoted <- stringr::str_escape(mark)
	pattern <- paste0(quoted, "[0-9]+|[0-9]+", quoted)
	for (p in seq_len(nrow(plan))) {
		row_p <- plan$row[p]
		if (!identical(result$align_mode[row_p], "point")) next
		pad <- nchar(result$prefix_cont[row_p])
		if (is.na(pad)) pad <- 0L
		line <- plan$line[p]
		body <- substr(line, pad + 1L, nchar(line))
		if (!stringr::str_detect(body, paste0("^(\\s|", pattern, ")+$"))) next
		found <- stringr::str_locate_all(body, pattern)[[1]]
		count <- nrow(found)
		if (count == 0) next
		texts <- stringr::str_sub(body, found[, 1], found[, 2])
		normal <- stringr::str_starts(texts, stringr::fixed(mark))
		column <- pad + ifelse(normal, found[, 1], found[, 2])
		number <- stringr::str_remove_all(texts, quoted)
		digits <- nchar(number)
		short_from <- ifelse(normal, column, column - digits)
		short_to <- ifelse(normal, column + digits, column)
		size <- 1L + nchar(caption) + digits
		# form per label: "n" normal with caption, "f" flipped with caption, "" short
		form <- rep("", count)
		last <- pad
		for (t in seq_len(count)) {
			next_from <- if (t < count) short_from[t + 1L] else Inf
			if (column[t] + size[t] - 1L <= engine_width && column[t] + size[t] - 1L < next_from - 1L) {
				form[t] <- "n"; last <- column[t] + size[t] - 1L
			} else if (column[t] - size[t] + 1L > last + (last > pad)) {
				form[t] <- "f"; last <- column[t]
			} else {
				last <- short_to[t]
			}
		}
		if (any(form == "")) {
			form <- rep("", count)
			for (t in seq_len(count)) {
				before <- if (t > 1L) short_to[t - 1L] else pad
				next_from <- if (t < count) short_from[t + 1L] else Inf
				if (column[t] + size[t] - 1L <= engine_width && column[t] + size[t] - 1L < next_from - 1L) {
					form[t] <- "n"; break
				}
				if (column[t] - size[t] + 1L > before + (before > pad)) {
					form[t] <- "f"; break
				}
			}
		}
		cells <- rep(" ", max(engine_width, max(short_to), max(column + size)))
		for (t in seq_len(count)) {
			words <- helper_text_graphemes_split(number[t])
			if (form[t] != "") words <- c(helper_text_graphemes_split(caption), words)
			flipped <- if (form[t] == "") !normal[t] else form[t] == "f"
			if (flipped) {
				cells[(column[t] - length(words)):column[t]] <- c(words, mark)
			} else {
				cells[column[t]:(column[t] + length(words))] <- c(mark, words)
			}
		}
		plan$line[p] <- paste0(substr(line, 1L, pad),
		                       stringr::str_trim(paste(cells[-seq_len(pad)], collapse = ""), side = "right"))
	}
	plan
}

# Names the line of the end behind an opening arrow (user 22.12.2026).
.apply_span_line_reference <- function(plan, result, engine_width) {
	if (is.null(plan) || nrow(plan) == 0) return(plan)
	number_of <- function(p) {
		for (q in rev(seq_len(p))) {
			if (!isTRUE(result$is_main[plan$row[q]])) next
			n <- stringr::str_match(plan$line[q], "^[^0-9A-Za-z]*([0-9]+)[ .]")[1, 2]
			if (!is.na(n)) return(n)
		}
		NA_character_
	}
	for (p in seq_len(nrow(plan))) {
		row_p <- plan$row[p]
		if (isTRUE(result$is_main[row_p])) next
		if (identical(result$align_mode[row_p], "point")) next
		if (!stringr::str_detect(plan$line[p], "[^>]->$")) next
		siblings <- which(plan$row == row_p)
		position <- match(p, siblings)
		marks <- strsplit(if (is.na(result$align_chars[row_p])) "" else result$align_chars[row_p], "")[[1]]
		if (position >= length(siblings)) {
			# the line that closes this row and begins the next one of the tier ("->&steps forward ...->") stands with
			# this row; the description that runs on from it is the next row of the tier
			if (!any(helper_text_graphemes_split(plan$line[p]) %in% marks)) next
			later <- which(seq_len(nrow(plan)) > p & !(result$is_main[plan$row] %in% TRUE) & plan$row != row_p &
			               as.character(result$tierName[plan$row]) == as.character(result$tierName[row_p]))
			if (length(later) == 0L) next
			siblings <- c(p, later[plan$row[later] == plan$row[later[1]]])
			position <- 1L
			begin <- helper_text_graphemes_split(stringr::str_remove(plan$line[siblings[2]], "^\\s*([\\p{L}\\p{N}]+:)?\\s*"))
			# (a line that begins with a mark begins a new description: nothing runs on)
			if (length(begin) == 0L || begin[1] %in% marks) next
			# the only line of its row is run on from only by fill: text at the left edge is a description of its own
			if (match(p, which(plan$row == row_p)) < 2L && !(begin[1] %in% c("-", ".", ",", "="))) next
		}
		target <- position + 1L
		# the description ends at the first mark of its row further down, also where the next description of the row
		# runs on from there ("->&steps forward ...->": the line named was the end of that next one, 206_003)
		closes_here <- function(line) length(marks) > 0L && any(helper_text_graphemes_split(line) %in% marks)
		while (target < length(siblings) && !closes_here(plan$line[siblings[target]]) &&
		       stringr::str_detect(plan$line[siblings[target]], "[^>]->$")) target <- target + 1L
		from <- number_of(p)
		to <- number_of(siblings[target])
		if (is.na(from) || is.na(to)) next
		if (as.integer(to) - as.integer(from) < 2L) next
		reference <- paste0("l.", to)
		if (nchar(plan$line[p]) + nchar(reference) > engine_width) next
		plan$line[p] <- paste0(plan$line[p], reference)
	}
	plan
}

# Fill of dots or commas ends at the width: its length says nothing, so a
# row that passes the width only by such fill is cut there.
.apply_fill_at_width <- function(plan, result, engine_width) {
	if (is.null(plan) || nrow(plan) == 0 || !is.finite(engine_width)) return(plan)
	for (p in seq_len(nrow(plan))) {
		if (isTRUE(result$is_main[plan$row[p]])) next
		line <- plan$line[p]
		over <- nchar(line) - engine_width
		if (is.na(over) || over <= 0L) next
		tail_fill <- nchar(stringr::str_extract(line, "[.,]+$"))
		if (is.na(tail_fill) || tail_fill - over < 2L) next
		plan$line[p] <- substr(line, 1L, engine_width)
	}
	plan
}

# A description that began in an earlier line closes with "->" directly in front of its mark, at the column of the
# mark, never with fill from the left edge (user 29.12.2026, one form in gat and mondada, under talk and pauses):
# "->+" for the line that only closes, "->+BA bwd->" where the next description begins behind the mark. A line of
# the same row directly above (the text of the description, "+turns on music" over "------+") is the same line of
# talk: there the fill shows the extent and stays. With the mark in the second column there is room for the head of
# the arrow only (">+").
.apply_closing_arrow <- function(plan, result) {
	if (is.null(plan) || nrow(plan) == 0) return(plan)
	main_line <- result$is_main[plan$row] %in% TRUE
	for (p in seq_len(nrow(plan))) {
		row_p <- plan$row[p]
		if (main_line[p] || identical(result$align_mode[row_p], "point") || is.na(result$align_chars[row_p])) next
		pad <- nchar(result$prefix_cont[row_p])
		if (is.na(pad)) pad <- 0L
		line <- plan$line[p]
		if (is.na(line) || nchar(line) <= pad) next
		body <- substring(line, pad + 1L)
		fill <- stringr::str_extract(body, "^[-=]+")
		if (is.na(fill)) next
		behind <- stringr::str_sub(body, nchar(fill) + 1L, nchar(fill) + 1L)
		if (!nzchar(behind) || !(behind %in% helper_text_graphemes_split(result$align_chars[row_p]))) next
		last_main <- suppressWarnings(max(which(main_line & seq_len(nrow(plan)) < p)))
		if (is.finite(last_main) && any(plan$row[seq_len(p - 1L)][seq_len(p - 1L) > last_main] == row_p)) next
		arrow <- if (nchar(fill) >= 2L) paste0(strrep(" ", nchar(fill) - 2L), "->") else ">"
		plan$line[p] <- paste0(substr(line, 1L, pad), arrow, substring(body, nchar(fill) + 1L))
	}
	plan
}

# Mondada continuation convention for a layer annotation spanning blocks:
# the opening line ends with "->", the resume line leads into its first
# content with "->" (the published convention shows "+points->" at the
# start and "->+" right before the closing symbol). Applied per plan line
# once the interleaver has assigned the block homes: a layer line whose
# predecessor of the same row lives in an EARLIER group is a resume; a
# layer line with a successor in a LATER group is an opening.
.apply_resume_markers <- function(plan, result, engine_width) {
	if (is.null(plan) || nrow(plan) == 0) return(plan)
	for (p in seq_len(nrow(plan))) {
		row_p <- plan$row[p]
		if (isTRUE(result$is_main[row_p])) next
		# pictures are points: nothing continues from one to the next
		if (identical(result$align_mode[row_p], "point")) next
		siblings <- which(plan$row == plan$row[p])
		position <- match(p, siblings)
		has_earlier <- position > 1L &&
			isTRUE(plan$group[siblings[position - 1L]] != plan$group[p])
		# a line above that ends with its closing mark is done: what begins here is the next description of the
		# row, not a rest (208_037 line 09 "->+transfers" under a description that closed in line 05)
		if (has_earlier) {
			above <- stringr::str_trim(plan$line[siblings[position - 1L]], side = "right")
			marks <- helper_text_graphemes_split(result$align_chars[row_p])
			if (length(marks) > 0L && !is.na(above) && stringr::str_sub(above, -1L) %in% marks) has_earlier <- FALSE
		}
		has_later <- position < length(siblings) &&
			isTRUE(plan$group[siblings[position + 1L]] != plan$group[p])
		# the same from above: a line that ends with its closing mark runs on nowhere when the next line of the row
		# begins with a mark of its own (1804_003 '+ klickt 2x auf SP+->l.50' above '+zoomt Foto ran+'), also
		# behind fill without a word (208_037 '+touches ...+ +': '------+' above '--+')
		if (has_later) {
			here <- stringr::str_trim(plan$line[p], side = "right")
			below <- stringr::str_trim(substring(plan$line[siblings[position + 1L]], nchar(result$prefix_cont[row_p]) + 1L), side = "left")
			below <- stringr::str_remove(below, "^[-=.,]+")
			marks <- helper_text_graphemes_split(result$align_chars[row_p])
			if (length(marks) > 0L && !is.na(here) && !is.na(below) && stringr::str_sub(here, -1L) %in% marks &&
			    stringr::str_sub(below, 1L, 1L) %in% marks) has_later <- FALSE
		}
		line_text <- plan$line[p]
		if (has_earlier) {
			prefix_len <- nchar(result$prefix_cont[row_p])
			if (is.na(prefix_len)) prefix_len <- 0L
			head_part <- substr(line_text, 1L, prefix_len)
			body_part <- substring(line_text, prefix_len + 1L)
			lead <- regmatches(body_part, regexpr("^ *", body_part))
			body_start <- nchar(lead) + 1L
			fill_lead <- stringr::str_extract(body_part, "^[-=.,]{2,}")
			if (!is.na(fill_lead)) {
				body_part <- paste0(strrep(" ", nchar(fill_lead)),
				                    substring(body_part, nchar(fill_lead) + 1L))
				lead <- strrep(" ", nchar(fill_lead))
				body_start <- nchar(lead) + 1L
			}
			if (nchar(lead) >= 2L && body_start <= nchar(body_part)) {
				plan$line[p] <- paste0(head_part,
				                       substr(lead, 1L, nchar(lead) - 2L),
				                       "->",
				                       substring(body_part, body_start))
			}
		}
		if (has_later) {
			trimmed <- sub(" +$", "", plan$line[p])
			if (!grepl("->$", trimmed) &&
			    nchar(trimmed) + 2L <= engine_width) {
				plan$line[p] <- paste0(trimmed, "->")
			}
		}
	}
	plan
}

# Writes the hit arrow into the room reserved before the line number. The
# line is the first printed line of the verbal row that holds the hit; in a
# merged turn it is the line on which the hit's own annotation begins.
.layout_arrow_apply <- function(plan, result, arrow_field, hit_startsec, hit_endsec, hit_tier) {
	if (is.null(arrow_field) || is.null(plan) || nrow(plan) == 0) return(plan)
	rows <- data.frame(startsec = result$startsec, endsec = result$endsec,
	                   tierName = as.character(result$tierName), stringsAsFactors = FALSE)
	row <- .arrow_find_row(rows, hit_startsec, hit_endsec,
	                       if (length(hit_tier) == 1 && !is.na(hit_tier)) hit_tier else "")
	if (length(row) != 1 || is.na(row)) return(plan)
	if (!isTRUE(result$is_main[row])) {
		main_before <- which(result$is_main[seq_len(row)])
		if (length(main_before) == 0) return(plan)
		row <- max(main_before)
	}
	positions <- which(plan$row == row & vapply(plan$row, function(r) isTRUE(result$show[r]), logical(1)))
	if (length(positions) == 0) return(plan)
	target <- positions[1]
	fragments <- if (!is.null(result$fragments)) result$fragments[[row]] else NULL
	if (is.data.frame(fragments) && nrow(fragments) > 1) {
		hit_mid <- (hit_startsec + hit_endsec) / 2
		fragment <- which(fragments$startsec - 0.01 <= hit_mid & fragments$endsec + 0.01 >= hit_mid)
		if (length(fragment) > 0 && fragment[1] > 1) {
			# the same word may occur earlier in the turn: count its occurrences
			# in the fragments before and take the next one in the printed lines
			word <- stringr::str_extract(stringr::str_trim(fragments$content[fragment[1]]), "^\\S+")
			if (!is.na(word)) {
				before <- sum(stringr::str_count(fragments$content[seq_len(fragment[1] - 1L)],
				                                 stringr::fixed(word)))
				per_line <- stringr::str_count(plan$line[positions], stringr::fixed(word))
				hit_line <- which(cumsum(per_line) > before)
				if (length(hit_line) > 0) target <- positions[hit_line[1]]
			}
		}
	}
	width <- nchar(arrow_field)
	if (stringr::str_detect(substr(plan$line[target], 1L, width), "^ *$")) {
		plan$line[target] <- paste0(arrow_field, substr(plan$line[target], width + 1L, nchar(plan$line[target])))
	}
	plan
}

# Where the insert rows of the caller stand (rows to place between the blocks, e.g. a table the caller draws
# itself). A block is a printed verbal line with the lines below it (score layout) or a verbal annotation with
# its lines (one line per annotation). "time": after the block that holds the time; a time in a pause or between
# two blocks: the block before; before the first talk: the first block. "end": after the last line; "start":
# before the first line (after_plan 0; the title of a file stays before it). The plan is not changed. A row without
# a place says why. Rows of the same place keep the order of insert_rows.
.layout_inserts <- function(plan, result, insert_rows, layout_mode, table_marks = NULL) {
	if (!is.data.frame(insert_rows) || !all(c("id", "anchor") %in% names(insert_rows))) {
		cli::cli_abort("{.arg insertRows} must be a data.frame with the columns {.field id} and {.field anchor}.")
	}
	count <- nrow(insert_rows)
	id <- as.character(insert_rows$id)
	if (anyNA(id) || any(!nzchar(id)) || anyDuplicated(id) > 0L) {
		cli::cli_abort("The column {.field id} of {.arg insertRows} must hold a unique text for every row.")
	}
	anchor <- as.character(insert_rows$anchor)
	sec <- if (is.null(insert_rows$sec)) rep(NA_real_, count) else suppressWarnings(as.numeric(insert_rows$sec))
	text <- if (is.null(insert_rows$text)) rep("", count) else as.character(insert_rows$text)
	text[is.na(text)] <- ""
	mark <- if (is.null(insert_rows$mark)) rep(NA_integer_, count) else suppressWarnings(as.integer(insert_rows$mark))
	out <- data.frame(id = id, after_plan = rep(NA_integer_, count), text = text, placed = rep(FALSE, count),
	                  reason = rep("", count), stringsAsFactors = FALSE)
	if (count == 0L) return(out)
	shown <- if (is.null(plan) || is.null(result)) integer(0) else which(result$show[plan$row] %in% TRUE)
	if (length(shown) == 0L) {
		out$reason <- "no printed line"
		return(out)
	}
	main_line <- result$is_main[plan$row] %in% TRUE & result$show[plan$row] %in% TRUE
	starts <- if (identical(layout_mode, "mondada")) {
		which(main_line)
	} else {
		main_rows <- ifelse(main_line, plan$row, NA_integer_)
		which(main_line & !duplicated(main_rows))
	}
	last_line <- nrow(plan)
	block_end <- function(p) {
		later <- starts[starts > p]
		if (length(later) == 0L) last_line else later[1] - 1L
	}
	cache <- lapply(seq_len(nrow(result)), function(r) list(lines = result$rendered_lines[[r]]))
	# the spoken stretches of the printed verbal rows: a pause (no letter) holds no insert row
	spoken <- do.call(rbind, lapply(which(result$is_main %in% TRUE & result$show %in% TRUE), function(r) {
		fragments <- .row_fragments(result, r)
		fragments <- fragments[!is.na(fragments$content) & stringr::str_detect(fragments$content, "\\p{L}"), , drop = FALSE]
		if (nrow(fragments) == 0L) return(NULL)
		data.frame(row = r, startsec = fragments$startsec, endsec = fragments$endsec)
	}))
	printed_from <- min(result$startsec[result$show %in% TRUE], na.rm = TRUE)
	printed_to <- max(result$endsec[result$show %in% TRUE], na.rm = TRUE)
	for (k in seq_len(count)) {
		if (identical(anchor[k], "end")) {
			out$after_plan[k] <- last_line
			out$placed[k] <- TRUE
			next
		}
		if (identical(anchor[k], "start")) {
			out$after_plan[k] <- 0L
			out$placed[k] <- TRUE
			next
		}
		# a table mark stands for its time; the table of a pair stands in front of
		# the part that begins at the pair, so only talk before it counts
		before_only <- FALSE
		own_tier <- NA_character_
		if (identical(anchor[k], "mark")) {
			m <- if (is.null(table_marks)) NA_integer_ else match(mark[k], table_marks$mark)
			if (is.na(m)) {
				out$reason[k] <- paste0("table mark not found: ", mark[k])
				next
			}
			sec[k] <- if (table_marks$pair[m]) table_marks$sec[m] else table_marks$place[m]
			before_only <- table_marks$pair[m]
			own_tier <- table_marks$tierName[m]
		} else if (!identical(anchor[k], "time")) {
			out$reason[k] <- paste0("anchor not known: ", anchor[k])
			next
		}
		if (is.na(sec[k])) {
			out$reason[k] <- "no time"
			next
		}
		if (sec[k] < printed_from - 0.05 || sec[k] > printed_to + 0.05) {
			out$reason[k] <- "time outside the printed section"
			next
		}
		if (length(starts) == 0L) {
			out$after_plan[k] <- last_line
			out$placed[k] <- TRUE
			next
		}
		at <- NA_integer_
		line_of <- function(time, row) {
			place <- tryCatch(.main_place_at_time(result, cache, time, row), error = function(e) NULL)
			if (is.null(place)) return(NA_integer_)
			own <- which(plan$row == place$row)
			if (place$line >= 1L && place$line <= length(own)) own[place$line] else NA_integer_
		}
		if (!is.null(spoken)) {
			# the talk that runs at the time, else (a pause, a gap between two blocks) the talk that ended last
			# before it, at its end; talk without a place: the talk before that
			before <- which(spoken$startsec <= sec[k] + 0.05)
			if (!is.na(own_tier)) {
				same <- before[result$tierName[spoken$row[before]] == own_tier]
				if (before_only) same <- same[spoken$startsec[same] < sec[k] - 1e-6]
				if (length(same) > 0L) before <- same
			}
			moment <- pmin(sec[k], spoken$endsec[before] - 0.01)
			turn <- order(-moment)
			for (j in utils::head(turn, 25L)) {
				if (!is.na(at)) break
				at <- line_of(max(moment[j], spoken$startsec[before[j]]), spoken$row[before[j]])
			}
		}
		if (is.na(at)) at <- starts[1]
		block <- starts[starts <= at]
		out$after_plan[k] <- block_end(if (length(block) == 0L) starts[1] else block[length(block)])
		out$placed[k] <- TRUE
	}
	out
}

.layout_assemble_lines <- function(plan, result, layout_mode, space_lines = TRUE, inserts = NULL, keys = FALSE) {
	mondada <- identical(layout_mode, "mondada")
	lines <- character(0)
	from <- integer(0)
	previous_main_row <- NA_integer_
	emitted_any <- FALSE
	# the insert rows before the first line: their texts, then a blank line (a blank line alone when they have none)
	first <- if (is.null(inserts)) integer(0) else which(inserts$placed & inserts$after_plan == 0L)
	if (length(first) > 0L) {
		texts <- inserts$text[first]
		lines <- c(lines, texts[!is.na(texts) & nzchar(texts)], "")
	}
	for (p in seq_len(nrow(plan))) {
		row_p <- plan$row[p]
		if (mondada) {
			# a block starts at a main row whether or not it is numbered:
			# with line numbers off the blocks otherwise ran together
			if (space_lines && emitted_any && isTRUE(result$is_main[row_p])) {
				lines <- c(lines, "")
			}
		} else if (space_lines && emitted_any && isTRUE(result$is_main[row_p]) &&
		           !identical(row_p, previous_main_row)) {
			lines <- c(lines, "")
		}
		if (isTRUE(result$show[row_p])) {
			lines <- c(lines, plan$line[p])
			from[length(lines)] <- p
			if (isTRUE(result$is_main[row_p])) previous_main_row <- row_p
			emitted_any <- TRUE
		}
		# an insert row stands after its block: a blank line, then its text (a blank line alone when it has none)
		here <- if (is.null(inserts)) integer(0) else which(inserts$placed & inserts$after_plan == p)
		if (length(here) > 0L) {
			texts <- inserts$text[here]
			lines <- c(lines, "", texts[!is.na(texts) & nzchar(texts)])
		}
	}
	if (emitted_any) lines <- c(lines, "")
	length(from) <- length(lines)
	if (keys) return(list(lines = lines, from = from))
	lines
}

# What a reader of the print needs to exchange only the lines that changed (the viewer, 30.12.2026): for every printed
# line a name that stays while its annotation stays ('<annotationID>:<n>', the n-th printed line of the row), the line
# without its line number and without the line numbers named behind '->' (they move when lines are added in front), and
# the part of the print it belongs to (named by the first row of the part).
# A blank line in front of a line of the plan is named '<name of that line>:before', the blank line at the end 'end';
# the lines of insert rows have no name.
.layout_line_keys <- function(lines, plan, result, from, parts) {
	base <- as.character(result$annotationID)
	open <- is.na(base) | !nzchar(base)
	base[open] <- paste0(result$tierName[open], "@", result$startsec[open])
	set <- which(!is.na(from))
	row <- plan$row[from[set]]
	ids <- rep(NA_character_, length(lines))
	ids[set] <- paste0(base[row], ":", stats::ave(seq_along(set), base[row], FUN = seq_along))
	blank <- setdiff(set - 1L, c(set, 0L))
	blank <- blank[!nzchar(lines[blank])]
	ids[blank] <- paste0(ids[blank + 1L], ":before")
	last <- length(lines)
	if (last > 0L && is.na(ids[last]) && !nzchar(lines[last])) ids[last] <- "end"
	bodies <- lines
	numbered <- set[(result$is_main[row] %in% TRUE) & (result$number_lines[row] %in% TRUE)]
	number <- stringr::str_extract(lines[numbered], "^ *[0-9]+")
	found <- !is.na(number)
	stringr::str_sub(bodies[numbered[found]], 1L, stringr::str_length(number[found])) <-
		stringr::str_dup(" ", stringr::str_length(number[found]))
	layer <- set[!(result$is_main[row] %in% TRUE)]
	bodies[layer] <- stringr::str_replace_all(bodies[layer], "(?<=->)l\\.[0-9]+", "l.#")
	line_parts <- rep(NA_character_, length(lines))
	parts_set <- NULL
	if (!is.null(parts)) {
		first <- vapply(parts$rows, min, integer(1))
		of_row <- integer(nrow(result))
		for (k in seq_along(parts$rows)) of_row[parts$rows[[k]]] <- k
		line_parts[set] <- base[first][of_row[row]]
		parts_set <- base[first][parts$fresh]
	}
	list(ids = ids, bodies = bodies, parts = line_parts, set = parts_set)
}

#' Compare the lines of two prints of a transcript
#'
#' Says for every line of a print whether it is the line of the print before. The lines are found by their
#' names (\code{lineIds} of \code{helper_layout_render}) and compared as text: a line called \code{"same"} is
#' the same string as in the print before.
#'
#' @param before List; the result of \code{helper_layout_render} for the print before.
#' @param after List; the result of \code{helper_layout_render} for the print now.
#'
#' @return Data.frame with one row per line of \code{after}: \code{line} (its number in \code{after$lines}),
#'  \code{id}, \code{part}, \code{before} (the number of the line in \code{before$lines}, \code{NA} for a new
#'  line) and \code{state}: \code{"same"} (the same string), \code{"moved"} (the same string but for the line
#'  number at its start or for line numbers named behind an arrow, \code{->l.12}), \code{"changed"} (any other
#'  difference, a new line, a line without a name). The attribute \code{removed} holds the names of the lines
#'  of \code{before} that \code{after} does not have.
#'
#' @export
helper_layout_lines_compare <- function(before, after) {
	at <- match(after$lineIds, before$lineIds)
	at[is.na(after$lineIds)] <- NA_integer_
	state <- rep("changed", length(after$lines))
	found <- which(!is.na(at))
	state[found[after$lineBodies[found] == before$lineBodies[at[found]]]] <- "moved"
	state[found[after$lines[found] == before$lines[at[found]]]] <- "same"
	out <- data.frame(line = seq_along(after$lines), id = after$lineIds, part = after$lineParts, before = at, state = state)
	attr(out, "removed") <- setdiff(before$lineIds[!is.na(before$lineIds)], after$lineIds)
	out
}

#' Render a transcript with the alignment engine
#'
#' Renders a single transcript into aligned print-transcript lines using the
#' wrap-aware alignment engine. Layout, styles and the advanced engine
#' settings (time tolerances, minimum description room, span limit, picture
#' tiers, catch-all multimodal tiers) come from the transcript profile
#' \code{style}; its \code{mode} decides between \code{"gat"} (one line per
#' annotation) and \code{"mondada"} (score layout).
#'
#' @param t Transcript object.
#' @param filterTierNames Vector of character strings; names of the tiers to include.
#' @param filterSectionStartsec Numeric; start of a section in seconds.
#' @param filterSectionEndsec Numeric; end of a section in seconds.
#' @param layerOrder Vector of character strings; order of the layers within a block. An entry stands for its
#'  layer and for every layer that continues it after a separator (\code{"trans"} also covers
#'  \code{"trans-en"}); a layer named exactly keeps its own entry. \code{NULL} keeps the tier order of the
#'  annotation file.
#' @param mainTierNames Vector of character strings; exact names of the tiers to treat as main tiers.
#'  \code{NULL} derives the main flag from the tier styles of the profile; without any tier style every tier
#'  counts as a main tier.
#' @param alignChars Named vector of character strings; anchor characters per layer tier (names = tier names,
#'  values = the characters). \code{NULL} derives them from the tier styles of the profile. Catch-all
#'  multimodal tiers without an entry anchor on the union of all given characters.
#' @param alignModes Named vector of character strings; alignment mode per layer tier (\code{"bracket"} for
#'  spans with open and close, \code{"point"} for single spots). \code{NULL} derives the mode from the tier
#'  styles of the profile; without any source the mode defaults to \code{"bracket"}.
#' @param insertArrowStartsec Numeric; start time (seconds) of an annotation to mark with the arrow of the
#'  profile, e.g. a search hit. All lines get room for the arrow before the line number, so the marked line
#'  stays in its column. \code{NA}: no arrow.
#' @param insertArrowEndsec Numeric; end time (seconds) of the annotation to mark.
#' @param insertArrowTierName Character string; tier name of the annotation to mark.
#' @param style Transcript profile: the name of a profile, the path of a profile file or a profile read with
#'  \code{helper_style_read}. \code{NULL} uses the profile \code{"act"}.
#' @param symbolOrder Vector of character strings; the order of the anchor characters where several of them
#'  stand side by side in a verbal line without text between them. They are printed with the closing ones
#'  first, then the others in this order and the characters of point tiers last; characters not named keep the
#'  order they were typed in. The annotation file keeps its order. \code{NULL} prints them as typed, except
#'  that closing characters go in front of opening ones of the same moment.
#' @param insertRows Data.frame or \code{NULL}; rows to place between the blocks of the transcript, one row
#'  each, rows of the same place in their order: \code{id} (character, unique), \code{anchor} (\code{"time"}: after the block that holds the time
#'  \code{sec}; \code{"start"}: before the first line; \code{"end"}: after the last line; \code{"mark"}: at the table mark with the number
#'  \code{mark}, see the option \code{act.layout.table.char}), \code{sec} (numeric), \code{mark} (integer; the
#'  table marks of the verbal tiers counted in print order) and \code{text} (character; the line the text
#'  output shows at that place, may be empty). The transcript itself is rendered as without them, except at a
#'  table mark that stands beside a line break mark: the line breaks there for the row.
#'
#' @return List with the rendered \code{lines}, the line \code{plan}, the
#' engine \code{result} frame (one row per annotation; its column
#' \code{line_number} carries the printed line number of a numbered main
#' annotation as a character string and \code{NA} otherwise - in the
#' \code{mondada} mode, which numbers printed lines rather than annotations,
#' it is always \code{NA}), the filtered \code{transcript}, the
#' \code{engineWidth}, the \code{layoutMode}, and - computed from the same
#' single rendering - the \code{anchors} table (as in
#' \code{helper_layout_anchors}), the bracket \code{pairs} and the
#' multimodal symbol \code{matches}. With \code{insertRows} also
#' \code{inserts}: data.frame with \code{id}, \code{after_plan} (the row
#' of \code{plan} the insert row stands after, 0 = before the first line), \code{text}, \code{placed}
#' and \code{reason} (why a row has no place). \code{tableMarks}: data.frame of the table marks found, in
#'  print order (\code{mark}, \code{tierName}, \code{annotationID}, \code{startsec}, \code{sec} the time of
#'  the mark, \code{place} a time inside the letter after it, \code{pair} beside a line break mark,
#'  \code{used} named by an insert row, \code{cut} the line breaks there).
#'  For a reader that exchanges only the lines that changed: \code{lineIds} (character, one per element of
#'  \code{lines}: \code{"<annotationID>:<n>"}, the n-th printed line of the annotation; a blank line in front
#'  of it \code{"<that name>:before"}, the blank line at the end \code{"end"}; \code{NA} for the lines of insert rows),
#'  \code{lineBodies} (the lines without the line number at their start and without the line numbers named
#'  behind an arrow), \code{lineParts} (the part of the print the line belongs to, named by the first annotation
#'  of the part; \code{NA} with \code{act.layout.parts.enabled} off) and \code{partsSet} (the names of the
#'  parts that were set anew in this print, the others came from the memory of the parts; \code{NULL} with
#'  \code{act.layout.parts.enabled} off). See \code{helper_layout_lines_compare}.
#'
#' @export
helper_layout_render <- function(t,
                                 filterTierNames       = NULL,
                                 filterSectionStartsec = NULL,
                                 filterSectionEndsec   = NULL,
                                 layerOrder            = NULL,
                                 mainTierNames         = NULL,
                                 alignChars            = NULL,
                                 alignModes            = NULL,
                                 insertArrowStartsec   = NA_real_,
                                 insertArrowEndsec     = NA_real_,
                                 insertArrowTierName   = NA_character_,
                                 style                 = NULL,
                                 symbolOrder           = NULL,
                                 insertRows            = NULL) {
	.layout_render(t, .style_layout(style),
		filterTierNames       = filterTierNames,
		filterSectionStartsec = filterSectionStartsec,
		filterSectionEndsec   = filterSectionEndsec,
		layerOrder            = layerOrder,
		mainTierNames         = mainTierNames,
		alignChars            = alignChars,
		alignModes            = alignModes,
		insertArrowStartsec   = insertArrowStartsec,
		insertArrowEndsec     = insertArrowEndsec,
		insertArrowTierName   = insertArrowTierName,
		symbolOrder           = symbolOrder,
		insertRows            = insertRows)
}

# The mark for the start of the numbering (option
# act.layout.numberstart.char): everything in front of it is printed
# without line numbers, the line it stands in is line 01. Inside a verbal
# annotation the annotation is cut in two at the mark, so the second part
# starts a line of its own in both modes (gat: one line per annotation;
# mondada: a numbered row never joins an unnumbered one). The first mark
# of the verbal tiers counts, a further one is flagged for the report; the
# mark is never printed, wherever it stands.
.number_start_split <- function(ann) {
	ann$format.before.numbering <- FALSE
	ann$format.number.start.extra <- FALSE
	mark <- getOption("act.layout.numberstart.char", "\u2460")
	if (length(mark) != 1 || is.na(mark) || !nzchar(mark) || nrow(ann) == 0) return(ann)
	holds <- !is.na(ann$content) &
		stringr::str_detect(ann$content, stringr::fixed(mark))
	if (!any(holds)) return(ann)
	in_main <- which(holds & ann$format.is.main)
	from_time <- NA_real_
	if (length(in_main) > 0) {
		first <- in_main[order(ann$startsec[in_main], in_main)][1]
		graphemes <- helper_text_graphemes_split(ann$content[first])
		at <- which(graphemes == mark)[1]
		ann$format.number.start.extra[setdiff(in_main, first)] <- TRUE
		if (sum(graphemes == mark) > 1L) ann$format.number.start.extra[first] <- TRUE
		before <- graphemes[seq_len(at - 1L)]
		after <- graphemes[seq_len(length(graphemes) - at) + at]
		talk <- function(g) any(!stringr::str_detect(g[g != mark], "^\\s$"))
		if (talk(before) && talk(after)) {
			cut <- ann$startsec[first] + (ann$endsec[first] - ann$startsec[first]) *
				(at - 1L) / max(length(graphemes) - 1L, 1L)
			second <- ann[first, , drop = FALSE]
			second$content <- paste(after, collapse = "")
			second$startsec <- cut
			ann$content[first] <- paste(before, collapse = "")
			ann$endsec[first] <- cut
			ann <- rbind(ann, second)
			from_time <- cut
		} else if (talk(before)) {
			# the mark closes its annotation: the next line is line 01
			from_time <- ann$endsec[first]
		} else {
			from_time <- ann$startsec[first]
		}
	}
	ann$content <- stringr::str_replace_all(ann$content, stringr::fixed(mark), "")
	if (!is.na(from_time)) {
		ann$format.before.numbering <- ann$startsec < from_time - 1e-9
	}
	ann
}

# The table marks (option act.layout.table.char) of the verbal annotations in
# print order: one row per mark with the row of ann, its place in the
# graphemes, its time by its share of the letters, and whether it forms a
# pair with a line break mark (nothing or only blanks between the two, either
# order). The caller that builds insert rows counts the marks with the same
# function, so both mean the same mark by a number.
.table_marks_find <- function(ann, is_main = rep(TRUE, nrow(ann))) {
	found <- data.frame(mark = integer(0), row = integer(0), at = integer(0), pair_at = integer(0),
	                    tierName = character(0), annotationID = integer(0), startsec = numeric(0),
	                    sec = numeric(0), place = numeric(0), pair = logical(0), stringsAsFactors = FALSE)
	mark <- getOption("act.layout.table.char", "\u25a6")
	if (length(mark) != 1 || is.na(mark) || !nzchar(mark) || nrow(ann) == 0) return(found)
	breaks <- unique(c(getOption("act.layout.linebreak.char", HARD_BREAK_CHAR), HARD_BREAK_CHAR))
	rows <- which(is_main %in% TRUE & !is.na(ann$content) &
		stringr::str_detect(ann$content, stringr::fixed(mark)))
	rows <- rows[order(ann$startsec[rows], rows)]
	parts <- lapply(rows, function(r) {
		graphemes <- helper_text_graphemes_split(ann$content[r])
		at <- which(graphemes == mark)
		blank <- stringr::str_detect(graphemes, "^\\s$")
		# the time of a mark by the letters in front of it: the engine finds the
		# printed place of a time the same way. `place` lies inside the letter that
		# follows the mark, so the mark counts for the printed line of that word.
		letter <- stringr::str_detect(graphemes, "^[\\p{L}\\p{N}]$")
		letters <- sum(letter)
		before <- vapply(at, function(a) sum(letter[seq_len(a)]), numeric(1))
		share <- function(count) if (letters == 0L) rep(0, length(count)) else pmax(count, 0) / letters
		pair_at <- vapply(at, function(a) {
			left <- a - 1L
			while (left >= 1L && blank[left]) left <- left - 1L
			right <- a + 1L
			while (right <= length(graphemes) && blank[right]) right <- right + 1L
			if (right <= length(graphemes) && graphemes[right] %in% breaks) right
			else if (left >= 1L && graphemes[left] %in% breaks) left
			else NA_integer_
		}, integer(1))
		data.frame(mark = NA_integer_, row = r, at = at, pair_at = pair_at,
		           tierName = as.character(ann$tierName[r]),
		           annotationID = if (is.null(ann$annotationID)) NA_integer_ else ann$annotationID[r],
		           startsec = ann$startsec[r],
		           sec = ann$startsec[r] + (ann$endsec[r] - ann$startsec[r]) * share(before),
		           place = ann$startsec[r] + (ann$endsec[r] - ann$startsec[r]) * share(pmin(before + 0.5, letters - 0.5)),
		           pair = !is.na(pair_at), stringsAsFactors = FALSE)
	})
	if (length(parts) == 0) return(found)
	found <- do.call(rbind, parts)
	found$mark <- seq_len(nrow(found))
	found
}

# The table mark is never printed. Alone it changes nothing else: the block
# stays whole and the table stands after it. As a pair with a line break mark
# and with a table to show, the annotation is cut in two at the pair, so the
# table stands between the parts and the second part begins a row of its own
# with the speaker named again (user 24.12.2026). A pair at the edge of an
# annotation cuts nothing: the next row of the tier begins anew. A pair
# without a table keeps its line break mark, which breaks as ever.
.table_mark_split <- function(ann, marks_used = NULL) {
	ann$format.table.break <- FALSE
	marks <- .table_marks_find(ann, ann$format.is.main)
	mark <- getOption("act.layout.table.char", "\u25a6")
	valid <- length(mark) == 1 && !is.na(mark) && nzchar(mark)
	marks$used <- marks$mark %in% marks_used
	marks$cut <- rep(FALSE, nrow(marks))
	breaks <- unique(c(getOption("act.layout.linebreak.char", HARD_BREAK_CHAR), HARD_BREAK_CHAR))
	added <- list()
	for (r in unique(marks$row)) {
		own <- marks[marks$row == r & marks$pair & marks$used, , drop = FALSE]
		if (nrow(own) == 0) next
		graphemes <- helper_text_graphemes_split(ann$content[r])
		silent <- graphemes == mark | graphemes %in% breaks | stringr::str_detect(graphemes, "^\\s$")
		piece <- rep(1L, length(graphemes))
		drop <- rep(FALSE, length(graphemes))
		times <- ann$startsec[r]
		begins_anew <- FALSE
		next_anew <- FALSE
		for (k in seq_len(nrow(own))) {
			from <- min(own$at[k], own$pair_at[k])
			to <- max(own$at[k], own$pair_at[k])
			drop[from:to] <- TRUE
			talk_before <- any(!silent[seq_len(from - 1L)] & piece[seq_len(from - 1L)] == max(piece))
			after <- seq_len(length(graphemes) - to) + to
			talk_after <- any(!silent[after])
			if (talk_before && talk_after) {
				piece[after] <- max(piece) + 1L
				times <- c(times, own$sec[k])
				marks$cut[marks$mark == own$mark[k]] <- TRUE
			} else if (talk_after) {
				if (max(piece) == 1L) begins_anew <- TRUE
			} else if (talk_before) {
				next_anew <- TRUE
			}
		}
		text_of <- function(p) paste(graphemes[piece == p & !drop], collapse = "")
		times <- c(times, ann$endsec[r])
		if (begins_anew) ann$format.table.break[r] <- TRUE
		for (p in seq_len(max(piece))[-1]) {
			second <- ann[r, , drop = FALSE]
			second$content <- text_of(p)
			second$startsec <- times[p]
			second$endsec <- times[p + 1L]
			second$format.table.break <- TRUE
			added[[length(added) + 1L]] <- second
		}
		if (next_anew) {
			later <- which(ann$format.is.main & ann$tierName == ann$tierName[r] &
				ann$startsec >= ann$endsec[r] - 1e-9 & seq_len(nrow(ann)) != r)
			if (length(later) > 0) ann$format.table.break[later[which.min(ann$startsec[later])]] <- TRUE
		}
		ann$content[r] <- text_of(1L)
		ann$endsec[r] <- times[2]
	}
	if (length(added) > 0) ann <- rbind(ann, do.call(rbind, added))
	if (valid) ann$content <- stringr::str_replace_all(ann$content, stringr::fixed(mark), "")
	attr(ann, "table_marks") <- marks[, c("mark", "tierName", "annotationID", "startsec", "sec", "place", "pair", "used", "cut")]
	ann
}

# Works on a resolved layout (see .style_layout), so export_docx and
# export_txt render with the layout they already validated and resolved.
.layout_render <- function(t, l,
                           filterTierNames       = NULL,
                           filterSectionStartsec = NULL,
                           filterSectionEndsec   = NULL,
                           layerOrder            = NULL,
                           mainTierNames         = NULL,
                           alignChars            = NULL,
                           alignModes            = NULL,
                           insertArrowStartsec   = NA_real_,
                           insertArrowEndsec     = NA_real_,
                           insertArrowTierName   = NA_character_,
                           symbolOrder           = NULL,
                           insertRows            = NULL) {
	profile <- .layout_style(l)
	symbol_order <- .layout_symbol_order(symbolOrder)
	advanced <- profile$advanced
	layout_mode <- .layout_mode_of(l)
	label_mode <- getOption("act.layout.label.mode", "mondada")
	if (!identical(label_mode, "always")) label_mode <- "mondada"
	wrap_marker <- getOption("act.layout.wrap.marker", "mondada")
	if (!identical(wrap_marker, "arrow")) wrap_marker <- "mondada"

	t <- .layout_filter_transcript(t, l, filterTierNames,
	                               filterSectionStartsec, filterSectionEndsec)
	if (nrow(t@annotations) == 0) {
		empty <- list(lines = character(0), plan = NULL, result = NULL,
		            transcript = t, engineWidth = NA_integer_,
		            layoutMode = layout_mode,
		            anchors = .layout_collect_anchors(NULL),
		            pairs = .layout_empty_pairs(),
		            matches = .layout_empty_matches())
		if (!is.null(insertRows)) empty$inserts <- .layout_inserts(NULL, NULL, insertRows, layout_mode)
		return(empty)
	}
	# the table marks that have a table to show: only they cut their annotation
	table_marks_used <- if (is.data.frame(insertRows) && !is.null(insertRows$mark) && !is.null(insertRows$anchor)) {
		suppressWarnings(as.integer(insertRows$mark[insertRows$anchor %in% "mark"]))
	} else {
		NULL
	}
	run <- function(number_width_min) {
		prep <- prepare_annotations_new(t, l, layout_mode = layout_mode,
		                                fig_replace = advanced$fig.replace,
		                                fig_zero = advanced$fig.zero,
		                                fig_tier_regex = getOption("act.tier.stills.name.regex", "^stills(#|$)"),
		                                main_tier_names = mainTierNames,
		                                align_chars = alignChars,
		                                align_modes = alignModes,
		                                number_width_min = number_width_min,
		                                mm_tier_regex = getOption("act.tier.multimodal.name.regex", "#mm[0-9]*$"),
		                                arrow_startsec = insertArrowStartsec,
		                                arrow_endsec = insertArrowEndsec,
		                                arrow_tier = insertArrowTierName,
		                                table_marks_used = table_marks_used)
		.layout_progress_start()
		on.exit(.layout_progress_clear(), add = TRUE)
		.PASS$parts_last <- NULL
		result <- align_and_render(prep$engine_ann, prep$engine_width,
		                           arrow_mode = prep$arrow_mode,
		                           verbal_align = isTRUE(l[["brackets.align"]]),
		                           layout_mode = layout_mode,
		                           symbol_merge = isTRUE(l[["symbol.merge"]]),
		                           time_tolerance = advanced$tolerance.gesture,
		                           time_tolerance_point = advanced$tolerance.point,
		                           min_description = advanced$min.description,
		                           symbol_order = symbol_order,
		                           layer_order = layerOrder,
		                           layer_rows = advanced$layer.rows)
		parts_last <- .PASS$parts_last
		.PASS$parts_last <- NULL
		attr(result, "acronym_same") <- prep$acronym_same
		.layout_progress_span(95, 100)
		.layout_progress_at(0)
		plan <- interleave_layer_lines(result, advanced$max.span.blocks,
		                               text_width = prep$engine_width,
		                               embed_overlaps = identical(layout_mode, "mondada"),
		                               label_mode = label_mode,
		                               layer_order = layerOrder,
		                               wrap_marker = wrap_marker,
		                               layer_at_fragment_end = identical(layout_mode, "mondada"),
		                               layer_rows = advanced$layer.rows)
		plan <- .apply_main_sigles(plan, result)
		plan <- .close_brackets_at_margin(plan, result, prep$engine_width)
		plan <- .apply_resume_markers(plan, result, prep$engine_width)
		if (identical(layout_mode, "mondada")) {
			plan <- apply_mondada_line_numbers(plan, result,
			                                   offset = prep$number_offset,
			                                   slot_width = prep$number_width)
		}
		if (!isFALSE(advanced[["span.reference"]])) {
			plan <- .apply_span_line_reference(plan, result, prep$engine_width)
		}
		plan <- .apply_figure_caption(plan, result, if (is.character(advanced[["figure.caption"]])) advanced[["figure.caption"]][1] else "", prep$engine_width)
		plan <- .apply_fill_at_width(plan, result, prep$engine_width)
		plan <- .apply_closing_arrow(plan, result)
		plan <- .layout_arrow_apply(plan, result, prep$arrow_field, insertArrowStartsec,
		                            insertArrowEndsec, insertArrowTierName)
		.layout_progress_end()
		list(prep = prep, result = result, plan = plan, parts = parts_last)
	}
	out <- run(0L)
	# score mode: the number slot was sized from the annotation count; when
	# the printed lines need more digits, render again with the wider slot
	# so the wrapping and every aligned layer line account for it
	need <- attr(out$plan, "number_digits")
	if (!is.null(need) && need > out$prep$number_width) out <- run(need)
	prep <- out$prep; result <- out$result; plan <- out$plan
	# insert rows stand beside the plan: the print without them is the same print
	inserts <- if (is.null(insertRows)) NULL else .layout_inserts(plan, result, insertRows, layout_mode, prep$table_marks)
	keyed <- .layout_assemble_lines(plan, result, layout_mode,
	                                space_lines = isTRUE(profile$space.lines), inserts = inserts, keys = TRUE)
	lines <- keyed$lines
	keys <- .layout_line_keys(lines, plan, result, keyed$from, out$parts)
	out <- list(lines = lines, plan = plan, result = result, transcript = t,
	     engineWidth = prep$engine_width, layoutMode = layout_mode,
	     anchors = .layout_collect_anchors(result),
	     pairs = attr(result, "bracket_pairs"),
	     matches = attr(result, "mm_matches"),
	     tableMarks = prep$table_marks)
	if (!is.null(inserts)) out$inserts <- inserts
	out$lineIds <- keys$ids
	out$lineBodies <- keys$bodies
	out$lineParts <- keys$parts
	out$partsSet <- keys$set
	out
}

#' Anchor positions of a rendered transcript
#'
#' Returns the anchor specification of every rendered row: which symbol of
#' which layer row targets which column and line of its verbal source row.
#' Intended for viewers that draw or edit aligned transcripts.
#'
#' @inheritParams helper_layout_render
#'
#' @return Data.frame with one row per anchored symbol (columns include
#' \code{row}, \code{tierName}, \code{char}, \code{occurrence},
#' \code{target_col}, \code{target_line}, \code{source_row},
#' \code{prefix_width}, \code{type}, \code{status}, \code{pair_id},
#' \code{source_occurrence}). \code{target_col} counts from the text body
#' of the source row - line number and speaker sigle are already
#' subtracted; their width is reported in \code{prefix_width}.
#' \code{status} tells how a symbol was placed: \code{"placed"} (its
#' counterpart is typed in the verbal line), \code{"flush_leading"}
#' (leading symbol without a typed counterpart), \code{"no_match"} (no
#' time-matched main symbol), \code{"target_dropped"} (matched symbol not
#' present in the rendered line), \code{"beyond_width"} (target outside
#' the wrap width). Only \code{"placed"} stands for a typed pair; a
#' \code{"flush_leading"} or \code{"no_match"} symbol that leads its
#' annotation may still carry a \code{target_col}, the place of its time. \code{pair_id} joins the two brackets of one overlap
#' pair; \code{source_occurrence} is the bracket occurrence in the source
#' row.
#'
#' @export
helper_layout_anchors <- function(t,
                                  filterTierNames       = NULL,
                                  filterSectionStartsec = NULL,
                                  filterSectionEndsec   = NULL,
                                  layerOrder            = NULL,
                                  mainTierNames         = NULL,
                                  alignChars            = NULL,
                                  alignModes            = NULL,
                                  style                 = NULL,
                                  symbolOrder           = NULL) {
	rendered <- helper_layout_render(t,
		filterTierNames       = filterTierNames,
		filterSectionStartsec = filterSectionStartsec,
		filterSectionEndsec   = filterSectionEndsec,
		layerOrder            = layerOrder,
		mainTierNames         = mainTierNames,
		alignChars            = alignChars,
		alignModes            = alignModes,
		style                 = style,
		symbolOrder           = symbolOrder)
	if (!is.null(rendered$result)) {
		.layout_warn_no_main(rendered$result$is_main)
	}
	rendered$anchors
}

#' Overlap bracket pairs of a transcript
#'
#' Computes which opening and closing overlap brackets of the verbal tiers
#' belong together, without rendering. Row indices refer to the engine
#' frame returned in the \code{ann} element.
#'
#' @inheritParams helper_layout_render
#'
#' @return List with the engine frame \code{ann} and the data.frame
#' \code{pairs} (columns \code{i_row}, \code{i_occurrence},
#' \code{j_row}, \code{j_occurrence}).
#'
#' @export
helper_layout_bracket_pairs <- function(t,
                                        filterTierNames       = NULL,
                                        filterSectionStartsec = NULL,
                                        filterSectionEndsec   = NULL,
                                        mainTierNames         = NULL,
                                        alignChars            = NULL,
                                        alignModes            = NULL,
                                        style                 = NULL) {
	l <- .style_layout(style)
	layout_mode <- .layout_mode_of(l)
	t <- .layout_filter_transcript(t, l, filterTierNames,
	                               filterSectionStartsec, filterSectionEndsec)
	if (nrow(t@annotations) == 0) {
		return(list(ann = NULL,
		            pairs = data.frame(i_row = integer(0),
		                               i_occurrence = integer(0),
		                               j_row = integer(0),
		                               j_occurrence = integer(0))))
	}
	frame <- .layout_frame(t, l, layout_mode,
	                       mainTierNames = mainTierNames,
	                       alignChars = alignChars,
	                       alignModes = alignModes)
	list(ann = frame$ann, pairs = compute_bracket_pairs(frame$ann))
}

# Two typed marks side by side ('HOM||'), where one tier has a seam (an action ends, the next begins) and an action
# of another tier begins at the same time: the end and the start of the one tier share the first mark, the other
# tier has the second (two typed marks: each tier its own; user 30.12.2026, 208_001 at 298.153). Matched row by
# row, the start at the seam took the second mark, and the other tier was given that mark too. For the validation.
.matches_seam_one_mark <- function(matches, ann) {
	if (nrow(matches) < 3L) return(matches)
	keys <- paste(matches$main_row, matches$char, matches$main_occurrence)
	tier <- as.character(ann$tierName[matches$layer_row])
	for (b in seq_len(nrow(matches))) {
		if (matches$layer_occurrence[b] != 1L || matches$main_occurrence[b] < 2L || identical(ann$align_mode[matches$layer_row[b]], "point")) next
		if (!any(keys == keys[b] & tier != tier[b])) next
		before <- paste(matches$main_row[b], matches$char[b], matches$main_occurrence[b] - 1L)
		closing <- which(keys == before & tier == tier[b] & matches$layer_row != matches$layer_row[b] &
			abs(ann$endsec[matches$layer_row] - ann$startsec[matches$layer_row[b]]) <= .MARK_SEAM)
		if (length(closing) != 1L || any(keys == before & tier != tier[b])) next
		at <- which(helper_text_graphemes_split(ann$content[matches$main_row[b]]) == matches$char[b])
		if (length(at) < matches$main_occurrence[b] || at[matches$main_occurrence[b]] != at[matches$main_occurrence[b] - 1L] + 1L) next
		matches$main_occurrence[b] <- matches$main_occurrence[b] - 1L
		keys[b] <- before
	}
	matches
}

# A layer mark left without a verbal mark stands at the same moment as a mark of the same character that has one
# (two actions that meet, of one tier or of two): the two are one boundary and share the verbal mark. The matching
# gives a mark to the one it meets first and may take it for another pair later (211_008: the beginning of
# 'releases DP' at the end of 'freeze in position', another tier). Only for the validation; the print sets its marks
# by the lines.
.matches_share_moment <- function(matches, ann) {
	if (is.null(ann$symbol_times_table) || nrow(matches) == 0L) return(matches)
	layer <- which(!(ann$is_main %in% TRUE) & !is.na(ann$align_chars) & !(ann$align_mode %in% "point"))
	marks <- do.call(rbind, lapply(layer, function(r) {
		times <- ann$symbol_times_table[[r]]
		if (is.null(times) || nrow(times) == 0L) return(NULL)
		times <- times[times$char %in% strsplit(ann$align_chars[r], "")[[1]], , drop = FALSE]
		if (nrow(times) == 0L) return(NULL)
		data.frame(layer_row = r, char = times$char, layer_occurrence = times$occurrence, time = times$time)
	}))
	if (is.null(marks)) return(matches)
	at <- match(paste(marks$layer_row, marks$char, marks$layer_occurrence),
		paste(matches$layer_row, matches$char, matches$layer_occurrence))
	added <- list()
	for (k in which(is.na(at))) {
		apart <- abs(marks$time - marks$time[k])
		twins <- which(!is.na(at) & marks$char == marks$char[k] & apart <= .MARK_SEAM)
		if (length(twins) == 0L) next
		twin <- matches[at[twins[which.min(apart[twins])]], , drop = FALSE]
		twin$layer_row <- marks$layer_row[k]
		twin$layer_occurrence <- marks$layer_occurrence[k]
		added[[length(added) + 1L]] <- twin
	}
	if (length(added) > 0L) matches <- rbind(matches, do.call(rbind, added))
	# ... and a mark that shares its verbal mark with a mark of another moment, while its twin in time stands at a
	# verbal mark of its own, goes to the twin ('HOM||bros': the end at 298.071 and the beginning of the other tier at
	# 298.153 on the first mark, the beginning of this tier at 298.153 on the second; 208_001)
	at <- match(paste(matches$layer_row, matches$char, matches$layer_occurrence), paste(marks$layer_row, marks$char, marks$layer_occurrence))
	time <- marks$time[at]
	verbal <- paste(matches$main_row, matches$char, matches$main_occurrence)
	for (k in which(!is.na(time))) {
		group <- which(verbal == verbal[k] & !is.na(time))
		if (all(abs(time[group] - time[k]) <= .MARK_SEAM)) next
		# the mark belongs to the moment most of them stand at (of equal ones the first): only the others go
		beside <- vapply(group, function(o) sum(abs(time[group] - time[o]) <= .MARK_SEAM), integer(1))
		owner <- group[order(-beside, time[group])][1]
		if (abs(time[k] - time[owner]) <= .MARK_SEAM) next
		twins <- which(verbal != verbal[k] & matches$char == matches$char[k] & !is.na(time) & abs(time - time[k]) <= .MARK_SEAM)
		if (length(twins) == 0L) next
		alone <- vapply(twins, function(o) all(abs(time[verbal == verbal[o] & !is.na(time)] - time[o]) <= .MARK_SEAM), logical(1))
		if (!any(alone)) next
		twin <- twins[alone][1]
		matches$main_row[k] <- matches$main_row[twin]
		matches$main_occurrence[k] <- matches$main_occurrence[twin]
		verbal[k] <- verbal[twin]
	}
	matches
}

#' Multimodal symbol matches of a transcript
#'
#' Matches every multimodal layer symbol to its verbal main symbol by time,
#' without rendering. Row indices refer to the engine frame returned in the
#' \code{ann} element.
#'
#' @inheritParams helper_layout_render
#'
#' @return List with the engine frame \code{ann} and the data.frame
#' \code{matches} (columns \code{layer_row}, \code{char},
#' \code{layer_occurrence}, \code{main_row}, \code{main_occurrence}).
#'
#' @export
helper_layout_symbol_matches <- function(t,
                                         filterTierNames       = NULL,
                                         filterSectionStartsec = NULL,
                                         filterSectionEndsec   = NULL,
                                         mainTierNames         = NULL,
                                         alignChars            = NULL,
                                         alignModes            = NULL,
                                         style                 = NULL) {
	l <- .style_layout(style)
	layout_mode <- .layout_mode_of(l)
	t <- .layout_filter_transcript(t, l, filterTierNames,
	                               filterSectionStartsec, filterSectionEndsec)
	if (nrow(t@annotations) == 0) {
		return(list(ann = NULL,
		            matches = data.frame(layer_row = integer(0),
		                                 char = character(0),
		                                 layer_occurrence = integer(0),
		                                 main_row = integer(0),
		                                 main_occurrence = integer(0),
		                                 shared = logical(0))))
	}
	# In gat the print joins the actions of one tier that follow each other in one annotation line into one layer row.
	# The validation reads this result per annotation: a row of several annotations gave one row with three marks where
	# two rows with four were expected, and the seam was reported as a missing partner (mica, 28.12.2026).
	frame <- .layout_frame(t, l, layout_mode,
	                       mainTierNames = mainTierNames,
	                       alignChars = alignChars,
	                       alignModes = alignModes, layer_join = FALSE)
	.layout_warn_no_main(frame$ann$is_main)
	ref_main <- resolve_reference_main(frame$ann)
	# ... and no mark is shared across a gap: the print lets two actions up to 0.5 s apart share one verbal mark, the
	# validation reports the gap ('Close the gap', user 08.12.2026); only a seam (0.02 s) shares
	matches <- compute_mm_symbol_matches(frame$ann, ref_main,
		tier_wide = TRUE, seam_tolerance = .MARK_SEAM, time_guard = identical(layout_mode, "mondada"), share_twins = TRUE)
	ann_out <- attr(matches, "ann_updated")
	if (is.null(ann_out)) ann_out <- frame$ann
	matches <- .matches_share_moment(matches, ann_out)
	matches <- .matches_seam_one_mark(matches, ann_out)
	# one verbal mark may stand for several layer marks: two actions of one tier that meet there, or actions of two tiers
	# that begin or end together (user 16.12.2026). `shared` names the rows whose verbal mark a row of ANOTHER tier has
	# too; the seam inside one tier (its end and its next start at one mark) is not shared (user 30.12.2026).
	verbal_mark <- paste(matches$main_row, matches$char, matches$main_occurrence)
	layer_tier <- as.character(ann_out$tierName[matches$layer_row])
	matches$shared <- vapply(seq_len(nrow(matches)), function(k) any(verbal_mark == verbal_mark[k] & layer_tier != layer_tier[k]), logical(1))
	list(ann = ann_out, matches = matches)
}

.layout_collect_anchors <- function(result) {
	empty <- data.frame(row = integer(0), tierName = character(0),
	                    char = character(0), occurrence = integer(0),
	                    target_col = integer(0), target_line = integer(0),
	                    source_row = integer(0), prefix_width = integer(0),
	                    type = character(0), status = character(0),
	                    pair_id = integer(0), source_occurrence = integer(0),
	                    stringsAsFactors = FALSE)
	if (is.null(result)) return(empty)
	prefix_width <- nchar(result$prefix_first)
	prefix_width[is.na(result$prefix_first)] <- 0L
	collected <- list()
	for (i in seq_len(nrow(result))) {
		spec <- result$anchor_specs[[i]]
		if (is.null(spec) || nrow(spec) == 0) next
		spec$row <- i
		spec$tierName <- result$tierName[i]
		spec$prefix_width <- ifelse(is.na(spec$source_row), 0L,
		                            prefix_width[spec$source_row])
		spec$target_col <- spec$target_col - spec$prefix_width
		collected[[length(collected) + 1]] <- spec
	}
	if (length(collected) == 0) return(empty)
	do.call(rbind, collected)
}

.layout_empty_pairs <- function() {
	data.frame(i_row = integer(0), i_occurrence = integer(0),
	           j_row = integer(0), j_occurrence = integer(0))
}

.layout_empty_matches <- function() {
	data.frame(layer_row = integer(0), char = character(0),
	           layer_occurrence = integer(0),
	           main_row = integer(0), main_occurrence = integer(0))
}

.layout_warn_no_main <- function(is_main) {
	if (length(is_main) > 0 && !any(is_main, na.rm = TRUE)) {
		cli::cli_warn(paste0(
			"No main tiers known - pass mainTierNames or set is.main.tier ",
			"in the styles table. Anchors will be missing or wrong."))
	}
	invisible(NULL)
}

# Collected end-of-export warnings (mixed wrap, unmatched symbols) - one
# block per affected annotation: the layer annotation and its main annotation
# with their full text, then one short line per problem (user 07.12.2026: the
# concrete annotations instead of a long explanation).
report_render_warnings <- function(result, transcript_name = "") {
	for (same in .acronym_same_text(attr(result, "acronym_same"))) {
		cli::cli_alert_warning(if (nzchar(transcript_name)) "{transcript_name}: {same}" else "{same}")
	}
	warnings <- attr(result, "render_warnings")
	if (is.null(warnings) || length(warnings) == 0) return(invisible(NULL))

	cli::cli_alert_warning(
		"{length(warnings)} alignment anchor{?s} could not be aligned in transcript {transcript_name}:")

	rows <- vapply(warnings, function(w) w$row, numeric(1))
	for (row in unique(rows)) {
		entries <- warnings[rows == row]
		first <- entries[[1]]
		has_main <- !is.null(first$main_tier) && !is.na(first$main_tier)
		tier_width <- max(nchar(first$tier), if (has_main) nchar(first$main_tier) else 0L)
		cli::cli_code(" ")
		cli::cli_verbatim(sprintf("  %s  %s - %s",
			formatC(first$tier, width = -tier_width),
			helper_time_format(first$startsec),
			helper_time_format(first$endsec)))
		cli::cli_verbatim(paste0("  ", .warning_text(first$content)))
		if (has_main) {
			cli::cli_verbatim(sprintf("  %s  %s - %s",
				formatC(first$main_tier, width = -tier_width),
				helper_time_format(first$main_startsec),
				helper_time_format(first$main_endsec)))
			cli::cli_verbatim(paste0("  ", .warning_text(first$main_content)))
		}

		kinds <- vapply(entries, function(w) w$kind, character(1))
		if (any(kinds == "unmatched_symbol")) {
			unmatched <- entries[kinds == "unmatched_symbol"]
			symbol_chars <- vapply(unmatched, function(w) w$char, character(1))
			occurrences <- vapply(unmatched, function(w) w$occurrence, numeric(1))
			partner <- if (has_main) paste0(" in ", first$main_tier) else " in the main annotation"
			for (symbol_char in unique(symbol_chars)) {
				occ_label <- paste(sort(occurrences[symbol_chars == symbol_char]),
				                   collapse = ", ")
				cli::cli_verbatim(sprintf("  \"%s\" no. %s has no partner%s",
					symbol_char, occ_label, partner))
			}
		}
		if (any(kinds == "mixed_wrap")) {
			mixed <- entries[kinds == "mixed_wrap"]
			for (symbol_char in unique(vapply(mixed, function(w) w$char, character(1)))) {
				cli::cli_verbatim(sprintf(
					"  \"%s\" lies beyond the line width - turn on wrapping or widen the transcript",
					symbol_char))
			}
		}
	}
	cli::cli_code(" ")
	invisible(NULL)
}

# The console sentence of a clash of acronyms, with the width that separates
# the persons where one does.
.acronym_same_text <- function(same) {
	if (length(same) == 0) return(character(0))
	need <- attr(same, "width")
	text <- as.character(same)
	if (length(need) != length(text)) return(text)
	fix <- !is.na(need)
	text[fix] <- paste0(text[fix], " - set the acronym width of the transcript profile '",
	                    attr(same, "profile"), "' to ", need[fix],
	                    " (now ", attr(same, "width_now"), ")")
	text
}

.warning_text <- function(x) {
	if (is.null(x) || length(x) == 0 || is.na(x)) "" else x
}

# an action that begins where the action before it of the same tier ends, typed with its closing mark only
# ('|...|' then 'touches ...|', 208_001): it gets the opening mark, so that two verbal marks side by side find
# the end of the first and the beginning of the second action (user 25.12.2026)
.seam_open_mark_supplied <- function(ann, anchor_char_set) {
	rows <- which(!ann$is_main & !is.na(ann$align_mode) & ann$align_mode == "bracket")
	for (tier in unique(as.character(ann$tierName[rows]))) {
		of_tier <- rows[as.character(ann$tierName[rows]) == tier]
		of_tier <- of_tier[order(ann$startsec[of_tier])]
		for (p in seq_along(of_tier)[-1L]) {
			before <- of_tier[p - 1L]; here <- of_tier[p]
			if (abs(ann$startsec[here] - ann$endsec[before]) > 0.02) next
			last <- stringr::str_sub(stringr::str_trim(ann$content[before]), -1L, -1L)
			text <- stringr::str_trim(ann$content[here])
			if (!(last %in% anchor_char_set) || stringr::str_sub(text, 1L, 1L) %in% anchor_char_set) next
			if (!identical(stringr::str_sub(text, -1L, -1L), last)) next
			# only where the talk of that moment carries two of the mark side by side (blanks, '_', '=' or other marks between)
			seam <- ann$startsec[here]
			talk <- which(ann$is_main & ann$startsec - 0.02 <= seam & ann$endsec + 0.02 >= seam)
			between <- paste0("[", paste(stringr::str_escape(setdiff(anchor_char_set, last)), collapse = ""), "_=\\s]*")
			if (!any(stringr::str_detect(ann$content[talk], paste0(stringr::str_escape(last), between, stringr::str_escape(last))))) next
			ann$content[here] <- paste0(last, ann$content[here])
		}
	}
	ann
}

# The sides of all verbal marks of one character: .adjacent_mark_cost() saw only the marks still free, and the
# second of two marks was no second any more once another row had taken the first (205_016).
.adjacent_mark_sides <- function(main_all, ann) {
	k <- nrow(main_all)
	key <- paste(main_all$row, main_all$char, main_all$occurrence)
	if (k < 2L) return(list(key = key, first = rep(FALSE, k), second = rep(FALSE, k)))
	flagged <- .adjacent_mark_cost(main_all[1, , drop = FALSE], main_all, 1, ann, sides = TRUE)
	list(key = key, first = flagged$first, second = flagged$second)
}
# two equal verbal marks side by side: the first ends an annotation, the second begins the next one (user 25.12.2026, 208_001 'HOM||')
.adjacent_mark_cost <- function(seg_layer, seg_main, cost, ann = NULL, sides = FALSE) {
	n <- nrow(seg_layer); k <- nrow(seg_main)
	extra <- matrix(0, n, k)
	if (isTRUE(sides)) seg_main$side_first <- seg_main$side_second <- NULL
	if (!isTRUE(sides) && k == 1L && !is.null(seg_main$side_first)) {
		opens <- (seg_layer$time - seg_layer$fragment_start) < (seg_layer$fragment_end - seg_layer$time)
		opens[is.na(opens)] <- FALSE
		if ((seg_main$side_first %in% TRUE) && !(seg_main$side_second %in% TRUE)) extra[opens, 1L] <- cost
		if ((seg_main$side_second %in% TRUE) && !(seg_main$side_first %in% TRUE)) extra[!opens, 1L] <- cost
		return(extra)
	}
	if (n == 0L || k < 2L) return(extra)
	second <- c(FALSE, seg_main$row[-1L] == seg_main$row[-k] & seg_main$index[-1L] - seg_main$index[-k] == 1L)
	# the last mark of an annotation and the first mark of the next one of the tier, no gap between them, stand side by side too
	if (!is.null(ann)) for (j in 2:k) {
		up <- seg_main$row[j - 1L]; down <- seg_main$row[j]
		if (second[j] || up == down || !identical(as.character(ann$tierName[up]), as.character(ann$tierName[down])) ||
		    abs(ann$startsec[down] - ann$endsec[up]) > 0.02) next
		above <- helper_text_graphemes_split(stringr::str_trim(ann$content[up])); below <- helper_text_graphemes_split(stringr::str_trim(ann$content[down]))
		if (seg_main$index[j - 1L] >= length(helper_text_graphemes_split(stringr::str_trim(ann$content[up], side = "right"))) &&
		    identical(below[1], above[length(above)]) &&
		    seg_main$index[j] == 1L + nchar(ann$content[down]) - nchar(stringr::str_trim(ann$content[down], side = "left"))) second[j] <- TRUE
		# ... also with marks of other tiers beside them ("(0.7)+<U+2020>" | "+ahi va": the '+' typed at the end of the pause
		# closes, the one that begins the talk opens; 706_002)
		if (!second[j] && isTRUE(sides)) {
			beside <- c(unique(unlist(strsplit(ann$align_chars[!is.na(ann$align_chars)], ""))), "=", " ")
			upper <- helper_text_graphemes_split(ann$content[up]); lower <- helper_text_graphemes_split(ann$content[down])
			if (seg_main$index[j - 1L] <= length(upper) && seg_main$index[j] <= length(lower) &&
			    all(upper[seq_along(upper) > seg_main$index[j - 1L]] %in% beside) &&
			    all(lower[seq_len(seg_main$index[j] - 1L)] %in% beside)) second[j] <- TRUE
		}
	}
	# an underscore between two marks is no distance (two slurred words, user 25.12.2026)
	if (!is.null(ann)) for (j in 2:k) {
		if (second[j] || seg_main$row[j] != seg_main$row[j - 1L]) next
		between <- helper_text_graphemes_split(ann$content[seg_main$row[j]])
		gap <- (seg_main$index[j - 1L] + 1L):(seg_main$index[j] - 1L)
		if (seg_main$index[j] - seg_main$index[j - 1L] >= 2L && all(gap <= length(between)) &&
		    any(between[gap] == "_") && all(stringr::str_detect(between[gap], "^[_\\p{S}\\p{P}]$")) &&
		    !any(between[gap] %in% c("(", ")", ".", ",", ";", "?", "-", "[", "]", "<", ">"))) second[j] <- TRUE
	}
	# nor are the marks of other tiers and a latch between them ("|+%=|": the first closes, the second opens)
	if (!is.null(ann) && isTRUE(sides)) {
		other_marks <- c(unique(unlist(strsplit(ann$align_chars[!is.na(ann$align_chars)], ""))), "=")
		for (j in 2:k) {
			if (second[j] || seg_main$row[j] != seg_main$row[j - 1L] || seg_main$index[j] - seg_main$index[j - 1L] < 2L) next
			between <- helper_text_graphemes_split(ann$content[seg_main$row[j]])
			gap <- (seg_main$index[j - 1L] + 1L):(seg_main$index[j] - 1L)
			if (all(gap <= length(between)) && all(between[gap] %in% other_marks)) second[j] <- TRUE
		}
	}
	first <- c(second[-1L], FALSE)
	if (isTRUE(sides)) return(list(first = first, second = second))
	if (!is.null(seg_main$side_first)) { first <- first | (seg_main$side_first %in% TRUE); second <- second | (seg_main$side_second %in% TRUE) }
	opens <- (seg_layer$time - seg_layer$fragment_start) < (seg_layer$fragment_end - seg_layer$time)
	opens[is.na(opens)] <- FALSE; closes <- !opens
	extra[opens, first & !second] <- cost
	extra[closes, second & !first] <- cost
	extra
}
# A verbal mark at the edge of its annotation that one mark of the layer row meets exactly in time belongs to that
# mark: another mark of the row that only lies near it does not take it. The nearer mark took it and pushed the
# exact one on to the next verbal mark, as soon as an earlier row had not used the marks around (205_016: the
# start of a description without a verbal mark of its own took the mark that closes it, the closing mark went to
# the pause row below).
.exact_partner_cost <- function(seg_layer, seg_main, cost, tolerance = 0.05) {
	n <- nrow(seg_layer); k <- nrow(seg_main)
	extra <- matrix(0, n, k)
	if (n < 2L || k == 0L) return(extra)
	main_edge <- (seg_main$leading %in% TRUE) | (seg_main$trailing %in% TRUE)
	layer_edge <- abs(seg_layer$time - seg_layer$fragment_start) <= 1e-6 | abs(seg_layer$time - seg_layer$fragment_end) <= 1e-6
	layer_edge[is.na(layer_edge)] <- FALSE
	for (b in which(main_edge)) {
		apart <- abs(seg_layer$time - seg_main$time[b])
		if (!any(layer_edge & apart <= tolerance)) next
		# not where a second mark lies nearly as near: of "(0.6)|" + "|#S::EIS" the second was kept for the end 0.04 s
		# before it, and the beginning 0.06 s behind it, its partner, was turned away (702_001)
		if (any(apart > tolerance & apart <= 2 * tolerance)) next
		# Two verbal marks side by side at the seam of two annotations (one ends the first, one begins the next) and one
		# mark of the row exactly there: the mark that begins the next annotation stays open to an action that begins
		# behind it (203_047 "<break>\u25a1#jUnto": "pivots" begins 0.11 s behind the seam), not to one from before
		# the seam (205_016 "tro.|" + "(0.1)|").
		twins <- main_edge & abs(seg_main$time - seg_main$time[b]) <= 1e-6
		behind <- sum(twins) == 2L && isTRUE(seg_main$leading[b]) && any(seg_main$trailing[twins] %in% TRUE) &&
			sum(layer_edge & apart <= tolerance) == 1L
		extra[apart > tolerance & !(behind & seg_layer$time > seg_main$time[b]), b] <- cost
	}
	extra
}
# A verbal mark shared from another tier is open only to the layer mark of the time at which it was taken.
.twin_only_cost <- function(seg_layer, seg_main, tolerance) {
	extra <- matrix(0, nrow(seg_layer), nrow(seg_main))
	for (b in which(!is.na(seg_main$twin_time))) extra[abs(seg_layer$time - seg_main$twin_time[b]) > tolerance, b] <- 1e6
	extra
}

# ===== THE SEARCHES AROUND A PASS =====
# One pass (.render_pass()) lays out the whole table once. Some faults show only in the finished print: a
# description on two rows, a line beyond the width, a break that was not needed. A search reads the print, asks
# the pass for one change (the argument `asks`), runs the pass again and keeps the new print only when its counts
# are better (.print_count()). The searches are nested, the outer one first:
#
#   .align_and_render_once()     entry: the memo of the call, and the pass as a function of what is asked
#     .search_early_break()      an early break without need is taken back
#       .search_layer_lines()    three searches in a row, each on the print of the one before:
#         .search_wrap()           a description on two rows
#         .search_overlap_edge()   a line under an overlap bracket beyond the width
#         .search_split()          a description under two lines of talk
#           .search_shrink()     fill in front of a closing mark is given back
#             .render_pass()
#
# Every trial of an outer search runs the searches inside it from their start: they decide anew on the
# changed layout. A trial that stops with an error counts as "not better" and its hint is dropped.

# What the searches ask of a pass travels as one argument, `asks` (a list; a field that is NULL asks nothing):
#   fill_back       fill in front of a closing mark to give back   set by .search_shrink()
#                                                                  read by .search_shrink_apply()
#   mark_breaks     breaks asked in front of a mark                set by .search_wrap(), .search_split()
#                                                                  read by .search_wrap_asked()
#   bracket_breaks  breaks asked in front of an overlap bracket    set by .search_overlap_edge()
#                                                                  read by .search_overlap_edge_apply()
#   early_off       early breaks that are not set again            set by .search_early_break()
#                                                                  read by .search_early_break_off()
# A search hands the list on to the searches inside it and changes its own field only. Nothing of it is kept
# outside the call: a print that stops with an error leaves nothing behind for the next print.

.align_and_render_once <- function(ann, text_body_width, arrow_mode = "stem",
                                   verbal_align = TRUE, layout_mode = "gat",
                                   symbol_merge = FALSE, time_tolerance = 0.5,
                                   time_tolerance_point = 0.2,
                                   min_description = 10L, lone_symbol_fill = 2L,
                                   symbol_order = NULL, layer_order = NULL,
                                   layer_rows = "person", rect_off_start = character(0)) {
	.PASS$memo <- new.env(hash = TRUE, parent = emptyenv())
	on.exit(.PASS$memo <- NULL, add = TRUE)
	# one pass with these arguments and with what the searches ask of it
	pass <- function(asks) {
		.render_pass(ann, text_body_width, arrow_mode = arrow_mode, verbal_align = verbal_align,
			layout_mode = layout_mode, symbol_merge = symbol_merge, time_tolerance = time_tolerance,
			time_tolerance_point = time_tolerance_point, min_description = min_description,
			lone_symbol_fill = lone_symbol_fill, symbol_order = symbol_order, layer_order = layer_order,
			layer_rows = layer_rows, rect_off_start = rect_off_start, asks = asks)
	}
	.search_early_break(pass, width = text_body_width, mondada = identical(layout_mode, "mondada"))
}

# The second rows made for a closing mark (wrap_lines) that stay second rows in the print. A row of nothing but fill
# and the closing mark is written into the row above when the text there ends in front of that mark
# (interleave_layer_lines(): "+BA swd->" above "------+" prints as "+BA swd------+"); counted, a search broke
# the verbal line for a description that stood on one row (a break typed in the layer in front of its mark).
.wrap_lines_kept <- function(a) {
	if (is.null(a$wrap_lines)) return(list())
	lapply(seq_len(nrow(a)), function(i) {
		w <- a$wrap_lines[[i]]
		if (length(w) == 0L) return(w)
		lines <- a$rendered_lines[[i]]
		pad <- nchar(a$prefix_cont[i])
		joined <- vapply(w, function(line) {
			if (line < 2L || line > length(lines)) return(FALSE)
			fill <- stringr::str_match(stringr::str_sub(lines[line], pad + 1L), "^([ ]*)([-=]{2,})([^\\p{L}\\p{N}]?)$")
			if (is.na(fill[1, 1])) return(FALSE)
			above <- stringr::str_replace(stringr::str_replace(lines[line - 1L], "->$", ""), "[ ]+$", "")
			nchar(above) >= pad + nchar(fill[1, 2]) + 1L && nchar(above) < nchar(lines[line])
		}, logical(1))
		w[!joined]
	})
}

# ===== WHAT A SEARCH COUNTS IN A PRINT =====
# A search keeps a trial only when counts of the finished print say so. Every count is defined once, here;
# the names say what differs:
#   lines        printed lines (a translation divided by line counts as before its division)
#   hung         lines of a description hung under its start
#   wrapped      second rows of a description that were made for its closing mark
#   two_rows     descriptions on two rows: hung, and in mondada wrapped as well (in gat the annotation is
#                the line; a break asked for a wrapped row would tear it into rows without a number)
#   unpaired     marks of layer rows that found no partner
#   wide         lines beyond the width
#   open_arrows  layer lines that end with '->': a description that runs on into another line
#   rests        layer lines that begin with a letter: the rest of a description
#   talk_blanks  blanks beyond one between the words of the talk
#   pause_alone  lines of talk that hold nothing but a pause typed inside an annotation
#   lone_marks   layer marks with no verbal mark in their column
#   split        descriptions whose words stand under two lines of talk although they fit on one
.print_count <- function(a, what, width = Inf, mondada = FALSE) {
	body <- function(rows) unlist(lapply(rows, function(i) substring(a$rendered_lines[[i]], nchar(a$prefix_cont[i]) + 1L)))
	switch(what,
		lines = .print_height(a),
		hung = sum(lengths(a$hang_lines)),
		wrapped = sum(lengths(.wrap_lines_kept(a))),
		two_rows = sum(lengths(a$hang_lines)) + if (mondada) sum(lengths(.wrap_lines_kept(a))) else 0L,
		unpaired = sum(vapply(a$anchor_specs, function(spec) {
			if (is.data.frame(spec) && nrow(spec) > 0L) sum(!spec$status %in% "placed") else 0L
		}, integer(1))),
		wide = sum(vapply(a$rendered_lines, function(l) sum(nchar(l) > width), integer(1))),
		open_arrows = sum(vapply(a$rendered_lines[!(a$is_main %in% TRUE)], function(l) {
			sum(stringr::str_detect(l, "->(l\\.[0-9]+)?$"))
		}, integer(1))),
		rests = sum(stringr::str_detect(body(which(!(a$is_main %in% TRUE))), "^[\\p{L}\\p{N}]")),
		talk_blanks = sum(nchar(unlist(stringr::str_extract_all(stringr::str_trim(body(which(a$is_main %in% TRUE))), " {2,}")))),
		pause_alone = .print_pause_alone(a),
		lone_marks = .print_lone_marks(a),
		split = {
			found <- .search_split_find(a, width)
			if (is.null(found)) 0L else nrow(found)
		},
		stop("unknown count: ", what))
}

# Lines of a print; a translation divided by line counts with the rows it had before the division.
.print_height <- function(a) {
	total <- sum(lengths(a$rendered_lines))
	for (i in which(lengths(a$plain_line_targets) > 0L)) {
		height <- attr(a$plain_line_targets[[i]], "height")
		if (!is.null(height)) total <- total - length(a$rendered_lines[[i]]) + height
	}
	total
}

# The verbal rows with several lines of which one holds nothing but marks and one pause or one prosody bracket:
# a quick look, so that the full count below runs for few rows only.
.print_pause_alone_rows <- function(a) {
	rows <- which(a$is_main %in% TRUE & lengths(a$rendered_lines) > 1L)
	if (length(rows) == 0L) return(rows)
	lines <- unlist(a$rendered_lines[rows], use.names = FALSE)
	hit <- stringr::str_detect(lines, "^\\s*([0-9]+)?\\s*(\\S+:)?[^\\p{L}()]*(\\([^()]*\\)[^\\p{L}\\p{N}()]*|<<[^>]*>[^\\p{L}\\p{N}()]*)$")
	if (!any(hit)) return(integer(0))
	unique(rep(rows, lengths(a$rendered_lines[rows]))[hit])
}

# Lines of a verbal row with several lines that hold nothing but marks and one pause: the break in front of the
# word behind the pause tore the pause off its annotation (user 28.12.2026: the pause stays with the word;
# 211_008 '+(.)' alone between '\u00b0h+' and 'p|+aS|\u00d3.'). Counted only for a pause typed inside an annotation,
# with the talk of the next line behind it there: a pause that is an annotation of its own has its own line, and
# a pause at the end of an annotation may end it on a line of its own. The opening of a prosody bracket alone on
# its line counts the same ('<<all>' / '+el', 206_003).
.print_pause_alone <- function(a) {
	pause <- "\\((\\.|-+|[0-9]+\\.[0-9]+)\\)"
	alone <- paste0("^[^\\p{L}\\p{N}()]*", pause, "[^\\p{L}\\p{N}()]*$")
	first_letters <- function(text) stringr::str_sub(stringr::str_remove_all(text, "[^\\p{L}\\p{N}]"), 1L, 3L)
	sum(vapply(.print_pause_alone_rows(a), function(i) {
		lines <- a$rendered_lines[[i]]
		if (length(lines) < 2L) return(0L)
		at <- which(stringr::str_detect(stringr::str_trim(lines), alone) & seq_along(lines) > 1L & seq_along(lines) < length(lines))
		parts <- if (is.null(a$fragments)) NULL else a$fragments[[i]]
		inside <- character(0)
		if (length(at) > 0L && is.data.frame(parts)) {
			for (content in parts$content[!is.na(parts$content)]) {
				found <- stringr::str_locate_all(content, pause)[[1]]
				for (k in seq_len(nrow(found))) {
					behind <- first_letters(stringr::str_remove_all(stringr::str_sub(content, found[k, 2] + 1L), paste0(pause, "|<<[^>]*>")))
					if (nzchar(behind)) inside <- c(inside, paste(stringr::str_sub(content, found[k, 1], found[k, 2]), behind))
				}
			}
		}
		sum(paste(stringr::str_extract(lines[at], pause), first_letters(stringr::str_remove_all(lines[at + 1L], "<<[^>]*>"))) %in% inside) +
			sum(stringr::str_detect(lines, "^\\s*([0-9]+)?\\s*(\\S+:)?\\s*<<[^>]*>[^\\p{L}\\p{N}()]*$"))
	}, integer(1)))
}

# Marks of a layer line that the verbal rows of its description hold in no line at that column (211_008: the
# '|' that closes a description stood behind the end of its verbal line, whose mark had gone down to the next
# line). A mark without a partner is left out: it is in the count `unpaired` already, and counted here as well
# a mark of another line that stood at its column by chance hid it, so the count rose with any shift (706_002).
.print_lone_marks <- function(a) {
	count <- 0L
	for (i in which(!(a$is_main %in% TRUE) & !(a$align_mode %in% "point") & !is.na(a$align_chars))) {
		spec <- a$anchor_specs[[i]]
		if (!is.data.frame(spec) || nrow(spec) == 0L) next
		marks <- helper_text_graphemes_split(a$align_chars[i])
		above <- unlist(a$rendered_lines[unique(spec$source_row[!is.na(spec$source_row)])])
		seen <- integer(0)
		for (line in a$rendered_lines[[i]]) {
			g <- helper_text_graphemes_split(line)
			for (column in which(g %in% marks)) {
				seen[g[column]] <- sum(seen[g[column]], 1L, na.rm = TRUE)
				placed <- spec$status[spec$char == g[column] & spec$occurrence == seen[[g[column]]]]
				if (length(placed) == 1L && !identical(placed, "placed")) next
				if (!any(stringr::str_sub(above, column, column) == g[column])) count <- count + 1L
			}
		}
	}
	count
}

# The rests of descriptions in a print: layer row and beginning of the rest.
# Only rows with marks: the second row of a translation divided by printed line is no rest (208_001 line 19:
# the break that sets four descriptions on one line each was given up for the row 'lift her').
.print_rests <- function(a) {
	unlist(lapply(which(!(a$is_main %in% TRUE) & !is.na(a$align_chars)), function(i) {
		body <- substring(a$rendered_lines[[i]], nchar(a$prefix_cont[i]) + 1L)
		body <- body[stringr::str_detect(body, "^[\\p{L}\\p{N}]")]
		if (length(body) == 0L) NULL else paste(i, stringr::str_sub(body, 1L, 12L))
	}))
}

# TRUE when `trial` has a rest that `res` has not, in a layer row with more rests than before: the same
# description broken at another word is no new rest (208_001 'couple with open palms' -> 'open palms looking').
.print_rests_more <- function(trial, res) {
	new <- setdiff(.print_rests(trial), .print_rests(res))
	if (length(new) == 0L) return(FALSE)
	row_of <- function(z) stringr::str_extract(z, "^[0-9]+")
	any(vapply(unique(row_of(new)), function(r) sum(row_of(.print_rests(trial)) == r) > sum(row_of(.print_rests(res)) == r), logical(1)))
}

# ===== SEARCH: AN EARLY BREAK WITHOUT NEED IS TAKEN BACK =====
# Seeks:   an early break (rule 2.3) whose mark, in the finished print, begins a line that would fit behind the
#          line above. The pass names these marks in the attribute "early_found" (.search_early_break_find()).
#          The break is asked on a layout that later steps change: the room for a translation starts a line
#          further left, a widening moves the line. Taken back inside the pass it comes again (the fold across
#          the break is unfolded in the next round), so the finished print is asked.
# Asks:    this break is not set again (early_off, read by .search_early_break_off()).
# Accepts: the print is shorter, and none of these counts is higher: hung, unpaired, wide, open_arrows,
#          rests; and at most three more blanks in the talk for every line won (.search_early_break_worse()).
# Limit:   one mark a round, each tried once (net: .SEARCH_ROUNDS).
# Rule:    no user rule. Rule 2.3 sets the break and says nothing about taking it back. The search and the
#          "three blanks for a line" are settings, fitted on cases: 706_002, 240_005, 307_007, 208_032.
.search_early_break <- function(pass, width, mondada) {
	asks <- list()
	res <- .search_layer_lines(pass, asks, width = width, mondada = mondada)
	tried <- character(0)
	for (round in seq_len(.SEARCH_ROUNDS)) {
		found <- attr(res, "early_found")
		if (!is.null(found)) found <- found[!paste(found$row, found$char) %in% tried, , drop = FALSE]
		if (is.null(found) || nrow(found) == 0L) break
		# (a mark is named by its row and its sign of the pass. Every pass gives the signs anew, in the order of the
		# matched marks; in all passes of one call the same sign named the same mark - measured on 228 prints, 29.12.2026.
		# A step that changes the number of matched marks between two passes would need a name that outlasts a pass.)
		tried <- c(tried, paste(found$row[1], found$char[1]))
		asked <- asks
		asked$early_off <- rbind(asks$early_off, found[1, , drop = FALSE])
		trial <- tryCatch(.search_layer_lines(pass, asked, width = width, mondada = mondada), error = function(e) NULL)
		if (is.null(trial) || .search_early_break_worse(trial, res, width)) next
		asks <- asked
		res <- trial
	}
	attr(res, "early_found") <- NULL
	res
}

# TRUE when the print `trial` is not better than `res` (see "Accepts" above).
.search_early_break_worse <- function(trial, res, width) {
	count <- function(a, what) .print_count(a, what, width = width)
	count(trial, "lines") >= count(res, "lines") || count(trial, "hung") > count(res, "hung") ||
		count(trial, "unpaired") > count(res, "unpaired") || count(trial, "wide") > count(res, "wide") ||
		count(trial, "open_arrows") > count(res, "open_arrows") || count(trial, "rests") > count(res, "rests") ||
		# a few blanks more in a later line do not outweigh the lines won (706_002: the break 'para' / 'aBAjo'
		# stayed for five blanks in front of a mark nine lines below)
		count(trial, "talk_blanks") - count(res, "talk_blanks") > 3L * (count(res, "lines") - count(trial, "lines"))
}

# The early breaks of a pass whose mark, on the finished verbal lines, stands in the first word of a printed
# line that would fit behind the line above.
.search_early_break_find <- function(log, rendered_cache, ann, anchor_chars, width) {
	if (is.null(log) || nrow(log) == 0L || !is.finite(width)) return(NULL)
	keep <- logical(nrow(log))
	for (k in seq_len(nrow(log))) {
		row <- log$row[k]
		cache <- if (row <= length(rendered_cache)) rendered_cache[[row]] else NULL
		if (is.null(cache) || is.null(cache$positions)) next
		hit <- cache$positions[cache$positions$char == log$char[k], , drop = FALSE]
		if (nrow(hit) == 0L) next
		pad <- nchar(ann$prefix_cont[row])
		at <- hit$line[1]
		line <- helper_text_graphemes_split(stringr::str_trim(cache$lines[at], side = "right"))
		# the fold across the break was unfolded: the mark that was asked ends the line above, its other half begins this one
		if (hit$col[1] == length(line) && at < length(cache$lines)) {
			below <- helper_text_graphemes_split(cache$lines[at + 1L])
			if (length(below) > pad && identical(.mark_kind(below[pad + 1L]), .mark_kind(log$char[k]))) {
				at <- at + 1L
				line <- below
				hit$col[1] <- pad + 1L
			}
		}
		if (at < 2L) next
		ahead <- if (hit$col[1] - 1L > pad) line[(pad + 1L):(hit$col[1] - 1L)] else character(0)
		if (any(stringr::str_detect(ahead, "^\\s$"))) next
		above <- stringr::str_trim(cache$lines[at - 1L], side = "right")
		keep[k] <- nchar(above) + 1L + length(line) - pad <= width
	}
	if (!any(keep)) return(NULL)
	log[keep, , drop = FALSE]
}

# TRUE when the early break at this mark is not to be set (asked by the pass where it sets early breaks).
.search_early_break_off <- function(main_row, char, early_off) {
	!is.null(early_off) && any(early_off$row == main_row & early_off$char == char)
}

# The pass notes every early break it sets (row and mark), for .search_early_break_find().
.search_early_break_note <- function(main_row, chars) {
	if (length(chars) == 0L) return(invisible(NULL))
	if (!is.null(.PASS$notes)) .PASS$notes[[length(.PASS$notes) + 1L]] <- list(main_row = main_row, chars = chars)
	known <- .MARK$early_log
	new <- data.frame(row = main_row, char = unique(chars), stringsAsFactors = FALSE)
	new <- new[!paste(new$row, new$char) %in% paste(known$row, known$char), , drop = FALSE]
	.MARK$early_log <- rbind(known, new)
	invisible(NULL)
}

# ===== THE THREE SEARCHES ON THE LAYER LINES =====
# They run one after the other, each on the print the one before it kept. .search_split() asks its breaks in
# the same table as .search_wrap() (mark_breaks): both are breaks in front of a mark, and the breaks that
# .search_wrap() and .search_overlap_edge() won stay set while the next search runs.
.search_layer_lines <- function(pass, asks, width, mondada) {
	res <- .search_shrink(pass, asks)
	step <- .search_wrap(res, pass, asks, width = width, mondada = mondada)
	step <- .search_overlap_edge(step$res, pass, step$asks, width = width, mondada = mondada)
	step <- .search_split(step$res, pass, step$asks, width = width, mondada = mondada)
	step$res
}

# ===== SEARCH: A DESCRIPTION ON TWO ROWS =====
# Seeks:   a description printed on two rows without a rectangle: its rest hung under its start, in mondada
#          also a second row made for its closing mark (.search_wrap_find()).
# Asks:    the verbal line breaks in front of the mark that opens the description (mark_breaks, read by
#          .search_wrap_asked()). Where that gains nothing, in mondada a second try for the same mark: the
#          verbal line breaks in front of the word with the CLOSING mark. A description longer than any line
#          then goes on under the next verbal line and ends there at its mark.
# Accepts: first try - fewer descriptions on two rows, and not more pauses alone on a line.
#          second try - fewer wrapped rows and fewer descriptions on two rows, not more lines beyond the
#          width, not more pauses alone (a rest that then hangs under its start is no gain).
# Limit:   one mark a round; a mark tried in vain is not found again (net: .SEARCH_ROUNDS).
# Rule:    user rule i (26.12.2026, 208_034 line 67): without a rectangle a description is not set on two
#          lines, the verbal line breaks earlier. "Not more pauses alone": user 28.12.2026 (211_008).
#          Settings: the second try (fitted on cases: 206_010, 702_001) and the limits 6 and 8.
.search_wrap <- function(res, pass, asks, width, mondada) {
	count <- function(a, what) .print_count(a, what, width = width, mondada = mondada)
	vain <- NULL
	for (round in seq_len(.SEARCH_ROUNDS)) {
		found <- .search_wrap_find(res, mondada, vain)
		if (is.null(found)) break
		known <- asks$mark_breaks
		found <- found[!paste(found$row, found$char, found$n) %in% paste(known$row, known$char, known$n), , drop = FALSE]
		if (nrow(found) == 0L) break
		asked <- found[1, , drop = FALSE]
		trial_asks <- asks
		trial_asks$mark_breaks <- rbind(known, asked)
		trial <- tryCatch(.search_shrink(pass, trial_asks), error = function(e) NULL)
		if (!is.null(trial) && count(trial, "two_rows") < count(res, "two_rows") &&
		    count(trial, "pause_alone") <= count(res, "pause_alone")) {
			res <- trial
			asks <- trial_asks
			next
		}
		if (mondada && !is.na(asked$close_n)) {
			asked$kind <- "close"
			trial_asks$mark_breaks <- rbind(known, asked)
			trial <- tryCatch(.search_shrink(pass, trial_asks), error = function(e) NULL)
			if (!is.null(trial) && count(trial, "wrapped") < count(res, "wrapped") &&
			    count(trial, "two_rows") < count(res, "two_rows") && count(trial, "wide") <= count(res, "wide") &&
			    count(trial, "pause_alone") <= count(res, "pause_alone")) {
				res <- trial
				asks <- trial_asks
				next
			}
		}
		vain <- rbind(vain, found[1, , drop = FALSE])
	}
	list(res = res, asks = asks)
}

# The marks that open a description printed on two rows: verbal row, character, place in the printed row; and
# the mark that closes it on the second row with its place in the same verbal line.
.search_wrap_find <- function(res, mondada, vain = NULL) {
	marks <- setdiff(unique(unlist(strsplit(res$align_chars[!is.na(res$align_chars)], ""))), "[")
	ref_main <- attr(res, "ref_main")
	if (length(marks) == 0L || is.null(ref_main) || is.null(res$hang_lines)) return(NULL)
	out <- list()
	# a second row made for a closing mark (the description is longer than the room between its marks) counts like
	# a rest hung under its start: both are a description on two rows
	kept <- .wrap_lines_kept(res)
	two_rows <- lapply(seq_len(nrow(res)), function(i) {
		sort(unique(c(res$hang_lines[[i]], if (is.null(res$wrap_lines) || !mondada) NULL else kept[[i]])))
	})
	for (i in which(lengths(two_rows) > 0L)) {
		r <- ref_main[i]
		# a description that prints as a rectangle (typed sign, or the option without a sign) has two rows by rule
		sign_lines <- if (is.null(res$rect_sign_lines)) NA_integer_ else res$rect_sign_lines[i]
		as_rectangle <- if (is.na(sign_lines)) as.integer(getOption("act.layout.rectangle.max.lines", 1L)) >= 2L else sign_lines >= 2L
		if (is.na(r) || isTRUE(res$plain_rectangle[i]) || isTRUE(as_rectangle)) next
		for (line in two_rows[[i]]) {
			if (line < 2L || line > length(res$rendered_lines[[i]])) next
			g <- helper_text_graphemes_split(res$rendered_lines[[i]][line - 1L])
			opens <- which(g %in% marks & c(g[-1], " ") != " " & !(c(g[-1], " ") %in% marks))
			if (length(opens) == 0L) next
			at <- opens[length(opens)]
			main <- lapply(res$rendered_lines[[r]], helper_text_graphemes_split)
			cols <- which(g %in% marks); where <- which(vapply(main, function(m) length(m) >= at && all(m[cols] == g[cols]), logical(1)))
			if (length(where) != 1L) next
			n <- sum(unlist(main[seq_len(where - 1L)]) == g[at]) + sum(main[[where]][seq_len(at)] == g[at])
			# the mark that closes it, on the second row, and its place in the same verbal line
			below <- helper_text_graphemes_split(res$rendered_lines[[i]][line])
			shut <- which(below %in% marks)[1]
			close_n <- if (!is.na(shut) && shut <= length(main[[where]]) && identical(main[[where]][shut], below[shut])) {
				sum(unlist(main[seq_len(where - 1L)]) == below[shut]) + sum(main[[where]][seq_len(shut)] == below[shut])
			} else {
				NA_integer_
			}
			out[[length(out) + 1L]] <- data.frame(row = r, char = g[at], n = n, kind = "open",
				close_char = if (is.na(shut)) NA_character_ else below[shut], close_n = close_n,
				wrap = !(line %in% res$hang_lines[[i]]), stringsAsFactors = FALSE)
		}
	}
	if (length(out) == 0L) return(NULL)
	found <- unique(do.call(rbind, out))
	skip <- vain
	found <- found[!paste(found$row, found$char, found$n) %in% paste(skip$row, skip$char, skip$n), , drop = FALSE]
	if (nrow(found) == 0L) NULL else found
}

# The breaks asked for one verbal row (read by the pass where it sets early breaks).
.search_wrap_asked <- function(main_row, mark_breaks) {
	if (is.null(mark_breaks)) return(data.frame(row = integer(0), char = character(0), n = integer(0), kind = character(0),
	                                            close_char = character(0), close_n = integer(0), stringsAsFactors = FALSE))
	mark_breaks[mark_breaks$row == main_row, , drop = FALSE]
}

.SEARCH_ROUNDS <- 200L
# (the net of the searches below. Each tries a place once, so the places found end them; a limit of rounds for the
# whole print left the places further down untried - 208_005 has seven brackets for .search_overlap_edge(), four
# rounds reached three of them and row 390 was never asked. The other limits were never reached in 228 prints.)

# ===== SEARCH: A LINE UNDER AN OVERLAP BRACKET BEYOND THE WIDTH =====
# Seeks:   an overlap bracket near the right edge (.search_overlap_edge_find()): its partner row carries a
#          layer line beyond the width; or the turn breaks behind it while a description opened in the bracket
#          goes on under the next line; or the turn breaks between two brackets of one partner row, so that
#          this row is torn over two lines. In gat only the last case is asked.
# Asks:    the turn above breaks in front of the word with the opening bracket, so the overlap begins a new
#          line (bracket_breaks, set by .search_overlap_edge_apply() like a typed break).
# Accepts: not more lines beyond the width; for a torn partner row only when the print gets shorter; and
#          then either fewer lines beyond the width, or the bracket is no longer found while the print is not
#          longer and has not more descriptions on two rows.
# Limit:   one bracket a round, each tried once; a bracket tried in vain is not asked again (net: .SEARCH_ROUNDS).
# Rule:    user 27.12.2026 (208_001 line 07: a layer line 66 wide, without its end under the bracket).
#          Settings: the conditions beside "not more lines beyond the width", fitted on cases:
#          1101_005 (grew by two lines), 211_002 (three pieces instead of two), nccsp05_005.
.search_overlap_edge <- function(res, pass, asks, width, mondada) {
	count <- function(a, what) .print_count(a, what, width = width, mondada = mondada)
	torn_only <- !mondada
	vain <- character(0)
	for (round in seq_len(.SEARCH_ROUNDS)) {
		found <- .search_overlap_edge_find(res, width, torn_only)
		if (is.null(found)) break
		known <- asks$bracket_breaks
		found <- found[!paste(found$row, found$n) %in% c(paste(known$row, known$n), vain), , drop = FALSE]
		if (nrow(found) == 0L) break
		trial_asks <- asks
		trial_asks$bracket_breaks <- rbind(known, found[1, , drop = FALSE])
		trial <- tryCatch(.search_shrink(pass, trial_asks), error = function(e) NULL)
		if (!is.null(trial) && count(trial, "wide") <= count(res, "wide") &&
		    (!isTRUE(found$torn[1]) || count(trial, "lines") < count(res, "lines"))) {
			left <- .search_overlap_edge_find(trial, width, torn_only)
			if (count(trial, "wide") < count(res, "wide") ||
			    ((is.null(left) || !any(left$row == found$row[1] & left$n == found$n[1])) &&
			     count(trial, "lines") <= count(res, "lines") && count(trial, "two_rows") <= count(res, "two_rows"))) {
				res <- trial
				asks <- trial_asks
				next
			}
		}
		vain <- c(vain, paste(found$row[1], found$n[1]))
	}
	list(res = res, asks = asks)
}

# The overlap brackets to ask (see "Seeks" above): row of the turn above, number of the opening bracket in it,
# and whether the partner row is torn.
.search_overlap_edge_find <- function(res, width, torn_only = FALSE) {
	if (!is.finite(width) || is.null(res$anchor_specs)) return(NULL)
	out <- list()
	torn <- list()
	for (i in which(!(res$is_main %in% TRUE) & !torn_only)) {
		if (!any(nchar(res$rendered_lines[[i]]) > width)) next
		specs <- res$anchor_specs[[i]]
		if (!is.data.frame(specs) || nrow(specs) == 0L) next
		for (r in unique(specs$source_row[!is.na(specs$source_row)])) {
			if (!isTRUE(res$is_main[r]) || !startsWith(stringr::str_trim(res$text[r]), "[")) next
			own <- res$anchor_specs[[r]]
			if (!is.data.frame(own) || nrow(own) == 0L) next
			hit <- which(own$char == "[" & own$occurrence == 1L & !is.na(own$target_col) & !is.na(own$source_row) & !is.na(own$source_occurrence))
			if (length(hit) != 1L || !isTRUE(res$is_main[own$source_row[hit]])) next
			out[[length(out) + 1L]] <- data.frame(row = own$source_row[hit], n = own$source_occurrence[hit])
		}
	}
	# ... and the overlap brackets behind which the turn breaks while a description that opens in the bracket goes on
	# under the next line of the turn: the partner row stands between the two halves of the description and of the
	# annotation ("baj[o% los]" / "[S%\u00cd.  ]" / "HOM%bros,", 208_001)
	for (r in which(res$is_main %in% TRUE & !torn_only)) {
		own <- res$anchor_specs[[r]]
		if (!is.data.frame(own) || nrow(own) == 0L || !startsWith(stringr::str_trim(res$text[r]), "[")) next
		hit <- which(own$char == "[" & own$occurrence == 1L & !is.na(own$target_col) & !is.na(own$target_line) &
		             !is.na(own$source_row) & !is.na(own$source_occurrence))
		if (length(hit) != 1L || !isTRUE(res$is_main[own$source_row[hit]])) next
		turn <- own$source_row[hit]
		for (i in which(!(res$is_main %in% TRUE) & !(res$align_mode %in% "point"))) {
			specs <- res$anchor_specs[[i]]
			if (!is.data.frame(specs) || nrow(specs) < 2L) next
			specs <- specs[!is.na(specs$source_row) & specs$source_row == turn & !is.na(specs$target_line) & !is.na(specs$target_col), , drop = FALSE]
			opens <- specs$target_line == own$target_line[hit] & specs$target_col > own$target_col[hit] & specs$type %in% c("open", "both")
			if (any(opens) && any(specs$target_line == own$target_line[hit] + 1L & specs$type %in% c("close", "both"))) {
				out[[length(out) + 1L]] <- data.frame(row = turn, n = own$source_occurrence[hit])
			}
		}
	}
	# ... and the turn that breaks between two overlap brackets (at a latch: 'beBIEN[do-]=' / '=[SAbes; ...]'): the partner
	# row follows both lines, and an annotation that fits one line stands on two, its translation in narrow pieces
	# (nccsp05_005 '[hay]' / '[mucha gente muy FRIki.]'). The turn breaks in front of the word with its first bracket.
	for (r in which(res$is_main %in% TRUE)) {
		own <- res$anchor_specs[[r]]
		if (!is.data.frame(own) || nrow(own) < 2L || length(res$rendered_lines[[r]]) < 2L || !startsWith(stringr::str_trim(res$text[r]), "[")) next
		if (nchar(res$prefix_cont[r]) + nchar(stringr::str_squish(res$content[r])) > width) next
		own <- own[own$char == "[" & !is.na(own$target_line) & !is.na(own$source_row) & !is.na(own$source_occurrence), , drop = FALSE]
		if (nrow(own) < 2L || length(unique(own$source_row)) != 1L || !isTRUE(res$is_main[own$source_row[1]])) next
		if (length(unique(own$target_line)) < 2L) next
		first <- which.min(own$occurrence)
		torn[[length(torn) + 1L]] <- data.frame(row = own$source_row[first], n = own$source_occurrence[first])
	}
	found <- if (length(out) == 0L) NULL else unique(do.call(rbind, out))
	torn <- if (length(torn) == 0L) NULL else unique(do.call(rbind, torn))
	if (!is.null(torn) && !is.null(found)) torn <- torn[!paste(torn$row, torn$n) %in% paste(found$row, found$n), , drop = FALSE]
	if (!is.null(found)) found$torn <- FALSE
	if (!is.null(torn) && nrow(torn) > 0L) { torn$torn <- TRUE; found <- rbind(found, torn) }
	found
}

# The breaks asked by .search_overlap_edge(), set like a typed break in front of the word with the bracket (a
# latch sign in front of the word stays on the upper line). Never inside an overlap bracket or a parenthesis.
.search_overlap_edge_apply <- function(ann, asked) {
	if (is.null(asked) || nrow(asked) == 0L) return(ann)
	for (k in seq_len(nrow(asked))) {
		row <- asked$row[k]
		if (row > nrow(ann) || !isTRUE(ann$is_main[row])) next
		for (column in intersect(c("content", "text"), names(ann))) {
			if (is.na(ann[[column]][row])) next
			graphemes <- helper_text_graphemes_split(ann[[column]][row])
			position <- which(graphemes == "[")[asked$n[k]]
			if (is.na(position)) next
			start <- position
			while (start > 1L && !graphemes[start - 1L] %in% c(" ", HARD_BREAK_CHAR, "=")) start <- start - 1L
			if (start <= 1L || graphemes[start - 1L] == HARD_BREAK_CHAR) next
			before <- graphemes[seq_len(start - 1L)]
			if (!any(stringr::str_detect(before, "[\\p{L}\\p{N}]")) || sum(before == "[") > sum(before == "]") ||
			    sum(before == "(") > sum(before == ")")) next
			ann[[column]][row] <- paste(append(graphemes, HARD_BREAK_CHAR, after = start - 1L), collapse = "")
		}
	}
	ann
}

# ===== SEARCH: A DESCRIPTION UNDER TWO LINES OF TALK =====
# Seeks:   a description whose words stand under two lines of its verbal row, the opening mark at the end of
#          the upper line and the closing mark in the lower one, although the words fit on one line
#          ('+zoomt->' / 'ran+', 1803_001; .search_split_find()). Its rest is no hung line, so .search_wrap()
#          does not see it.
# Asks:    the verbal line breaks in front of the opening mark (mark_breaks, as .search_wrap()).
# Accepts: fewer such descriptions, and none of these counts is higher: two_rows, unpaired, wide,
#          lone_marks; no layer row with more rests than before; not more pauses alone. Which descriptions
#          are split is not compared, only how many: a break doubles the mark at its seam, and the marks
#          behind it count one further.
# Limit:   one mark a round; a mark tried in vain is not asked again (net: .SEARCH_ROUNDS).
# Rule:    no user rule; rule 2.3 does not ask for this break (the first word fits, the description is
#          shorter than ten characters). A setting, fitted on cases: 1803_001, 1202_001, 211_008, 706_002,
#          208_001, 203_023.
.search_split <- function(res, pass, asks, width, mondada) {
	count <- function(a, what) .print_count(a, what, width = width, mondada = mondada)
	# what the break must not cost
	cost <- function(a) c(count(a, "two_rows"), count(a, "unpaired"), count(a, "wide"), count(a, "lone_marks"))
	vain <- character(0)
	for (round in seq_len(.SEARCH_ROUNDS)) {
		found <- .search_split_find(res, width)
		if (is.null(found)) break
		known <- asks$mark_breaks
		found <- found[!paste(found$row, found$char, found$n) %in% c(paste(known$row, known$char, known$n), vain), , drop = FALSE]
		if (nrow(found) == 0L) break
		trial_asks <- asks
		trial_asks$mark_breaks <- rbind(known, data.frame(found[1, c("row", "char", "n"), drop = FALSE], kind = "open",
			close_char = NA_character_, close_n = NA_integer_, wrap = FALSE, stringsAsFactors = FALSE))
		trial <- tryCatch(.search_shrink(pass, trial_asks), error = function(e) NULL)
		if (is.null(trial) || count(trial, "split") >= count(res, "split") || any(cost(trial) > cost(res)) ||
		    .print_rests_more(trial, res) || count(trial, "pause_alone") > count(res, "pause_alone")) {
			vain <- c(vain, paste(found$row[1], found$char[1], found$n[1]))
			next
		}
		res <- trial
		asks <- trial_asks
	}
	list(res = res, asks = asks)
}

# The marks that open such a description: verbal row, character, place in the printed row (as
# .search_wrap_find()).
.search_split_find <- function(res, width) {
	marks <- setdiff(unique(unlist(strsplit(res$align_chars[!is.na(res$align_chars)], ""))), "[")
	ref_main <- attr(res, "ref_main")
	if (length(marks) == 0L || is.null(ref_main) || !is.finite(width)) return(NULL)
	out <- list()
	for (i in which(!(res$is_main %in% TRUE) & res$align_mode %in% "bracket")) {
		lines <- res$rendered_lines[[i]]
		specs <- res$anchor_specs[[i]]
		if (length(lines) < 2L || isTRUE(res$plain_rectangle[i]) || !is.data.frame(specs)) next
		pad <- nchar(res$prefix_cont[i])
		# the verbal rows that hold the marks of this row (a layer of one person under the talk of another)
		sources <- unique(specs$source_row[!is.na(specs$target_col)])
		for (line in seq_len(length(lines) - 1L)) {
			if ((line + 1L) %in% res$hang_lines[[i]]) next
			g <- helper_text_graphemes_split(stringr::str_remove(stringr::str_trim(lines[line], side = "right"), "(?<=->)l\\.[0-9]+$"))
			low <- helper_text_graphemes_split(lines[line + 1L])
			count <- length(g)
			if (count < pad + 4L || length(low) <= pad || !identical(g[(count - 1L):count], c("-", ">"))) next
			if (!stringr::str_detect(g[count - 2L], "^[\\p{L}\\p{N}]$") || !stringr::str_detect(low[pad + 1L], "^[\\p{L}\\p{N}]$")) next
			at <- max(c(0L, which(g %in% marks)))
			close <- which(low %in% marks)[1]
			close_mark <- low[close]
			rest <- if (is.na(close) || close <= pad + 1L) character(0) else low[(pad + 1L):(close - 1L)]
			# the rest may be wider than the room in front of the closing mark: it stands on a row of its own with an arrow and
			# the mark follows on a row of fill ('lehnt sich nach->' / 'vorne zum SP->' / '----------' + mark, 1202_003)
			if (is.na(close) && line + 2L <= length(lines) && length(low) > pad + 2L && identical(low[(length(low) - 1L):length(low)], c("-", ">"))) {
				fill <- helper_text_graphemes_split(lines[line + 2L])
				shut <- which(fill %in% marks)[1]
				if (!is.na(shut) && shut > pad + 1L && all(fill[(pad + 1L):(shut - 1L)] %in% c("-", "=", " "))) {
					close <- shut
					close_mark <- fill[shut]
					rest <- low[(pad + 1L):(length(low) - 2L)]
				}
			}
			if (at <= pad || is.na(close) || at == count - 2L) next
			words <- stringr::str_remove(paste(c(g[(at + 1L):(count - 2L)], " ", rest), collapse = ""), "-+$")
			if (stringr::str_detect(words, "[-.,]{2}") || pad + nchar(stringr::str_trim(words)) + 2L > width) next
			cols <- which(g %in% marks)
			hit <- NULL
			for (r in sources) {
				main <- lapply(res$rendered_lines[[r]], helper_text_graphemes_split)
				where <- which(vapply(main, function(m) length(m) >= at && all(m[cols] == g[cols]), logical(1)))
				if (length(where) != 1L) next
				below <- if (where < length(main)) main[[where + 1L]] else character(0)
				if (length(below) < close || below[close] != close_mark) {
					# the closing mark stands in another verbal row, the row of a pause or the next line of talk: the words
					# came apart under two numbered lines all the same (1202_001 '+dreht SP zu->' / 'Fil---+'; also with a line of
					# the same row between them, 706_002 '%arms bwd->' / '+estiRAdos;+#' / 'horizontally%')
					other <- unlist(res$rendered_lines[setdiff(sources, r)])
					if (!any(stringr::str_sub(other, close, close) == close_mark)) next
				}
				n <- sum(unlist(main[seq_len(where - 1L)]) == g[at]) + sum(main[[where]][seq_len(at)] == g[at])
				hit <- rbind(hit, data.frame(row = r, char = g[at], n = n, stringsAsFactors = FALSE))
			}
			if (!is.null(hit) && nrow(hit) == 1L) out[[length(out) + 1L]] <- hit
		}
	}
	if (length(out) == 0L) return(NULL)
	unique(do.call(rbind, out))
}

# ===== SEARCH: FILL IN FRONT OF A CLOSING MARK IS GIVEN BACK =====
# Seeks:   fill dashes of a layer line in front of its closing mark, where the verbal line has at least two
#          blanks in front of that mark: room that was measured before a line break and is no longer needed
#          (.search_shrink_find(), asked of the first print only).
# Asks:    the blanks in the verbal line are taken out, as many as there are dashes and at least one stays
#          (fill_back, read by .search_shrink_apply() at the end of every round of the pass).
# Accepts: not more lines, and less fill of this kind left in the print.
# Limit:   each candidate tried once on top of those kept (net: .SEARCH_ROUNDS).
# Rule:    card AL-CONT-LEAD (user 26.12.2026, 210_004). Settings: "at least two blanks".
.search_shrink <- function(pass, asks) {
	res <- pass(asks)
	hints <- .search_shrink_find(res)
	if (is.null(hints)) return(res)
	taken <- NULL
	for (h in seq_len(min(nrow(hints), .SEARCH_ROUNDS))) {
		trial_asks <- asks
		trial_asks$fill_back <- rbind(taken, hints[h, , drop = FALSE])
		trial <- tryCatch(pass(trial_asks), error = function(e) NULL)
		if (is.null(trial) || .print_count(trial, "lines") > .print_count(res, "lines")) next
		rest <- .search_shrink_find(trial)
		old <- .search_shrink_find(res)
		if (!is.null(rest) && sum(rest$n) >= sum(old$n)) next
		taken <- rbind(taken, hints[h, , drop = FALSE])
		res <- trial
	}
	res
}

# The candidates: verbal row, mark, the word in front of the blanks, and how many blanks to take out.
.search_shrink_find <- function(res) {
	marks <- unique(unlist(strsplit(res$align_chars[!is.na(res$align_chars)], "")))
	marks <- setdiff(marks, "[")
	ref_main <- attr(res, "ref_main")
	if (length(marks) == 0L || is.null(ref_main)) return(NULL)
	out <- list()
	for (i in which(!(res$is_main %in% TRUE))) {
		r <- ref_main[i]
		if (is.na(r) || is.na(res$align_mode[i])) next
		for (line in res$rendered_lines[[i]]) {
			g <- helper_text_graphemes_split(line)
			for (at in which(g %in% marks)) {
				if (at < 3L || g[at - 1L] != "-") next
				first <- at - 1L
				while (first > 1L && g[first - 1L] == "-") first <- first - 1L
				if (first <= 1L || !stringr::str_detect(g[first - 1L], "^[\\p{L}\\p{N}.,;?!)]$")) next
				dashes <- at - first
				hit <- NULL
				for (k in seq_along(res$rendered_lines[[r]])) {
					m <- helper_text_graphemes_split(res$rendered_lines[[r]][k])
					if (length(m) < at || m[at] != g[at]) next
					left <- at
					while (left > 1L && m[left - 1L] %in% marks) left <- left - 1L
					blanks <- 0L
					while (left - blanks > 1L && m[left - blanks - 1L] == " ") blanks <- blanks + 1L
					if (blanks < 2L || left - blanks <= 1L) next
					before <- unlist(lapply(res$rendered_lines[[r]][seq_len(k - 1L)], helper_text_graphemes_split))
					ws <- left - blanks - 1L; w0 <- ws; while (w0 > 1L && m[w0 - 1L] != " ") w0 <- w0 - 1L
					hit <- rbind(hit, data.frame(row = r, char = m[left], word = paste(m[w0:ws], collapse = ""),
						occurrence = sum(c(before, m[seq_len(left)]) == m[left]),
						n = min(dashes, blanks - 1L), stringsAsFactors = FALSE))
				}
				if (!is.null(hit)) out[[length(out) + 1L]] <- hit
			}
		}
	}
	if (length(out) == 0L) return(NULL)
	out <- do.call(rbind, out)
	out <- out[order(out$row, out$char, out$occurrence, out$n), , drop = FALSE]
	out[!duplicated(out[c("row", "char", "word", "occurrence")]), , drop = FALSE]
}

# The hints applied to the working text of the pass. A hint is applied only where its word, blanks and mark
# are found exactly once in the row; otherwise it is passed over.
.search_shrink_apply <- function(ann, marks, hints) {
	if (is.null(hints)) return(ann)
	for (h in seq_len(nrow(hints))) {
		r <- hints$row[h]
		if (r > nrow(ann) || is.na(ann$text[r])) next
		pattern <- paste0(.mark_kind_pattern(hints$word[h]), " {2,}", .mark_kind_pattern(hints$char[h]))
		found <- stringr::str_locate_all(ann$text[r], pattern)[[1]]
		if (nrow(found) != 1L) next
		blanks <- found[1, 2] - found[1, 1] - nchar(hints$word[h])
		n <- min(hints$n[h], blanks - 1L)
		if (n < 1L) next
		stringr::str_sub(ann$text[r], found[1, 2] - n, found[1, 2] - 1L) <- ""
	}
	ann
}

# A description that opens at a mark in the overlapped talk of one speaker ("[S%\u00cd.]") and closes at a mark in the turn
# of the other, which is printed above: its end stood above its start. The same moment is typed in the overlap bracket
# of that turn too ("baj[o% los] HOM%bros,"): the opening is bound there, and the description stands whole under one
# line (user 27.12.2026, 208_001). The mark in the overlapped talk stays as typed.
.overlap_open_to_turn <- function(ann, mm_matches) {
	if (is.null(mm_matches) || nrow(mm_matches) == 0L) return(mm_matches)
	extra <- attributes(mm_matches)[setdiff(names(attributes(mm_matches)), c("names", "row.names", "class"))]
	for (layer_row in unique(mm_matches$layer_row)) {
		if (isTRUE(ann$is_main[layer_row]) || identical(ann$align_mode[layer_row], "point")) next
		mine <- which(mm_matches$layer_row == layer_row)
		if (length(mine) != 2L || mm_matches$char[mine[1]] != mm_matches$char[mine[2]]) next
		open <- mine[which.min(mm_matches$layer_occurrence[mine])]
		close <- setdiff(mine, open)
		partner <- mm_matches$main_row[open]
		turn <- mm_matches$main_row[close]
		if (partner == turn || !isTRUE(ann$is_main[partner]) || !isTRUE(ann$is_main[turn])) next
		if (!startsWith(stringr::str_trim(ann$content[partner]), "[")) next
		if (!isTRUE(ann$startsec[turn] <= ann$startsec[partner] && ann$endsec[turn] >= ann$startsec[partner])) next
		char <- mm_matches$char[open]
		graphemes <- helper_text_graphemes_split(ann$content[turn])
		at <- which(graphemes == char)
		inside <- cumsum(graphemes == "[") > cumsum(graphemes == "]")
		taken <- mm_matches$main_occurrence[mm_matches$main_row == turn & mm_matches$char == char]
		free <- which(inside[at] & !(seq_along(at) %in% taken) & seq_along(at) < mm_matches$main_occurrence[close])
		if (length(free) == 0L) next
		mm_matches$main_row[open] <- turn
		mm_matches$main_occurrence[open] <- max(free)
	}
	for (name in names(extra)) attr(mm_matches, name) <- extra[[name]]
	mm_matches
}

# ===== STEPS OF THE PASS AT A LINE EDGE =====
# A single mark in the middle of a layer row closes one description and opens
# the next. Where its verbal mark stands at a line edge, the layer mark is written twice, so that the seam
# logic ends the upper line and begins the lower one with it.
.seam_marks_twice <- function(ann, ann_base, mm, fold, preliminary, anchor_chars) {
	out <- NULL
	if (is.null(preliminary) || is.null(mm) || nrow(mm) == 0L) return(out)
	marks <- setdiff(anchor_chars, "[")
	cluster_chars <- c(anchor_chars, "=")
	letter <- function(g) any(stringr::str_detect(g, "^[\\p{L}\\p{N}]$"))
	for (m in seq_len(nrow(mm))) {
		row <- mm$main_row[m]; char <- mm$char[m]; lr <- mm$layer_row[m]; k <- mm$layer_occurrence[m]
		if (!(char %in% marks) || is.na(k) || !isTRUE(ann$is_main[row]) || !isTRUE(ann$wrap[row])) next
		if (identical(ann$align_mode[lr], "point")) next
		g <- helper_text_graphemes_split(ann_base$content[lr])
		all_at <- which(g %in% anchor_chars)
		here <- which(g == char)[k]
		if (is.na(here)) next
		p <- match(here, all_at)
		if (p == 1L || p == length(all_at)) next
		if (all_at[p - 1L] == here - 1L || all_at[p + 1L] == here + 1L) next
		if (!letter(g[(all_at[p - 1L] + 1L):(here - 1L)]) || !letter(g[(here + 1L):(all_at[p + 1L] - 1L)])) next
		if (sum(mm$layer_row == lr & mm$char == char & mm$layer_occurrence == k) != 1L) next
		cache <- preliminary[[row]]
		if (is.null(cache)) next
		hit <- .seam_mark_hit(cache, fold, row, char, mm$main_occurrence[m])
		if (nrow(hit) == 0) next
		line <- helper_text_graphemes_split(cache$lines[hit$line[1]])
		first_col <- hit$col[1]
		while (first_col > 1L && line[first_col - 1L] %in% cluster_chars) first_col <- first_col - 1L
		last_col <- hit$col[1]
		while (last_col < length(line) && line[last_col + 1L] %in% cluster_chars) last_col <- last_col + 1L
		pad <- nchar(ann$prefix_cont[row])
		at_end <- hit$line[1] < length(cache$lines) && .cluster_ends_line(cache$lines[hit$line[1]], last_col)
		ahead <- if (first_col - 1L > pad) line[(pad + 1L):(first_col - 1L)] else character(0)
		at_start <- !at_end && hit$line[1] > 1L && all(stringr::str_detect(ahead, "^\\s$"))
		if (!at_end && !at_start) next
		out <- rbind(out, data.frame(layer_row = lr, char = char, k = k, stringsAsFactors = FALSE))
	}
	if (is.null(out)) return(out)
	out <- out[!duplicated(out), , drop = FALSE]
	graphemes_by_row <- lapply(ann_base$content, function(x) if (is.na(x)) character(0) else helper_text_graphemes_split(x))
	out[order(out$layer_row, .mark_kind(out$char), -.mark_places(graphemes_by_row, out$layer_row, out$char, out$k)), , drop = FALSE]
}

.seam_mark_twice <- function(ann, mm, lr, char, k) {
	mine <- which(mm$layer_row == lr & mm$char == char & mm$layer_occurrence == k)
	if (length(mine) != 1L) return(list(ann = ann, mm = mm))
	for (field in intersect(c("content", "text"), names(ann))) {
		f <- helper_text_graphemes_split(ann[[field]][lr])
		here <- which(f == char)[k]
		if (!is.na(here)) ann[[field]][lr] <- paste(append(f, char, after = here), collapse = "")
	}
	later <- mm$layer_row == lr & mm$char == char & mm$layer_occurrence > k
	mm$layer_occurrence[later] <- mm$layer_occurrence[later] + 1L
	copy <- mm[mine, , drop = FALSE]
	copy$layer_occurrence <- k + 1L
	list(ann = ann, mm = rbind(mm, copy))
}

# A mark that starts a line needs no blank behind it (user 14.08.2026); taken out before the spans are
# measured, so that the fill for the descriptions is counted without it.
.edge_blanks_take <- function(ann, marks) {
	cls <- paste0("[", paste(stringr::str_escape(c(setdiff(marks, "["), "=")), collapse = ""), "]")
	main <- which(ann$is_main %in% TRUE & !is.na(ann$text))
	ann <- .edge_blanks_back(ann)
	pattern <- paste0("(", HARD_BREAK_CHAR, cls, "+) (?=[^\\s])")
	for (r in main[stringr::str_detect(ann$text[main], pattern)]) {
		found <- stringr::str_locate_all(ann$text[r], pattern)[[1]]
		for (k in seq_len(nrow(found))) {
			# (a latch sign alone is no mark of one place: '=word' is typed so elsewhere)
			if (!stringr::str_detect(stringr::str_sub(ann$text[r], found[k, 1] + 1L, found[k, 2] - 1L), "[^=]")) next
			key <- paste(r, stringr::str_sub(ann$text[r], found[k, 1] + 1L, found[k, 2] - 1L),
				stringr::str_extract(stringr::str_sub(ann$text[r], found[k, 2] + 1L), "^[^\\s]{1,6}"), sep = "\u0001")
			.MARK$edge_blanks <- union(.MARK$edge_blanks, key)
		}
	}
	ann$text[main] <- stringr::str_replace_all(ann$text[main], pattern, "\\1")
	ann
}

# The blank was typed: when a later step takes the break away, the marks stand behind their word again and the next
# word must not stick to them (208_032 'pIErna+*sin PEso', 1706_001 'ese$+reborde': typed 'pIErna+* sin', 'ese$+
# reborde'). Every blank taken out is noted for the pass (row, marks, beginning of the next word) and set again
# where its marks no longer begin a line.
.edge_blanks_back <- function(ann) {
	for (key in .MARK$edge_blanks) {
		part <- stringr::str_split_fixed(key, "\u0001", 3L)
		r <- as.integer(part[1])
		if (r > nrow(ann) || is.na(ann$text[r])) next
		found <- stringr::str_locate_all(ann$text[r], stringr::fixed(paste0(part[2], part[3])))[[1]]
		for (k in rev(seq_len(nrow(found)))) {
			if (stringr::str_detect(stringr::str_sub(ann$text[r], 1L, found[k, 1] - 1L), paste0("(^|", HARD_BREAK_CHAR, ")[^\\s\\p{L}\\p{N}]*$"))) next
			end <- found[k, 1] + nchar(part[2]) - 1L
			stringr::str_sub(ann$text[r], end + 1L, end) <- " "
		}
	}
	ann
}

# ===== BLANKS AFTER AN INTONATION SIGN =====
# The print sets the blank that belongs between an intonation sign and a pause, and between an intonation
# sign and a mark, also where the file has none ('su::,(-)' prints 'su::, (-)', 'POST;+(.)' prints
# 'POST;+ (.)'): a typed text without it read as one word (user 26.12.2026, after the examples of the
# conventions of Mondada). A mark gets the blank only where a word follows it: at the end of a word it closes and hangs
# on that word ('quoi.*' in Mondada 2018). Pauses that a mark separates stay as typed.
.typed_blanks_set <- function(ann, marks) {
	main <- which(ann$is_main %in% TRUE & !is.na(ann$content))
	if (length(main) == 0L) return(ann)
	pause <- "\\((?:\\.|-{1,3}|[0-9]+(?:[.,][0-9]+)?)\\)"
	marks <- setdiff(marks, c("[", "]", "=", " "))
	after <- if (length(marks) > 0L) paste0(pause, "|[", paste(stringr::str_escape(marks), collapse = ""), "]+[\\p{L}\\p{N}]") else pause
	# the blanks are set with a placeholder first: where they stand is kept, so that the time of a mark is still read
	# from the text as typed (one blank more moved a mark by 0.02 s and gave it to the other description, 203_023 gat)
	placeholder <- "\u0001"
	ann$content[main] <- stringr::str_replace_all(ann$content[main], paste0("(?<=[,;.?])(?=", after, ")"), placeholder)
	# ... and in front of the pause that ends an annotation, behind the talk and what hangs on it: 'su POST;+(.)' prints
	# 'su POST;+ (.)', '[en historias;](.)' prints '[en historias;] (.)' (user 26.12.2026)
	tail <- if (length(marks) > 0L) paste0("(?:", pause, "|[", paste(stringr::str_escape(marks), collapse = ""), "]|\\s)*$") else paste0("(?:", pause, "|\\s)*$")
	tail_holder <- "\u0002"
	ann$content[main] <- stringr::str_replace(ann$content[main], paste0("(?<=[\\p{L}\\p{N}][^\\s\\x01\\p{L}\\p{N}()]{0,6})(?=", pause, tail, ")"), tail_holder)
	# a mark between the talk and that pause which OPENS a description stands with the pause, the blank in front of it
	# ('su POST; +(.)'); a mark that closes one hangs on its word ('su POST;+ (.)'; user 27.12.2026). Read from the layer:
	# an action with this mark begins at its border, and none ends there.
	for (row in main[stringr::str_detect(ann$content[main], stringr::fixed(tail_holder))]) {
		g <- helper_text_graphemes_split(ann$content[row])
		at <- which(g == tail_holder)[1]
		first <- at
		while (first > 1L && g[first - 1L] %in% marks) first <- first - 1L
		if (first < at) {
			tail_text <- paste(g[seq_along(g) > at], collapse = "")
			seconds <- sum(vapply(stringr::str_extract_all(tail_text, pause)[[1]], function(p) {
				value <- suppressWarnings(as.numeric(stringr::str_replace(stringr::str_sub(p, 2L, -2L), ",", ".")))
				if (!is.na(value)) value else if (p == "(.)") 0.15 else 0.25 * (nchar(p) - 2L)
			}, numeric(1)))
			layer <- which(!(ann$is_main %in% TRUE) & !is.na(ann$content) & !is.na(ann$align_chars))
			# which border of the layer a typed mark is, is counted: the n-th mark of the annotation is the n-th border of
			# the actions with this mark that falls into the annotation (its typed pauses may run beyond its end)
			opening <- vapply(first:(at - 1L), function(p) {
				with <- layer[stringr::str_detect(ann$content[layer], stringr::fixed(g[p]))]
				inside <- function(t) t >= ann$startsec[row] - 0.05 & t <= ann$endsec[row] + seconds + 0.1
				borders <- sort(c(ann$startsec[with][inside(ann$startsec[with])], ann$endsec[with][inside(ann$endsec[with])]))
				if (length(borders) == 0L) return(FALSE)
				borders <- borders[c(TRUE, diff(borders) > 0.08)]
				# a border at the very start of an annotation that does not begin with this mark is the mark that ends the
				# annotation before, when that one ends with it (203_023 '(.)*' then 'piVOT,\u00b0*(0.2)'). Else it is the first
				# mark here, typed late (208_034 'piVOT,\u25a1(0.8)\u25a1': the action closes 0.01 s after the start)
				head <- g[seq_len(which(!(g %in% c(marks, " ", "[", "=")))[1] - 1L)]
				before <- main[ann$tierName[main] == ann$tierName[row] & ann$startsec[main] < ann$startsec[row]]
				before <- before[which.max(ann$startsec[before])]
				ends_before <- length(before) == 1L && stringr::str_ends(stringr::str_trim(ann$content[before]), stringr::fixed(g[p]))
				if (ends_before && length(borders) > 1L && borders[1] <= ann$startsec[row] + 0.05 && !(g[p] %in% head)) borders <- borders[-1L]
				nth <- sum(g[seq_len(p)] == g[p])
				if (nth > length(borders)) return(FALSE)
				any(abs(ann$startsec[with] - borders[nth]) <= 0.08) && !any(abs(ann$endsec[with] - borders[nth]) <= 0.08)
			}, logical(1))
			# closing marks of the group stay at the word, the opening ones behind them go with the pause ('piVOT,\u00b0 *(0.2)')
			keep <- if (all(opening)) 0L else max(which(!opening))
			if (keep < length(opening)) g <- c(g[seq_len(first - 1L + keep)], tail_holder, g[(first + keep):(at - 1L)], g[seq_along(g) > at])
		}
		ann$content[row] <- stringr::str_replace(paste(g, collapse = ""), stringr::fixed(tail_holder), placeholder)
	}
	ann$time_blanks <- ""
	for (row in main[stringr::str_detect(ann$content[main], stringr::fixed(placeholder))]) {
		ann$time_blanks[row] <- paste(which(helper_text_graphemes_split(ann$content[row]) == placeholder), collapse = ",")
		ann$content[row] <- stringr::str_replace_all(ann$content[row], stringr::fixed(placeholder), " ")
	}
	ann
}

# ===== MONDADA: THE ROW OF A PAUSE =====
# A pause annotated on its own (pauses and marks only, on the tier of a speaker) always stands on a numbered row of
# its own, without a speaker, and the turn before ends there - whoever talks next, whatever sign stands before it
# ('1 CUS +\u00b0eh oui\u00b0' / '2 (0.5)' / '3 CUS j'aimerais+'; Mondada conventions 6.0.1, examples 9 and 10; user
# 28.12.2026). A pause typed inside an annotation stays in its line: who transcribes decides whose pause it is.
.mondada_turn_pause_rows <- function(ann, marks, tolerance = 0.02) {
	# a pause with a symbol that no layer of this print uses as a mark is a pause all the same ('(0.9)\u2022' in 308_001,
	# where the gaze tier is typed with its arrows and is not aligned)
	pause <- ann$is_main %in% TRUE & !is.na(ann$content) & (vapply(ann$content, .is_pause_only_content, logical(1), marks) |
		stringr::str_detect(ann$content, "^(\\s*\\((?:[0-9.]+|[.\\-]{1,3})\\)\\s*|[^\\p{L}\\p{N}\\[\\]()<>=\\s])+$") %in% TRUE)
	# a pause is a pause only while nobody talks: one into which talk of another speaker falls (beyond the seam
	# tolerance) is set like talk, in the turn of its speaker, and ends no turn (206_003 'movE[s. ] (0.5) [ s:Al]e';
	# user 28.12.2026). Pause annotations of the other speaker are no talk.
	talk <- which(ann$is_main %in% TRUE & !is.na(ann$content) & !pause)
	for (i in which(pause)) {
		other <- talk[ann$tierName[talk] != ann$tierName[i]]
		covered <- pmin(ann$endsec[other], ann$endsec[i]) - pmax(ann$startsec[other], ann$startsec[i])
		if (any(covered > tolerance)) pause[i] <- FALSE
	}
	pause
}

# The row of a pause and the row of talk beside it are two lines. An action that ends at their border, its closing
# mark typed only at the start of the second row (where it also opens the next action), had no end on its line:
# the description ran on with '->' and stood as '-%' under the next row (706_002 '+(0.4)' / '+%jUntos', 402_009
# '(0.6)' / '|y exhAlo'; user: the mark ends the line of the pause). The mark is set at the end of the first row too.
.close_marks_at_row_end <- function(ann, anchor_char_set, pause_row, tolerance = 0.08) {
	main_rows <- which(ann$is_main %in% TRUE & !is.na(ann$content))
	layer_rows <- which(!(ann$is_main %in% TRUE) & !is.na(ann$content) & !is.na(ann$align_chars) & !(ann$align_mode %in% "point"))
	for (r in layer_rows) {
		g <- helper_text_graphemes_split(stringr::str_trim(ann$content[r]))
		if (length(g) < 2L) next
		mark <- g[length(g)]
		if (!(mark %in% strsplit(ann$align_chars[r], "")[[1]])) next
		for (second in main_rows[abs(ann$startsec[main_rows] - ann$endsec[r]) <= tolerance]) {
			first <- main_rows[main_rows != second & ann$tierName[main_rows] == ann$tierName[second] &
			                   abs(ann$endsec[main_rows] - ann$startsec[second]) <= 0.02]
			if (length(first) != 1L || pause_row[first] == pause_row[second]) next
			# the action runs through the first row or begins in it
			if (ann$startsec[r] > ann$endsec[first] - 0.02) next
			text_b <- helper_text_graphemes_split(ann$content[second])
			if (!(mark %in% text_b[seq_len(.verbal_head_end(text_b, anchor_char_set))])) next
			text_a <- helper_text_graphemes_split(stringr::str_trim(ann$content[first], side = "right"))
			trail <- seq_along(text_a) > max(c(0L, which(!(text_a %in% c(anchor_char_set, "=", " ")))))
			if (mark %in% text_a[trail]) next
			ann$content[first] <- paste(c(text_a, mark), collapse = "")
		}
	}
	ann
}

# The runs of pause rows: a pause row follows the pause row before it (in time) when no talk begins or runs between
# the two. It then takes the tier of that row, so that the two are joined like touching pauses of one tier.
.mondada_pause_runs <- function(ann, pause_row) {
	tier <- ann$tierName
	follows <- rep(FALSE, nrow(ann))
	rows <- which(pause_row)
	rows <- rows[order(ann$startsec[rows], rows)]
	talk <- which(ann$is_main %in% TRUE & !is.na(ann$content) & !pause_row)
	for (k in seq_along(rows)[-1L]) {
		before <- rows[k - 1L]
		i <- rows[k]
		if (before > i) next
		between <- ann$startsec[talk] < ann$startsec[i] - 0.02 & ann$endsec[talk] > ann$startsec[before] + 0.02 &
			(ann$startsec[talk] >= ann$startsec[before] - 0.02 | ann$endsec[talk] > ann$endsec[before] + 0.02)
		if (any(between)) next
		tier[i] <- tier[before]
		follows[i] <- TRUE
	}
	list(tier = tier, follows = follows)
}

# Talk of another speaker that began while the row 'previous' ran and was over before annotation i begins: the turn
# was taken and given back, so it ends there. Talk that still runs is simultaneous and breaks nothing (204_004: two
# teachers at once, each turn stays whole). A row that opens with an overlap bracket is a follower; a pause is no talk.
.other_row_began <- function(ann, keep, pause_row, previous, i, marks, tolerance = 0.1) {
	earlier <- seq_len(nrow(ann)) < i
	inside <- which(earlier & keep & ann$is_main %in% TRUE & ann$tierName != ann$tierName[i] & !pause_row & !is.na(ann$content) &
		ann$startsec > ann$startsec[previous] + tolerance & ann$endsec <= ann$startsec[i] + tolerance)
	inside <- inside[!stringr::str_detect(ann$content[inside], "^\\s*\\[")]
	any(!vapply(ann$content[inside], .is_pause_only_content, logical(1), marks))
}

# Two layer annotations stand on different sides of an edge of a pause row: the row begins or ends after the
# first has begun and no later than the second begins. Measured at the edges of the row, not in a window of the
# layer tolerance: within 0.5 s of a pause two descriptions under ONE verbal row were kept apart, and their
# shared mark was printed as a description on two lines (205_016); a description that ends with the pause row was
# joined to the next under the row behind it and printed '->+->' (1201_007).
.pause_row_between <- function(ann, pause_row, previous, i, tolerance = 0.1) {
	edges <- c(ann$startsec[pause_row], ann$endsec[pause_row])
	any(edges > ann$startsec[previous] + tolerance & edges <= ann$startsec[i] + tolerance)
}


# ===== MARK IDENTITY =====
# Every typed mark of the verbal rows that the matching paired is ONE character of its own from the private use
# area for the whole run: its identity. A layer mark carries the identity of the verbal mark it meets. Nobody
# asks for "the n-th mark of this character":
# - folding = two identities on one printed place: the second is written as the first, in every row
#   (apply_symbol_merge), and everything that names a mark follows through its position (.mark_follow);
# - doubling at a line break = one identity on two places: the number beside an identity is 1, or 2 for its
#   second place (.seam_split_apply);
# - a mark is looked up in a text by .mark_place().
# The output puts the typed characters back, and the numbers count typed characters again (.mark_places_leave).

# State of the running pass. .render_pass() sets it and clears it when the pass ends, however it ends:
#   kind         the typed character of each identity
#   folded       the marks that are folded in the running round (.marks_folded())
#   edge_blanks  the typed blanks taken out behind marks at a line edge (.edge_blanks_take())
#   early_log    the early breaks the pass has set (.search_early_break_note())
.MARK <- new.env()

# The kind of a mark: the typed character of an identity; a typed character is its own kind.
.mark_kind <- function(x) {
	kinds <- .MARK$kind
	if (is.null(kinds) || length(x) == 0L) return(x)
	hit <- match(x, names(kinds))
	found <- !is.na(hit)
	if (any(found)) x[found] <- kinds[hit[found]]
	x
}

# The marks of `set` and every identity of one of these kinds.
.mark_set_with_places <- function(set) {
	kinds <- .MARK$kind
	if (is.null(kinds)) return(set)
	unique(c(set, names(kinds)[kinds %in% set]))
}

# The same for a table of marks (rows | chars | numbers) in the graphemes of all rows.
.mark_places <- function(graphemes_by_row, rows, chars, numbers) {
	vapply(seq_along(rows), function(k) {
		if (is.na(rows[k])) return(NA_integer_)
		.mark_place(graphemes_by_row[[rows[k]]], chars[k], numbers[k])
	}, integer(1))
}

# The number of the mark at `index` among the places of its character up to there.
.mark_number_at <- function(graphemes, index) {
	if (is.na(index)) return(NA_integer_)
	sum(graphemes[seq_len(index)] == graphemes[index])
}

# The mark of the same kind before (step -1) or behind (step 1) a mark in the graphemes of a text: the other
# end of a description is the neighbour of its kind, whatever identity it has. `occurrence` 0 = there is none.
.mark_neighbor <- function(graphemes, char, number, step) {
	none <- list(char = char, occurrence = 0L, index = NA_integer_)
	at <- .mark_place(graphemes, char, number)
	if (is.na(at)) return(none)
	of_kind <- which(.mark_kind(graphemes) == .mark_kind(char))
	here <- match(at, of_kind) + step
	if (here < 1L || here > length(of_kind)) return(none)
	list(char = graphemes[of_kind[here]], occurrence = .mark_number_at(graphemes, of_kind[here]), index = of_kind[here])
}

# One step that changes the marks of the frame (fold, roles of unfolded halves): `old` and `new` are the
# graphemes by row before and after, `to` the new index of every old grapheme (NULL = unchanged positions),
# `main_at` / `layer_at` where each match stood in `old`. Everything that names a mark of a changed row by
# character and number (matches, time tables, rectangle directives) follows through the position.
.mark_follow <- function(ann, mm_matches, old, new, to = NULL, main_at = NULL, layer_at = NULL) {
	changed <- which(!mapply(identical, old, new))
	if (length(changed) == 0L && is.null(main_at)) return(list(ann = ann, mm = mm_matches))
	moved <- function(row, index) if (is.null(to) || is.na(index)) index else to[[row]][index]
	identities <- names(.MARK$kind)
	for (r in changed) {
		ann$content[r] <- paste(new[[r]], collapse = "")
		# a row aligns by the marks it holds: an identity it got from another mark is one of them
		if (!is.na(ann$align_chars[r]) && nzchar(ann$align_chars[r])) {
			held <- helper_text_graphemes_split(ann$align_chars[r])
			ann$align_chars[r] <- paste(c(held, setdiff(unique(new[[r]][new[[r]] %in% identities]), held)), collapse = "")
		}
		for (column in intersect(c("symbol_times_table", "rect_directives"), names(ann))) {
			table <- ann[[column]][[r]]
			if (!is.data.frame(table) || nrow(table) == 0L) next
			at <- .mark_places(old, rep(r, nrow(table)), table$char, table$occurrence)
			for (k in which(!is.na(at))) {
				index <- moved(r, at[k])
				table$char[k] <- new[[r]][index]
				table$occurrence[k] <- .mark_number_at(new[[r]], index)
			}
			ann[[column]][[r]] <- table
		}
	}
	if (!is.null(mm_matches) && nrow(mm_matches) > 0L) {
		if (is.null(main_at)) main_at <- .mark_places(old, mm_matches$main_row, mm_matches$char, mm_matches$main_occurrence)
		if (is.null(layer_at)) layer_at <- .mark_places(old, mm_matches$layer_row, mm_matches$char, mm_matches$layer_occurrence)
		for (m in seq_len(nrow(mm_matches))) {
			main_row <- mm_matches$main_row[m]
			layer_row <- mm_matches$layer_row[m]
			if (!is.na(main_at[m])) {
				index <- moved(main_row, main_at[m])
				mm_matches$char[m] <- new[[main_row]][index]
				mm_matches$main_occurrence[m] <- .mark_number_at(new[[main_row]], index)
			}
			if (!is.na(layer_at[m])) {
				index <- moved(layer_row, layer_at[m])
				# the layer mark stands under the identity of its verbal mark, or it met two and kept the other
				mm_matches$layer_occurrence[m] <- if (identical(new[[layer_row]][index], mm_matches$char[m])) {
					.mark_number_at(new[[layer_row]], index)
				} else NA_integer_
			}
		}
	}
	list(ann = ann, mm = mm_matches)
}

# The printed place of a mark that is named in the frame of the round (the text before folding): `fold` is
# what apply_symbol_merge() hands on (old, new, to).
.mark_printed <- function(fold, row, char, number) {
	same <- list(char = char, occurrence = number, shared = 1L)
	if (is.null(fold) || is.na(row) || row > length(fold$old)) return(same)
	at <- .mark_place(fold$old[[row]], char, number)
	if (is.na(at)) return(same)
	index <- fold$to[[row]][at]
	list(char = fold$new[[row]][index], occurrence = .mark_number_at(fold$new[[row]], index),
	     shared = sum(fold$to[[row]] == index))
}

# The unfolded marks (rows of no_fold, named in the frame of the round) as they stand in the print: `char` |
# `occurrence` the opening half, `char_first` | `first` the closing half.
.no_fold_printed <- function(no_fold, fold) {
	if (is.null(no_fold) || nrow(no_fold) == 0L) return(no_fold)
	no_fold$char_first <- .no_fold_first(no_fold)
	for (k in seq_len(nrow(no_fold))) {
		opening <- .mark_printed(fold, no_fold$row[k], no_fold$char[k], no_fold$occurrence[k])
		closing <- .mark_printed(fold, no_fold$row[k], no_fold$char_first[k], no_fold$first[k])
		no_fold$char[k] <- opening$char
		no_fold$occurrence[k] <- opening$occurrence
		no_fold$char_first[k] <- closing$char
		no_fold$first[k] <- closing$occurrence
	}
	no_fold
}

# The identity of the closing half of each unfolded mark: its own, or the one of the opening half (a mark
# the engine doubled is one identity on two places).
.no_fold_first <- function(no_fold) {
	if (is.null(no_fold$char_first)) return(no_fold$char)
	ifelse(is.na(no_fold$char_first), no_fold$char, no_fold$char_first)
}

# Rows of no_fold from several sources in one table.
.no_fold_bind <- function(...) {
	frames <- Filter(function(x) !is.null(x) && nrow(x) > 0L, list(...))
	if (length(frames) == 0L) return(NULL)
	frames <- lapply(frames, function(x) {
		x$char_first <- .no_fold_first(x)
		x[, c("row", "char", "occurrence", "first", "char_first"), drop = FALSE]
	})
	do.call(rbind, frames)
}

# Which texts hold a mark of the kind of `char`?
.mark_kind_in_text <- function(texts, char) {
	found <- rep(FALSE, length(texts))
	for (one in .mark_set_with_places(.mark_kind(char))) {
		found <- found | (stringr::str_detect(texts, stringr::fixed(one)) %in% TRUE)
	}
	found
}

# A text read from a print as a pattern for the worked text: a typed mark stands for every mark of its kind.
.mark_kind_pattern <- function(text) {
	kinds <- .MARK$kind
	if (length(kinds) == 0L) return(stringr::str_escape(text))
	parts <- vapply(helper_text_graphemes_split(text), function(g) {
		places <- names(kinds)[kinds == g]
		if (length(places) == 0L) return(stringr::str_escape(g))
		paste0("(?:", paste(c(stringr::str_escape(g), places), collapse = "|"), ")")
	}, character(1))
	paste(parts, collapse = "")
}

# Texts with the typed characters in place of the identities, one for one: a pattern from a profile or an
# option is written for the typed text.
.mark_typed_text <- function(texts) {
	kinds <- .MARK$kind
	if (length(kinds) == 0L) return(texts)
	held <- !is.na(texts) & stringr::str_detect(texts, "[\\uE100-\\uF8FF]")
	if (any(held)) texts[held] <- chartr(paste(names(kinds), collapse = ""), paste(kinds, collapse = ""), texts[held])
	texts
}

# The typed number of a mark: its number among the marks of its kind in the graphemes of its row. Only the
# way out asks for it (.mark_places_leave), and what is read from a finished print.
.mark_typed_number <- function(graphemes, char, occurrence) {
	at <- .mark_place(graphemes, char, occurrence)
	if (is.na(at)) return(occurrence)
	sum(.mark_kind(graphemes[seq_len(at)]) == .mark_kind(char))
}

# Runs of a row: graphemes that only marks, latch, slur, line break or blanks part belong to one run.
.mark_runs <- function(graphemes, marks) {
	inside <- graphemes %in% c(marks, "[", "=", "_", HARD_BREAK_CHAR) | stringr::str_detect(graphemes, "^\\s$")
	cumsum(c(TRUE, !(inside[-1] & inside[-length(inside)])))
}

# The way in. `tables`: data frames that name marks in typed counting, as row | char | occurrence | first
# (unfolded marks) or layer_row | char | layer_close (seams); they come back naming identities.
.mark_places_enter <- function(ann, mm_matches, marks, tables = list()) {
	out <- list(ann = ann, mm = mm_matches, tables = tables, kind = NULL)
	if (is.null(mm_matches) || nrow(mm_matches) == 0L) return(out)
	marks <- setdiff(marks, "[")
	rows <- sort(unique(c(mm_matches$main_row, mm_matches$layer_row)))
	old <- vector("list", nrow(ann))
	for (r in seq_len(nrow(ann))) old[[r]] <- if (is.na(ann$content[r])) character(0) else helper_text_graphemes_split(ann$content[r])
	new <- old
	main_at <- .mark_places(old, mm_matches$main_row, mm_matches$char, mm_matches$main_occurrence)
	layer_at <- .mark_places(old, mm_matches$layer_row, mm_matches$char, mm_matches$layer_occurrence)
	kind <- character(0)
	for (r in sort(unique(mm_matches$main_row))) {
		for (index in sort(unique(main_at[mm_matches$main_row == r & !is.na(main_at) & !is.na(layer_at)]))) {
			if (!(old[[r]][index] %in% marks) || length(kind) >= 0xF8FFL - MARK_PLACE_FIRST) next
			identity <- intToUtf8(MARK_PLACE_FIRST + length(kind))
			kind[identity] <- old[[r]][index]
			new[[r]][index] <- identity
		}
	}
	for (m in seq_len(nrow(mm_matches))) {
		if (is.na(main_at[m]) || is.na(layer_at[m])) next
		identity <- new[[mm_matches$main_row[m]]][main_at[m]]
		layer_row <- mm_matches$layer_row[m]
		# a layer mark that met two verbal marks keeps the first
		if (identity %in% names(kind) && !(new[[layer_row]][layer_at[m]] %in% names(kind))) new[[layer_row]][layer_at[m]] <- identity
	}
	# a layer mark without a partner beside a paired one of its kind is the other half of that boundary: the
	# seam of two descriptions typed with two marks over one verbal mark
	for (r in sort(unique(mm_matches$layer_row))) {
		g <- new[[r]]
		free <- which(g %in% marks)
		placed <- which(g %in% names(kind))
		if (length(free) == 0L || length(placed) == 0L) next
		runs <- .mark_runs(g, c(marks, names(kind)))
		for (u in free) {
			beside <- placed[runs[placed] == runs[u] & kind[g[placed]] == g[u]]
			if (length(beside) == 0L) next
			new[[r]][u] <- g[beside[order(abs(beside - u), beside)[1]]]
		}
	}
	for (r in rows[vapply(rows, function(r) !identical(old[[r]], new[[r]]), logical(1))]) {
		fragments <- if (!is.null(ann$fragments)) ann$fragments[[r]] else NULL
		if (is.data.frame(fragments) && nrow(fragments) > 0L) {
			offset <- 0L
			for (f in seq_len(nrow(fragments))) {
				offset <- offset + length(helper_text_graphemes_split(fragments$sep_before[f]))
				n <- if (is.na(fragments$content[f])) 0L else length(helper_text_graphemes_split(fragments$content[f]))
				if (n > 0L && offset + n <= length(new[[r]])) fragments$content[f] <- paste(new[[r]][offset + seq_len(n)], collapse = "")
				offset <- offset + n
			}
			out$ann$fragments[[r]] <- fragments
		}
		if (!is.na(ann$align_chars[r]) && nzchar(ann$align_chars[r])) {
			out$ann$align_chars[r] <- paste(c(ann$align_chars[r], unique(new[[r]][new[[r]] %in% names(kind)])), collapse = "")
		}
	}
	followed <- .mark_follow(out$ann, mm_matches, old, new, NULL, main_at, layer_at)
	out$ann <- followed$ann
	out$mm <- followed$mm
	identity_of <- function(row, char, number) {
		at <- if (is.na(row) || is.na(number)) NA_integer_ else .mark_place(old[[row]], char, number)
		if (is.na(at)) return(list(char = char, occurrence = number))
		list(char = new[[row]][at], occurrence = .mark_number_at(new[[row]], at))
	}
	for (name in names(tables)) {
		frame <- tables[[name]]
		if (is.null(frame) || nrow(frame) == 0L) next
		given <- frame
		for (k in seq_len(nrow(frame))) {
			if ("layer_close" %in% names(frame)) {
				closing <- identity_of(given$layer_row[k], given$char[k], given$layer_close[k])
				opening <- identity_of(given$layer_row[k], given$char[k], given$layer_close[k] + 1L)
				frame$char[k] <- closing$char
				frame$layer_close[k] <- closing$occurrence
				frame$char_open[k] <- opening$char
				frame$layer_open[k] <- opening$occurrence
			} else {
				opening <- identity_of(given$row[k], given$char[k], given$occurrence[k])
				closing <- identity_of(given$row[k], given$char[k], given$first[k])
				frame$char[k] <- opening$char
				frame$occurrence[k] <- opening$occurrence
				frame$char_first[k] <- closing$char
				frame$first[k] <- closing$occurrence
			}
		}
		out$tables[[name]] <- frame
	}
	out$kind <- kind
	out
}

# The way out: the typed characters back in everything the layout hands on, and the numbers of the marks in
# typed counting, because callers (mica) read both. `frame` is the frame of the last round (before folding)
# with its matches `mm_frame`, `fold` what the folding of that round did; the anchors and warnings count in
# the printed text of their row.
.mark_places_leave <- function(ann, frame, mm_frame, fold, kind, align_chars_typed, anchor_chars_typed) {
	ann$align_chars <- align_chars_typed
	events_given <- attr(ann, "merge_events")
	if (!is.null(events_given)) attr(ann, "merge_events") <- events_given[!(names(events_given) %in% c("char_first", "place_char", "place_occurrence"))]
	split <- function(x) if (is.na(x)) character(0) else helper_text_graphemes_split(x)
	base <- lapply(frame$content, split)
	text <- lapply(if (is.null(ann$text)) ann$content else ann$text, split)
	typed <- function(graphemes, char, occurrence) {
		vapply(seq_along(char), function(k) as.integer(.mark_typed_number(graphemes, char[k], occurrence[k])), integer(1))
	}
	typed_rows <- function(texts, row, char, occurrence) {
		vapply(seq_along(char), function(k) as.integer(.mark_typed_number(texts[[row[k]]], char[k], occurrence[k])), integer(1))
	}
	if (!is.null(mm_frame) && nrow(mm_frame) > 0L) {
		mm_frame$main_occurrence <- typed_rows(base, mm_frame$main_row, mm_frame$char, mm_frame$main_occurrence)
		mm_frame$layer_occurrence <- typed_rows(base, mm_frame$layer_row, mm_frame$char, mm_frame$layer_occurrence)
	}
	attr(ann, "mm_matches") <- mm_frame
	events <- attr(ann, "merge_events")
	if (!is.null(events) && nrow(events) > 0L) {
		events$occurrence_first <- typed_rows(base, events$row, events_given$char_first, events$occurrence_first)
		events$occurrence_second <- typed_rows(base, events$row, events$char, events$occurrence_second)
		attr(ann, "merge_events") <- events
	}
	# the fold table as callers know it: by row and typed character, the printed number of each typed mark
	if (!is.null(fold)) {
		map <- vector("list", nrow(ann))
		for (r in seq_len(nrow(ann))) {
			if (is.na(frame$content[r]) || length(fold$old[[r]]) == 0L) next
			old_kinds <- .mark_kind(fold$old[[r]])
			new_kinds <- .mark_kind(fold$new[[r]])
			map_row <- list()
			for (index in which(fold$old[[r]] %in% anchor_chars_typed | old_kinds != fold$old[[r]])) {
				of_kind <- old_kinds[index]
				if (!(of_kind %in% anchor_chars_typed)) next
				printed <- sum(new_kinds[seq_len(fold$to[[r]][index])] == of_kind)
				map_row[[of_kind]] <- c(map_row[[of_kind]], as.integer(printed))
			}
			map[[r]] <- map_row
		}
		attr(ann, "merge_map") <- map
	}
	for (r in seq_len(nrow(ann))) {
		for (column in intersect(c("symbol_times_table", "rect_directives"), names(ann))) {
			table <- frame[[column]][[r]]
			if (is.data.frame(table) && nrow(table) > 0L) table$occurrence <- typed(base[[r]], table$char, table$occurrence)
			ann[[column]][r] <- list(table)
		}
		specs <- if (!is.null(ann$anchor_specs)) ann$anchor_specs[[r]] else NULL
		if (is.data.frame(specs) && nrow(specs) > 0L) {
			specs$occurrence <- typed(text[[r]], specs$char, specs$occurrence)
			ann$anchor_specs[[r]] <- specs
		}
	}
	report <- attr(ann, "anchor_report")
	if (!is.null(report) && nrow(report) > 0L) {
		report$occurrence <- typed_rows(text, report$row, report$char, report$occurrence)
		attr(ann, "anchor_report") <- report
	}
	warnings <- attr(ann, "render_warnings")
	for (w in seq_along(warnings)) {
		if (is.null(warnings[[w]]$char) || is.null(warnings[[w]]$occurrence) || is.null(warnings[[w]]$row)) next
		warnings[[w]]$occurrence <- .mark_typed_number(text[[warnings[[w]]$row]], warnings[[w]]$char, warnings[[w]]$occurrence)
	}
	attr(ann, "render_warnings") <- warnings
	if (length(kind) == 0L) return(ann)
	from <- paste(names(kind), collapse = "")
	to <- paste(kind, collapse = "")
	back <- function(v) {
		if (is.character(v)) {
			hit <- !is.na(v) & stringr::str_detect(v, "[\\uE100-\\uF8FF]")
			if (any(hit)) v[hit] <- chartr(from, to, v[hit])
			return(v)
		}
		if (is.list(v)) { a <- attributes(v); v <- lapply(v, back); attributes(v) <- lapply(a, back); return(v) }
		v
	}
	a <- attributes(ann); out <- back(unclass(ann)); attributes(out) <- lapply(a, back); out
}

# The unfolded marks named in one text, named as they stand in another text with the marks at the same
# positions (`from`, `to`: graphemes by row).
.no_fold_rename <- function(no_fold, from, to) {
	if (is.null(no_fold) || nrow(no_fold) == 0L) return(no_fold)
	no_fold$char_first <- .no_fold_first(no_fold)
	for (k in seq_len(nrow(no_fold))) {
		row <- no_fold$row[k]
		opening <- .mark_place(from[[row]], no_fold$char[k], no_fold$occurrence[k])
		closing <- .mark_place(from[[row]], no_fold$char_first[k], no_fold$first[k])
		if (!is.na(opening)) {
			no_fold$char[k] <- to[[row]][opening]
			no_fold$occurrence[k] <- .mark_number_at(to[[row]], opening)
		}
		if (!is.na(closing)) {
			no_fold$char_first[k] <- to[[row]][closing]
			no_fold$first[k] <- .mark_number_at(to[[row]], closing)
		}
	}
	no_fold
}

# The typed numbers of marks named by row | char | number in `texts` (one text per row).
.mark_typed_numbers <- function(texts, rows, chars, numbers) {
	vapply(seq_along(rows), function(k) {
		as.integer(.mark_typed_number(helper_text_graphemes_split(texts[rows[k]]), chars[k], numbers[k]))
	}, integer(1))
}

# Marks put into a new order keep, kind by kind, the order they had: equal marks never change places, the
# first one typed stays the first.
.marks_kind_order_kept <- function(before, after) {
	kinds_before <- .mark_kind(before)
	kinds_after <- .mark_kind(after)
	for (kind in unique(kinds_after[duplicated(kinds_after)])) {
		after[kinds_after == kind] <- before[kinds_before == kind]
	}
	after
}

# The printed marks of the rows `rows` that hold more than one typed mark, as keys "row char number".
.marks_folded <- function(fold, rows) {
	if (is.null(fold)) return(character(0))
	unlist(lapply(rows, function(r) {
		twice <- unique(fold$to[[r]][duplicated(fold$to[[r]])])
		if (length(twice) == 0L) return(character(0))
		paste(r, fold$new[[r]][twice], vapply(twice, function(index) .mark_number_at(fold$new[[r]], index), integer(1)))
	}))
}
