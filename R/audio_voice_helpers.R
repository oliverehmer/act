#' Helper: Check a voice disguise specification
#'
#' A voice specification is a plain list \code{list(steps = list(...))}. Each
#' step is \code{list(kind = <kind>, <values>)} and the steps are applied in the
#' order given.
#'
#' Step 1 is a voice method: \code{together} (\code{factor}), \code{shift}
#' (\code{timbre}, \code{pitch}, \code{range}; all optional), \code{wtimbre}
#' (\code{timbre_from}, \code{timbre_to}, \code{pitch} optional),
#' \code{wpitch} (\code{wander}; \code{range}, \code{timbre}, \code{pitch}
#' optional), \code{melody} (\code{wander}; \code{timbre}, \code{pitch}
#' optional), \code{coarse} (\code{order}; \code{timbre} optional),
#' \code{source} (\code{pitch}; \code{timbre} optional), \code{whisper}
#' (\code{timbre} optional), \code{rbshift} (\code{timbre}, \code{pitch}) or
#' \code{mcadams} (\code{alpha}).
#'
#' A second voice method can only be \code{wpitch}, directly after a Praat
#' method other than \code{wpitch}, or after \code{mcadams}. Then come the
#' effects, each at most once: \code{telephone}, and \code{vibrato},
#' \code{tremolo}, \code{robot}, \code{flanger} (each with an optional
#' \code{strength} from 0 to 1, default 0.8; \code{vibrato} and
#' \code{tremolo} also with an optional \code{freq} in Hz, default 5).
#'
#' @param voice List; the specification.
#'
#' @return Character vector of problems; empty when the specification is fine.
#'
#' @seealso \link{helper_audio_voice_apply}
#'
#' @export
#'
#' @examples
#' act::helper_audio_voice_check(list(steps = list(list(kind = "shift", timbre = 1.15))))
#'
helper_audio_voice_check <- function(voice) {
	if (!is.list(voice) || !is.list(voice$steps) || length(voice$steps) == 0) {
		return("The voice must be a list with a non-empty list `steps`.")
	}
	extra <- setdiff(names(voice), "steps")
	problems <- if (length(extra)) sprintf("Unknown entry `%s` beside `steps`.", extra) else character(0)
	ranges <- .audio_voice_ranges()
	kinds <- character(length(voice$steps))
	for (i in seq_along(voice$steps)) {
		step <- voice$steps[[i]]
		kind <- if (is.list(step)) step[["kind"]] else NULL
		if (!is.character(kind) || length(kind) != 1 || is.na(kind) || !kind %in% names(ranges)) {
			problems <- c(problems, sprintf("Step %d has no known `kind`.", i))
			kinds[i] <- ""
			next
		}
		kinds[i] <- kind
		spec <- ranges[[kind]]
		keys <- setdiff(names(step), "kind")
		for (key in setdiff(keys, names(spec))) {
			problems <- c(problems, sprintf("Step %d (%s): unknown value `%s`.", i, kind, key))
		}
		if (anyDuplicated(names(step))) problems <- c(problems, sprintf("Step %d (%s): a value is given twice.", i, kind))
		for (key in names(spec)) {
			rule <- spec[[key]]
			value <- step[[key]]
			if (is.null(value)) {
				if (rule$required) problems <- c(problems, sprintf("Step %d (%s): `%s` is missing.", i, kind, key))
				next
			}
			if (!is.numeric(value) || length(value) != 1 || !is.finite(value) || value < rule$min - 1e-9 || value > rule$max + 1e-9) {
				problems <- c(problems, sprintf("Step %d (%s): `%s` must be a number from %s to %s.", i, kind, key, format(rule$min), format(rule$max)))
			} else if (rule$whole && abs(value - round(value)) > 1e-9) {
				problems <- c(problems, sprintf("Step %d (%s): `%s` must be a whole number.", i, kind, key))
			}
		}
	}

	effects <- .audio_voice_effect_kinds()
	methods <- .audio_voice_method_kinds()
	if (kinds[1] %in% effects) problems <- c(problems, "Step 1 must be a voice method, not an effect.")
	is_method <- kinds %in% methods
	for (i in which(is_method)) {
		if (i == 1) next
		if (kinds[i] != "wpitch") {
			problems <- c(problems, sprintf("Step %d: the only second voice method is wpitch, not %s.", i, kinds[i]))
		} else if (i != 2 || !kinds[1] %in% c(setdiff(.audio_voice_praat_kinds(), "wpitch"), "mcadams")) {
			problems <- c(problems, sprintf("Step %d: wpitch is only a second step directly after a Praat method or mcadams, not after wpitch.", i))
		}
	}
	if (any(is_method) && any(kinds %in% effects) && max(which(is_method)) > min(which(kinds %in% effects))) {
		problems <- c(problems, "Effects come after the voice methods.")
	}
	for (kind in unique(kinds[kinds %in% effects])) {
		if (sum(kinds == kind) > 1) problems <- c(problems, sprintf("The effect %s is used more than once.", kind))
	}
	problems
}

#' Helper: Which programs for the voice disguise are there
#'
#' \code{ffmpeg} is needed for every voice, \code{praat} for the methods
#' \code{shift}, \code{wtimbre}, \code{wpitch}, \code{melody}, \code{coarse},
#' \code{source} and \code{whisper} (option \code{act.path.praat}),
#' \code{rubberband} for \code{rbshift} (option \code{act.path.rubberband};
#' empty = the program on the search path or in the Homebrew folders).
#'
#' @param tools Character vector; which of \code{"ffmpeg"}, \code{"praat"} and
#'   \code{"rubberband"} to look for.
#'
#' @return Named logical vector.
#'
#' @export
#'
#' @examples
#' act::helper_audio_voice_tools()
#'
helper_audio_voice_tools <- function(tools = c("ffmpeg", "praat", "rubberband")) {
	vapply(tools, function(tool) {
		switch(tool,
			ffmpeg     = isTRUE(as.logical(helper_ffmpeg_check("ffmpeg"))),
			praat      = nzchar(.audio_voice_praat_path()),
			rubberband = nzchar(.audio_voice_rubberband_path()),
			cli::cli_abort("Unknown tool {.val {tool}}."))
	}, logical(1))
}

#' Helper: The programs a voice needs
#'
#' @param voice List; a voice specification, see \link{helper_audio_voice_check}.
#'
#' @return Character vector of tool names as \link{helper_audio_voice_tools}
#'   takes them.
#'
#' @export
#'
#' @examples
#' act::helper_audio_voice_needs(list(steps = list(list(kind = "mcadams", alpha = 0.7))))
#'
helper_audio_voice_needs <- function(voice) {
	kinds <- vapply(voice$steps, function(s) s$kind, character(1))
	c("ffmpeg",
		if (any(kinds %in% .audio_voice_praat_kinds())) "praat",
		if ("rbshift" %in% kinds) "rubberband")
}

#' Helper: Disguise the voice of a sound file
#'
#' Applies the steps of a voice specification (see
#' \link{helper_audio_voice_check}) to a sound file and writes a .wav (16 bit)
#' with exactly the same number of samples and the same sample rate as the
#' input. Every method keeps the number of channels. Wandering methods
#' draw their random curves anew in every run; they are not written anywhere.
#'
#' Methods \code{shift}, \code{wtimbre}, \code{wpitch}, \code{melody},
#' \code{coarse}, \code{source} and \code{whisper} need Praat (pitch floor and
#' ceiling are fixed at 75 and 600 Hz), \code{rbshift} needs Rubber Band.
#'
#' @param input Character; path of a sound file (.wav).
#' @param output Character; path of the .wav to write. An existing file is not
#'   replaced.
#' @param voice List; the specification.
#' @param work Character; an existing folder for the working copies of the
#'   sound. They are removed at the end. \code{NULL} (the default) = the
#'   temporary folder of the session.
#'
#' @return The path of the output, invisibly. A missing program ends in an
#'   error of class \code{act_voice_tool_missing}.
#'
#' @seealso \link{helper_audio_voice_check}, \link{helper_audio_voice_tools}
#'
#' @export
#'
#' @examples
#' \dontrun{
#' act::helper_audio_voice_apply("talk.wav", "talk_disguised.wav",
#'   voice = list(steps = list(list(kind = "shift", timbre = 1.15, pitch = 0.85))))
#' }
#'
helper_audio_voice_apply <- function(input, output, voice, work = NULL) {
	.audio_voice_apply(input = input, output = output, voice = voice, seed = NULL, work = work)
}

# seed is for tests only: it fixes the wandering curves
.audio_voice_apply <- function(input, output, voice, seed = NULL, work = NULL) {
	problems <- helper_audio_voice_check(voice)
	if (length(problems)) {
		cli::cli_abort(c("The voice specification is not valid.", stats::setNames(.audio_voice_cli_escape(problems), rep("x", length(problems)))))
	}
	if (!file.exists(input)) cli::cli_abort("Sound file {.file {input}} does not exist.")
	if (file.exists(output)) cli::cli_abort("{.file {output}} exists already, it is not replaced.")
	.audio_voice_require(voice)

	if (!is.null(work) && !(is.character(work) && length(work) == 1 && !is.na(work) && dir.exists(work))) {
		cli::cli_abort("{.arg work} is not an existing folder.")
	}
	work <- tempfile("voice_", tmpdir = if (is.null(work)) tempdir() else work)
	dir.create(work)
	on.exit(unlink(work, recursive = TRUE), add = TRUE)

	source_wav <- file.path(work, "source.wav")
	.audio_voice_ffmpeg(c("-i", input, "-map", "0:a:0", "-c:a", "pcm_s16le"), source_wav)
	info <- .audio_voice_probe(source_wav)

	current <- source_wav
	for (i in seq_along(voice$steps)) {
		next_wav <- file.path(work, sprintf("step%d.wav", i))
		.audio_voice_step(voice$steps[[i]], current, next_wav, info, seed, work)
		# uncompressed copies of a long recording are large: none is kept longer than it is read
		unlink(current)
		current <- next_wav
	}
	if (!file.copy(current, output, overwrite = FALSE)) cli::cli_abort("Could not write {.file {output}}.")
	invisible(output)
}

# cli reads braces as code: problem texts are data
.audio_voice_cli_escape <- function(x) {
	stringr::str_replace_all(stringr::str_replace_all(x, stringr::fixed("{"), "{{"), stringr::fixed("}"), "}}")
}

.audio_voice_effect_kinds <- function() c("telephone", "vibrato", "tremolo", "robot", "flanger")

.audio_voice_praat_kinds <- function() c("shift", "wtimbre", "wpitch", "melody", "coarse", "source", "whisper")

.audio_voice_method_kinds <- function() c("together", .audio_voice_praat_kinds(), "rbshift", "mcadams")

.audio_voice_rule <- function(min, max, required = FALSE, whole = FALSE) {
	list(min = min, max = max, required = required, whole = whole)
}

.audio_voice_ranges <- function() {
	timbre <- .audio_voice_rule(0.8, 1.25)
	pitch  <- .audio_voice_rule(0.6, 1.4)
	wander <- .audio_voice_rule(0, 0.2, required = TRUE)
	range  <- .audio_voice_rule(0, 1)
	strength <- .audio_voice_rule(0, 1)
	list(
		together  = list(factor = .audio_voice_rule(0.5, 1.5, required = TRUE)),
		shift     = list(timbre = timbre, pitch = pitch, range = range),
		wtimbre   = list(timbre_from = .audio_voice_rule(0.8, 1.25, required = TRUE),
		                 timbre_to = .audio_voice_rule(0.8, 1.25, required = TRUE), pitch = pitch),
		wpitch    = list(wander = wander, range = range, timbre = timbre, pitch = pitch),
		melody    = list(wander = wander, timbre = timbre, pitch = pitch),
		coarse    = list(order = .audio_voice_rule(4, 12, required = TRUE, whole = TRUE), timbre = timbre),
		source    = list(pitch = .audio_voice_rule(0.6, 1.4, required = TRUE), timbre = timbre),
		whisper   = list(timbre = timbre),
		rbshift   = list(timbre = .audio_voice_rule(0.8, 1.25, required = TRUE), pitch = .audio_voice_rule(0.6, 1.4, required = TRUE)),
		mcadams   = list(alpha = .audio_voice_rule(0.6, 1, required = TRUE)),
		telephone = list(),
		vibrato   = list(strength = strength, freq = .audio_voice_rule(0.1, 20)),
		tremolo   = list(strength = strength, freq = .audio_voice_rule(0.1, 20)),
		robot     = list(strength = strength),
		flanger   = list(strength = strength))
}

.audio_voice_require <- function(voice) {
	needed <- helper_audio_voice_needs(voice)
	found <- helper_audio_voice_tools(needed)
	if (all(found)) return(invisible(NULL))
	tool <- needed[!found][1]
	option <- paste0("act.path.", tool)
	cli::cli_abort(c("The program {.val {tool}} is needed for this voice and was not found.",
		"i" = "Set the option {.field {option}} to the program."),
		class = "act_voice_tool_missing", tool = tool, option = option)
}

#' Helper: Hum a sound along its pitch
#'
#' Writes a hum (Praat \code{To Pitch} and \code{To Sound (hum)}, pitch 75 to
#' 600 Hz) that follows the pitch of the input, with the loudness of the input
#' on average. Parts without voice are silent. The words cannot be heard. The
#' filter graph of the mode \code{"hum"} of \link{helper_audio_filter_parts}
#' mixes it into the marked ranges.
#'
#' @param input Character; path of a sound file (.wav).
#' @param output Character; path of the .wav to write (mono, 44.1 kHz). An
#'   existing file is not replaced.
#'
#' @return The path of the output, invisibly. A missing Praat ends in an error
#'   of class \code{act_voice_tool_missing}.
#'
#' @export
#'
#' @examples
#' \dontrun{
#' act::helper_audio_hum_apply("cut.wav", "cut_hum.wav")
#' }
#'
helper_audio_hum_apply <- function(input, output) {
	if (!file.exists(input)) cli::cli_abort("Sound file {.file {input}} does not exist.")
	if (file.exists(output)) cli::cli_abort("{.file {output}} exists already, it is not replaced.")
	if (!helper_audio_voice_tools("praat")) {
		cli::cli_abort(c("The program {.val praat} is needed for the hum and was not found.",
			"i" = "Set the option {.field act.path.praat} to the program."),
			class = "act_voice_tool_missing", tool = "praat", option = "act.path.praat")
	}
	.audio_voice_praat_run("voice_hum.praat", input, output, list())
	invisible(output)
}

#' Helper: The values a voice step takes
#'
#' @return Named list, one entry per kind of step; each holds the values of the
#'   kind with \code{min}, \code{max}, \code{required} and \code{whole}.
#'
#' @seealso \link{helper_audio_voice_check}
#'
#' @export
#'
#' @examples
#' act::helper_audio_voice_ranges()$mcadams
#'
helper_audio_voice_ranges <- function() .audio_voice_ranges()

#' Helper: The kinds of voice steps
#'
#' @return List with the character vectors \code{method} (voice methods) and
#'   \code{effect} (effects).
#'
#' @seealso \link{helper_audio_voice_check}
#'
#' @export
#'
#' @examples
#' act::helper_audio_voice_kinds()$effect
#'
helper_audio_voice_kinds <- function() {
	list(method = .audio_voice_method_kinds(), effect = .audio_voice_effect_kinds())
}

#' Helper: Sampling rate, channels and length of a sound file
#'
#' @param path Character; path of a sound file (.wav).
#'
#' @return List with \code{rate} (Hz), \code{samples} (per channel) and
#'   \code{channels}. An error when the file holds no sound.
#'
#' @export
#'
#' @examples
#' \dontrun{
#' act::helper_audio_voice_probe("talk.wav")
#' }
#'
helper_audio_voice_probe <- function(path) .audio_voice_probe(path)

#' Helper: The path of Rubber Band
#'
#' The program of the option \code{act.path.rubberband}; without the option the
#' one on the search path or in the Homebrew folders.
#'
#' @return Character; \code{""} when there is none.
#'
#' @seealso \link{helper_audio_voice_tools}
#'
#' @export
#'
#' @examples
#' act::helper_audio_voice_rubberband_path()
#'
helper_audio_voice_rubberband_path <- function() .audio_voice_rubberband_path()

#' Helper: Apply voice steps without checking them
#'
#' Applies the steps one after the other, like \link{helper_audio_voice_apply},
#' but the values may lie outside what a voice disguise may use: meant for
#' computing a disguise back (to hear or to measure how much of it can be
#' undone). Nothing is checked. A sound made this way is only played or
#' measured, it must never be exported or passed on. Wandering curves are
#' always drawn with the same seed.
#'
#' @param input Character; path of a .wav (16 bit).
#' @param output Character; path of the .wav to write. An existing file is not
#'   replaced.
#' @param steps List of steps as in \link{helper_audio_voice_check}.
#' @param work Character; existing folder for the files in between. They stay
#'   there, the caller deletes the folder.
#'
#' @return The path of the output, invisibly.
#'
#' @export
#'
#' @examples
#' \dontrun{
#' work <- tempfile()
#' dir.create(work)
#' act::helper_audio_voice_apply_unchecked("talk_disguised.wav", "talk_back.wav",
#'   steps = list(list(kind = "mcadams", alpha = 1.25)), work = work)
#' unlink(work, recursive = TRUE)
#' }
#'
helper_audio_voice_apply_unchecked <- function(input, output, steps, work) {
	info <- .audio_voice_probe(input)
	current <- input
	for (i in seq_along(steps)) {
		target <- file.path(work, sprintf("back%d.wav", i))
		.audio_voice_step(steps[[i]], current, target, info, 1, work)
		current <- target
	}
	if (!file.copy(current, output)) cli::cli_abort("The sound could not be written to {.file {output}}.")
	invisible(output)
}
