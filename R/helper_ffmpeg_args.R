#' Helper: Build the FFmpeg arguments for an image output
#'
#' Builds the argument vector (without the program name) for one FFmpeg call
#' that writes a single image (.jpg or .png). All image outputs of act and mica
#' are built here, so the rules for reading video sources apply in one place:
#' \itemize{
#'   \item The seek is done in two stages: a fast seek to one second before
#'   the target in front of the input, then an exact seek of the rest after
#'   it (\code{-ss t-1 -i ... -ss 1}). A single seek in front of the input
#'   (\code{-ss t -i}) can miss the frames that are displayed just before a
#'   keyframe but decoded after it (B-frames): it then delivers the keyframe
#'   instead.
#'   With a filter, the rest is cut by a \code{trim} at the start of the
#'   filter chain instead, so the filter only processes the target frame.
#'   \item The seek target is the time as players that honor the edit list
#'   of the file show it (ELAN with AVFoundation, browsers): the edit list
#'   offset of the video track is added, and the frame that is on screen at
#'   that moment is taken (not the next one). With the option
#'   \code{act.media.timeline = "raw"} (ELAN with VLC) the offset is not
#'   added. Camera files with B-frames
#'   carry an offset of their reorder delay (e.g. 2 frames), cuts made with
#'   stream copy may carry any offset.
#'   \item Video inputs (.mp4, .mov, .m4a, .m4v) get \code{-ignore_editlist 1
#'   -avoid_negative_ts make_zero} in front of \code{-i}. Without these flags a
#'   file with an edit list delivers a black frame. Image inputs never get them
#'   (the image demuxer rejects the option).
#'   \item .jpg outputs are written with \code{-q:v} derived from
#'   \code{imageQuality}.
#' }
#'
#' @param output Character; path of the image to write. The extension decides
#'   the format: \code{jpg}/\code{jpeg} or \code{png}.
#' @param input Character; path of the source file (video or image). Its
#'   extension decides whether the edit list flags are set, so the real path
#'   must be given (also when the call is written into a cut list).
#' @param startsec Numeric or \code{NULL}; seek position in seconds, on the
#'   timeline of the file as players show it.
#' @param duration Numeric or \code{NULL}; length of the input window in
#'   seconds (\code{-t} before \code{-i}).
#' @param inputsExtra Character vector or \code{NULL}; further inputs (e.g. a
#'   palette image) appended after the main input.
#' @param videoFilter Character or \code{NULL}; a simple filter chain
#'   (\code{-vf}).
#' @param filterComplex Character or \code{NULL}; a filter graph
#'   (\code{-filter_complex}). Cannot be combined with \code{videoFilter}.
#' @param filterMap Character or \code{NULL}; output label of the filter graph
#'   that is written (\code{-map}).
#' @param imageQuality Numeric; .jpg quality from 1 (worst) to 100 (best).
#'   Default is the option \code{act.ffmpeg.image.quality}.
#' @param maxHeight Integer or \code{NULL}; scale the image down to this height
#'   (never up). Only together with \code{videoFilter} or without a filter.
#' @param videoOffset Numeric or \code{NULL}; edit list offset of the video
#'   track in seconds, e.g. column \code{video.editlist.offset} of
#'   \link{media_metadata_read}. \code{NULL} reads it from the file.
#' @param videoFps Numeric or \code{NULL}; frame rate of the video, e.g.
#'   column \code{video.fps}. \code{NULL} reads it from the file.
#' @param videoStart Numeric or \code{NULL}; start time of the file in seconds
#'   with the edit list ignored, e.g. column \code{video.start.time}. A file
#'   without a sound track starts at the delay of its first frame, and FFmpeg
#'   counts the seek from there. \code{NULL} reads it from the file when the
#'   offset or the frame rate is read as well, else 0 is taken.
#'
#' @return Character vector of FFmpeg arguments.
#'
#' @seealso \link{helper_ffmpeg_run}, \link{helper_ffmpeg_path}
#'
#' @export
#'
#' @examples
#' act::helper_ffmpeg_args(output = "still.jpg", input = "video.mp4", startsec = 12.5)
#'
helper_ffmpeg_args <- function(output,
                               input         = NULL,
                               startsec      = NULL,
                               duration      = NULL,
                               inputsExtra   = NULL,
                               videoFilter   = NULL,
                               filterComplex = NULL,
                               filterMap     = NULL,
                               imageQuality  = getOption("act.ffmpeg.image.quality", 100),
                               maxHeight     = NULL,
                               videoOffset   = NULL,
                               videoFps      = NULL,
                               videoStart    = NULL) {
	if (missing(output) || length(output) != 1 || is.na(output) || !nzchar(output)) {
		cli::cli_abort("Parameter {.arg output} is missing.")
	}
	if (!is.null(videoFilter) && !is.null(filterComplex)) {
		cli::cli_abort("Use either {.arg videoFilter} or {.arg filterComplex}, not both.")
	}
	if (!is.null(maxHeight) && !is.null(filterComplex)) {
		cli::cli_abort("{.arg maxHeight} cannot be combined with {.arg filterComplex}.")
	}
	out_ext <- tolower(tools::file_ext(output))
	if (!out_ext %in% c("jpg", "jpeg", "png")) {
		cli::cli_abort("Output format {.val {out_ext}} is not supported (.jpg, .jpeg, .png).")
	}

	args <- c("-hide_banner", "-loglevel", "error")
	seek_out <- NULL
	if (!is.null(input)) {
		if (!is.null(startsec)) {
			target   <- max(0, as.numeric(startsec))
			window   <- if (is.null(duration)) NULL else as.numeric(duration)
			if (length(helper_ffmpeg_input_flags(input))) {
				timing <- helper_media_video_timing_read(input, videoOffset, videoFps, videoStart)
				target <- target + timing$seek
				if (is.finite(timing$frame_dur)) target <- target - timing$frame_dur * 0.99
				target <- max(0, target)
				if (!is.null(window) && is.finite(timing$frame_dur) && timing$frame_dur > window)
					window <- timing$frame_dur * 1.5
			}
			pre_sec  <- max(0, target - 1)
			seek_out <- target - pre_sec
			args <- c(args, "-ss", .ffmpeg_seconds(pre_sec))
			if (!is.null(window)) args <- c(args, "-t", .ffmpeg_seconds(seek_out + window))
		} else if (!is.null(duration)) {
			args <- c(args, "-t", .ffmpeg_seconds(as.numeric(duration)))
		}
		args <- c(args, helper_ffmpeg_input_flags(input), "-i", input)
	}
	for (extra in inputsExtra) {
		args <- c(args, helper_ffmpeg_input_flags(extra), "-i", extra)
	}

	trim_vf  <- if (!is.null(seek_out)) sprintf("trim=start=%s", .ffmpeg_seconds(seek_out)) else NULL
	scale_vf <- .ffmpeg_scale_filter(maxHeight)
	vf <- c(scale_vf, videoFilter)
	vf <- vf[!is.na(vf) & nzchar(vf)]
	if (length(vf) > 0) {
		args <- c(args, "-vf", paste(c(trim_vf, vf), collapse = ","))
	} else if (!is.null(filterComplex)) {
		fc <- if (is.null(trim_vf)) filterComplex
			else gsub("[0:v]", paste0("[0:v]", trim_vf, ","), filterComplex, fixed = TRUE)
		args <- c(args, "-filter_complex", fc)
		if (!is.null(filterMap)) args <- c(args, "-map", filterMap)
	} else if (!is.null(seek_out)) {
		args <- c(args, "-ss", .ffmpeg_seconds(seek_out))
	}
	args <- c(args, "-frames:v", "1")
	if (out_ext %in% c("jpg", "jpeg")) {
		args <- c(args, "-q:v", as.character(.ffmpeg_quality_qv(imageQuality)))
	}
	c(args, "-update", "1", "-y", output)
}


#' Helper: Build the FFmpeg arguments for a video clip
#'
#' Builds the argument vector (without the program name) for one FFmpeg call
#' that writes a video clip (.mp4). The rules of \link{helper_ffmpeg_args}
#' apply to the picture: exact two-stage seek, edit list flags for video
#' inputs, and the picture of a clip starts with the frame that players
#' honoring the edit list (ELAN with AVFoundation) show at \code{startsec}.
#' The sound is read from a second input of the same file (or
#' \code{audioInput}) with its own seek: its edit list is honored, so the
#' encoder delay at the start of AAC tracks is skipped like ELAN does, and
#' picture and sound are in sync as in ELAN.
#' An AAC encoder shifts its output by 1024 samples, which no player
#' compensates in a file without edit list; the first 1024 samples are
#' therefore cut at the very end of the sound chain, so the clip plays at the
#' right time. Filters (e.g. an anonymization in a graph) still see the time
#' of the clip, so their ranges stay exact. The sound keeps the sample rate of the source (a
#' loudness filter would otherwise raise it and shift that delay). In a filter graph the sound of
#' the source is therefore addressed as \code{[0:a]} as usual - it is
#' rewritten to the sound input.
#'
#' Sound encoded with the AAC encoder of FFmpeg gets noise of one step of 16
#' bit samples as the last filter (the same in every run): without it the
#' encoder does not end on some short sounds in digital silence.
#'
#' With the option \code{act.ffmpeg.video.exact_timing} (default
#' \code{TRUE}) an encoded clip with sound is written with
#' \code{-avoid_negative_ts disabled}: the AAC encoder starts the sound at a
#' negative time, and without this flag the muxer shifts the picture from the
#' second frame on by that amount (about 21 ms) behind the sound. Set the option
#' to \code{FALSE} if PowerPoint has problems with such clips, e.g. when
#' cropping the picture.
#'
#' Every clip is written as H.264 with \code{yuv420p} (PowerPoint plays
#' nothing else), with \code{-use_editlist 0 -movflags +faststart}, without
#' B-frames (\code{-bf 0}): with B-frames the picture of a file without edit
#' list starts two frames after the sound. The frame rate is set explicitly
#' (\code{-r}): after the trim the encoder would otherwise assume the time
#' base as frame rate and, with a bit rate, write gray frames at the start.
#'
#' @param output Character; path of the clip (.mp4, .mov or .m4v).
#' @param input Character; path of the source video.
#' @param startsec Numeric; start in seconds on the timeline of the file as
#'   players show it.
#' @param duration Numeric; length in seconds.
#' @param inputsExtra List or \code{NULL}; further inputs after the video,
#'   each a path or a complete argument vector (e.g.
#'   \code{c("-f", "lavfi", "-t", "3", "-i", "sine")}). Their indices in a
#'   filter graph follow the video (1, 2, ...); the sound input comes last.
#' @param videoFilter Character or \code{NULL}; a simple video filter chain.
#' @param filterComplex Character or \code{NULL}; a filter graph using
#'   \code{[0:v]} and \code{[0:a]}.
#' @param videoMap Character or \code{NULL}; output label of the picture in
#'   \code{filterComplex}.
#' @param audioMap Character or \code{NULL}; output label of the sound in
#'   \code{filterComplex}. \code{NULL} takes the sound of the source.
#' @param audioFilter Character or \code{NULL}; filter chain for the sound
#'   of the source (\code{-af}), when \code{audioMap} is \code{NULL}.
#' @param maxHeight,maxWidth Integer or \code{NULL}; scale the picture down
#'   to fit into this height and/or width (never up). Defaults are the
#'   options \code{act.ffmpeg.video.max_height} and
#'   \code{act.ffmpeg.video.max_width}.
#' @param videoBitrate Character; video bit rate, used when \code{videoCrf}
#'   is \code{NULL}: a number with \code{M} (Mbit/s) or \code{k} (kbit/s),
#'   e.g. \code{"4M"}, \code{"8M"}, \code{"12M"}, \code{"16M"}. The same value
#'   applies to the software and the hardware encoder. Default is the option
#'   \code{act.ffmpeg.video.bitrate}.
#' @param videoCrf Numeric or \code{NULL}; constant rate factor (e.g. 18 or
#'   23, lower is better) instead of a bit rate. Only the software encoder
#'   (libx264) knows it: with a value set the clip is always encoded in
#'   software. Default is the option \code{act.ffmpeg.video.crf}.
#' @param keyframeInterval Integer; distance of keyframes in frames. Default
#'   is the option \code{act.ffmpeg.video.keyframe_interval}.
#' @param audioCodecArgs Character vector; codec arguments of the sound.
#' @param metadataArgs Character vector or \code{NULL}; further output
#'   arguments, e.g. from \link{helper_metadata_ffmpeg_argv}.
#' @param videoOffset,videoFps,videoStart See \link{helper_ffmpeg_args}.
#' @param audioInput Character or \code{NULL}; file the sound is taken from.
#'   \code{NULL} takes it from \code{input}.
#' @param videoCodecCopy Logical; copy the video stream instead of encoding it.
#'   Fast, but a copy can only start at a keyframe: the clip starts at the
#'   keyframe at or before \code{startsec} (see \link{helper_ffmpeg_keyframe};
#'   cameras often set one every few seconds) and \code{duration} is extended
#'   by that lead, so the clip still ends at \code{startsec + duration}. The
#'   sound starts at the same keyframe, picture and sound stay in sync, and
#'   the picture starts at 0 without an edit list. No filter and no scaling
#'   are possible.
#' @param withAudio Logical; \code{FALSE} writes the picture only. A source
#'   without sound track is written without sound as well (a filter graph with
#'   a sound part is then refused).
#' @param videoHardware Logical; encode with the video encoder of the Mac
#'   (\code{h264_videotoolbox}, several times faster) instead of libx264.
#'   Without a Mac or with an ffmpeg that lacks this encoder a warning is
#'   shown once and libx264 is used. Windows cut lists always get libx264
#'   (\link{helper_cutlist_lines}). Default is the option
#'   \code{act.ffmpeg.video.hardware}.
#' @param videoCodecCopyFail Character; what happens when
#'   \code{videoCodecCopy} is \code{TRUE} and no keyframe could be found
#'   (ffprobe missing or failed, source not readable or not an .mp4/.mov file):
#'   \code{"abort"} stops with an error, \code{"encode"} encodes the clip as
#'   with \code{videoCodecCopy = FALSE} and shows a warning. Default is the
#'   option \code{act.ffmpeg.video.codec.copy.fail}.
#' @param audioStartsec Numeric or \code{NULL}; where the sound starts in
#'   \code{audioInput}, in seconds. \code{NULL} takes \code{startsec}. A file
#'   holding only the sound of the clip is read from 0. Not with
#'   \code{videoCodecCopy}.
#' @param humInput Character or \code{NULL}; a sound file that a filter graph
#'   reads as \code{[hum:a]}, starting with the clip (see the mode \code{"hum"} of
#'   \link{helper_audio_filter_parts}).
#'
#' @return Character vector of FFmpeg arguments.
#'
#' @seealso \link{helper_ffmpeg_args}, \link{helper_ffmpeg_run}
#'
#' @export
#'
#' @examples
#' act::helper_ffmpeg_args_clip(output = "cut.mp4", input = "video.mp4",
#'                              startsec = 12.5, duration = 4)
#'
helper_ffmpeg_args_clip <- function(output,
                                    input,
                                    startsec,
                                    duration,
                                    inputsExtra      = NULL,
                                    videoFilter      = NULL,
                                    filterComplex    = NULL,
                                    videoMap         = NULL,
                                    audioMap         = NULL,
                                    audioFilter      = NULL,
                                    maxHeight        = getOption("act.ffmpeg.video.max_height"),
                                    maxWidth         = getOption("act.ffmpeg.video.max_width"),
                                    videoBitrate     = getOption("act.ffmpeg.video.bitrate", "8M"),
                                    videoCrf         = getOption("act.ffmpeg.video.crf"),
                                    keyframeInterval = getOption("act.ffmpeg.video.keyframe_interval", 25),
                                    audioCodecArgs   = c("-c:a", "aac", "-b:a", getOption("act.ffmpeg.audio.bitrate", "192k")),
                                    metadataArgs     = NULL,
                                    videoOffset      = NULL,
                                    videoFps         = NULL,
                                    videoStart       = NULL,
                                    audioInput       = NULL,
                                    videoCodecCopy   = FALSE,
                                    withAudio        = TRUE,
                                    videoHardware    = getOption("act.ffmpeg.video.hardware", TRUE),
                                    videoCodecCopyFail = getOption("act.ffmpeg.video.codec.copy.fail", "abort"),
                                    audioStartsec    = NULL,
                                    humInput         = NULL) {
	if (missing(output) || length(output) != 1 || is.na(output) || !nzchar(output)) {
		cli::cli_abort("Parameter {.arg output} is missing.")
	}
	if (!tolower(tools::file_ext(output)) %in% c("mp4", "mov", "m4v")) {
		cli::cli_abort("Output format {.val {tools::file_ext(output)}} is not supported (.mp4, .mov, .m4v).")
	}
	if (!is.null(videoFilter) && !is.null(filterComplex)) {
		cli::cli_abort("Use either {.arg videoFilter} or {.arg filterComplex}, not both.")
	}
	if (isTRUE(videoCodecCopy) && (!is.null(videoFilter) || !is.null(filterComplex))) {
		cli::cli_abort("{.arg videoCodecCopy} cannot be combined with a filter.")
	}
	if (isTRUE(videoCodecCopy) && !is.null(audioStartsec)) {
		cli::cli_abort("{.arg audioStartsec} cannot be combined with {.arg videoCodecCopy}.")
	}
	.ffmpeg_hum_check(filterComplex, humInput)
	if (length(videoCodecCopyFail) != 1 || !videoCodecCopyFail %in% c("abort", "encode")) {
		cli::cli_abort("Parameter {.arg videoCodecCopyFail} must be {.val abort} or {.val encode}.")
	}
	startsec <- max(0, as.numeric(startsec))
	duration <- as.numeric(duration)
	timing   <- helper_media_video_timing_read(input, videoOffset, videoFps, videoStart)
	raw_line <- identical(getOption("act.media.timeline", "editlist"), "raw")
	if (isTRUE(videoCodecCopy)) {
		key <- helper_ffmpeg_keyframe(input, startsec, videoOffset = timing$offset)
		# without a keyframe the picture would start at the keyframe ffmpeg
		# picks itself and the sound at startsec - seconds apart
		if (!isTRUE(attr(key, "found"))) {
			input_name <- basename(input)
			if (identical(videoCodecCopyFail, "abort")) {
				cli::cli_abort(c("No keyframe found for {.file {input_name}} - the video cannot be copied.",
					"i" = "Use {.code videoCodecCopy = FALSE} or {.code videoCodecCopyFail = \"encode\"}."))
			}
			cli::cli_warn("No keyframe found for {.file {input_name}} - the video is encoded instead of copied.")
			videoCodecCopy <- FALSE
		} else {
			key <- as.numeric(key)
			duration <- duration + (startsec - key)
			startsec <- key
		}
	}

	args <- c("-hide_banner", "-loglevel", "error")

	if (isTRUE(videoCodecCopy)) {
		args <- c(args, "-ss", .ffmpeg_seconds(max(0, startsec + timing$seek)), "-t", .ffmpeg_seconds(duration),
		          helper_ffmpeg_input_flags(input), "-i", input)
		seek_out <- NULL
	} else {
		target <- startsec + timing$seek
		if (is.finite(timing$frame_dur)) target <- target - timing$frame_dur * 0.99
		target   <- max(0, target)
		pre_sec  <- max(0, target - 1)
		seek_out <- target - pre_sec
		args <- c(args, "-ss", .ffmpeg_seconds(pre_sec), "-t", .ffmpeg_seconds(seek_out + duration),
		          helper_ffmpeg_input_flags(input), "-i", input)
	}
	for (extra in inputsExtra) {
		args <- c(args, if (length(extra) == 1) c(helper_ffmpeg_input_flags(extra), "-i", extra) else extra)
	}
	audio_idx <- 1L + length(inputsExtra)
	audio_src <- audioInput %||% input
	if (isTRUE(withAudio) && identical(helper_media_audio_track_exists(audio_src), FALSE)) {
		if (!is.null(filterComplex) && (!is.null(audioMap) || stringr::str_detect(filterComplex, stringr::fixed("[0:a]")))) {
			cli::cli_abort(c("{.file {basename(audio_src)}} has no sound track.",
				"i" = "Build {.arg filterComplex} without the sound part and set {.arg audioMap} to {.code NULL}."))
		}
		withAudio   <- FALSE
		audioFilter <- NULL
	}
	audio_aac  <- isTRUE(withAudio) && any(audioCodecArgs == "aac")
	audio_rate <- if (audio_aac) .ffmpeg_audio_rate(audio_src) else NA_real_
	audio_lead <- if (audio_aac) 1024 / (if (is.finite(audio_rate)) audio_rate else 48000) else 0
	if (isTRUE(withAudio)) {
		args <- c(args, "-ss", .ffmpeg_seconds(audioStartsec %||% startsec), "-t", .ffmpeg_seconds(duration + audio_lead),
		          if (raw_line) helper_ffmpeg_input_flags(audio_src), "-i", audio_src)
		if (!is.null(humInput)) args <- c(args, "-i", humInput)
	}
	lead_af <- if (audio_lead > 0)
		sprintf("atrim=start=%s,asetpts=PTS-STARTPTS", .ffmpeg_seconds(audio_lead)) else NULL
	dither_af <- if (audio_aac) .ffmpeg_audio_dither() else NULL

	trim_vf  <- if (!is.null(seek_out))
		sprintf("trim=start=%s,setpts=PTS-STARTPTS", .ffmpeg_seconds(seek_out)) else NULL
	scale_vf <- .ffmpeg_scale_filter(maxHeight, maxWidth)
	audio_label <- sprintf("[%d:a]", audio_idx)

	af <- c(audioFilter, lead_af, dither_af)
	af <- if (length(af)) paste(af, collapse = ",") else NULL
	if (isTRUE(videoCodecCopy)) {
		args <- c(args, "-map", "0:v:0", if (isTRUE(withAudio)) c("-map", paste0(audio_idx, ":a?")) else "-an", "-c:v", "copy")
		if (isTRUE(withAudio) && !is.null(af)) args <- c(args, "-af", af)
	} else {
		if (!is.null(filterComplex)) {
			fc <- gsub("[0:v]", paste0("[0:v]", trim_vf, ","), filterComplex, fixed = TRUE)
			fc <- gsub("[0:a]", audio_label, fc, fixed = TRUE)
			fc <- gsub("[hum:a]", sprintf("[%d:a]", audio_idx + 1L), fc, fixed = TRUE)
			vmap <- videoMap %||% "[out]"
			if (!is.null(scale_vf)) {
				fc <- paste0(fc, ";", vmap, scale_vf, "[vmax]")
				vmap <- "[vmax]"
			}
			amap <- audioMap
			if (!is.null(amap) && !is.null(lead_af)) {
				fc <- paste0(fc, ";", amap, paste(c(lead_af, dither_af), collapse = ","), "[alead]")
				amap <- "[alead]"
			}
			args <- c(args, "-filter_complex", fc, "-map", vmap)
		} else {
			vf <- c(trim_vf, scale_vf, videoFilter)
			vf <- vf[!is.na(vf) & nzchar(vf)]
			args <- c(args, "-vf", paste(vf, collapse = ","), "-map", "0:v:0")
			amap <- audioMap
		}
		if (!isTRUE(withAudio)) {
			args <- c(args, "-an")
		} else if (!is.null(amap)) {
			args <- c(args, "-map", amap)
			# a map without a filter graph; with a graph the dither is part of the graph
			if (is.null(filterComplex) && !is.null(dither_af)) args <- c(args, "-af", dither_af)
		} else {
			args <- c(args, "-map", paste0(audio_idx, ":a?"))
			if (!is.null(af)) args <- c(args, "-af", af)
		}
		quality <- if (!is.null(videoCrf)) c("-crf", as.character(videoCrf)) else c("-b:v", as.character(videoBitrate))
		encoder <- .ffmpeg_video_encoder(videoHardware, videoCrf)
		args <- c(args, "-c:v", encoder, if (encoder == "h264_videotoolbox") c("-allow_sw", "1"),
		          quality, "-pix_fmt", "yuv420p", "-bf", "0",
		          "-g", as.character(as.integer(keyframeInterval)),
		          if (is.finite(timing$frame_dur)) c("-r", sprintf("%.6g", 1 / timing$frame_dur)))
	}
	c(args, if (isTRUE(withAudio)) audioCodecArgs, if (is.finite(audio_rate)) c("-ar", as.character(audio_rate)),
	  "-t", .ffmpeg_seconds(duration), metadataArgs,
	  if (isTRUE(withAudio) && !isTRUE(videoCodecCopy) && isTRUE(getOption("act.ffmpeg.video.exact_timing", TRUE)))
		  c("-avoid_negative_ts", "disabled"),
	  "-use_editlist", "0",
	  "-movflags", if (isTRUE(videoCodecCopy)) "+faststart+negative_cts_offsets" else "+faststart",
	  "-y", output)
}


#' Helper: Build the FFmpeg arguments for a sound file
#'
#' Builds the argument vector (without the program name) for one FFmpeg call
#' that writes a sound file (.wav, .mp3 or .m4a) from a sound or video source.
#' The sound of an .mp4/.mov source is read with its edit list honored, as ELAN
#' plays it (with \code{act.media.timeline = "raw"} it is ignored, as VLC
#' does). Without filter, a .wav/.aif from a source of the same format and an
#' .mp3 from an .mp3 are copied as they are; otherwise a .wav/.aif is written with
#' the bit depth and sample rate of the source, .mp3 and .m4a are encoded with
#' \code{act.ffmpeg.audio.bitrate}. A source without sound track is refused
#' with an error. An .m4a gets noise of one step of 16 bit samples as the last
#' filter, see \link{helper_ffmpeg_args_clip}.
#'
#' @param output Character; path of the sound file (.wav, .aif, .aiff, .mp3 or .m4a).
#' @param input Character; path of the source.
#' @param startsec Numeric; start in seconds.
#' @param duration Numeric; length in seconds.
#' @param audioFilter Character or \code{NULL}; a simple filter chain
#'   (\code{-af}), e.g. \code{af} of \link{helper_audio_filter_parts}.
#' @param filterComplex Character or \code{NULL}; a filter graph reading
#'   \code{[0:a]} and writing \code{audioMap}, e.g. \code{graph} of
#'   \link{helper_audio_filter_parts}.
#' @param audioMap Character; output label of \code{filterComplex}.
#' @param audioBitrate Character; bit rate of .mp3 and .m4a. Default is the
#'   option \code{act.ffmpeg.audio.bitrate}.
#' @param metadataArgs Character vector or \code{NULL}; further output
#'   arguments.
#' @param humInput Character or \code{NULL}; a sound file that
#'   \code{filterComplex} reads as \code{[hum:a]}, starting with the output.
#'
#' @return Character vector of FFmpeg arguments.
#'
#' @seealso \link{helper_audio_filter_parts}, \link{helper_ffmpeg_args_clip},
#'   \link{helper_ffmpeg_run}
#'
#' @export
#'
#' @examples
#' act::helper_ffmpeg_args_audio(output = "cut.wav", input = "sound.wav",
#'                               startsec = 12.5, duration = 4)
#'
helper_ffmpeg_args_audio <- function(output,
                                     input,
                                     startsec,
                                     duration,
                                     audioFilter   = NULL,
                                     filterComplex = NULL,
                                     audioMap      = "[aout]",
                                     audioBitrate  = getOption("act.ffmpeg.audio.bitrate", "192k"),
                                     metadataArgs  = NULL,
                                     humInput      = NULL) {
	if (missing(output) || length(output) != 1 || is.na(output) || !nzchar(output)) {
		cli::cli_abort("Parameter {.arg output} is missing.")
	}
	out_ext <- tolower(tools::file_ext(output))
	if (!out_ext %in% c("wav", "aif", "aiff", "mp3", "m4a")) {
		cli::cli_abort("Output format {.val {out_ext}} is not supported (.wav, .aif, .aiff, .mp3, .m4a).")
	}
	if (!is.null(audioFilter) && !is.null(filterComplex)) {
		cli::cli_abort("Use either {.arg audioFilter} or {.arg filterComplex}, not both.")
	}
	if (identical(helper_media_audio_track_exists(input), FALSE)) {
		cli::cli_abort("{.file {basename(input)}} has no sound track.")
	}
	.ffmpeg_hum_check(filterComplex, humInput)
	if (!is.null(filterComplex)) filterComplex <- gsub("[hum:a]", "[1:a]", filterComplex, fixed = TRUE)
	raw_line <- identical(getOption("act.media.timeline", "editlist"), "raw")
	rate     <- .ffmpeg_audio_rate(input)
	filtered <- !is.null(audioFilter) || !is.null(filterComplex)

	args <- c("-hide_banner", "-loglevel", "error",
	          "-ss", .ffmpeg_seconds(max(0, as.numeric(startsec))), "-t", .ffmpeg_seconds(as.numeric(duration)),
	          if (raw_line) helper_ffmpeg_input_flags(input), "-i", input, if (!is.null(humInput)) c("-i", humInput), "-vn")
	dither_af <- if (out_ext == "m4a") .ffmpeg_audio_dither() else NULL
	if (!is.null(filterComplex)) {
		if (!is.null(dither_af)) {
			filterComplex <- paste0(filterComplex, ";", audioMap, dither_af, "[adither]")
			audioMap <- "[adither]"
		}
		args <- c(args, "-filter_complex", filterComplex, "-map", audioMap)
	} else {
		args <- c(args, "-map", "0:a:0")
		af <- c(audioFilter, dither_af)
		if (length(af)) args <- c(args, "-af", paste(af, collapse = ","))
	}
	in_ext <- tolower(tools::file_ext(input))
	same_family <- (out_ext %in% c("wav", "aif", "aiff") && .ffmpeg_audio_is_pcm(input) &&
	                  (identical(in_ext, out_ext) || (out_ext == "wav" && in_ext == "wav"))) ||
	               (out_ext == "mp3" && in_ext == "mp3")
	codec <- if (!filtered && same_family) c("-c:a", "copy") else switch(out_ext,
		wav  = c("-c:a", .ffmpeg_pcm_codec(input)),
		aif  = c("-c:a", sub("le$", "be", .ffmpeg_pcm_codec(input))),
		aiff = c("-c:a", sub("le$", "be", .ffmpeg_pcm_codec(input))),
		mp3  = c("-c:a", "libmp3lame", "-b:a", as.character(audioBitrate)),
		m4a  = c("-c:a", "aac", "-b:a", as.character(audioBitrate), "-movflags", "+faststart"))
	c(args, codec, if (filtered && is.finite(rate)) c("-ar", as.character(rate)),
	  "-t", .ffmpeg_seconds(as.numeric(duration)), metadataArgs, "-y", output)
}


#' Helper: Run FFmpeg and check the written file
#'
#' Runs FFmpeg with an argument vector (as built by \link{helper_ffmpeg_args})
#' and checks the result at the file: FFmpeg ends with status 0 even when it
#' wrote nothing (e.g. a seek behind the end of the file). A file of the same
#' name is removed first, so an old file never counts as a new result.
#'
#' @param args Character vector; FFmpeg arguments without the program name.
#' @param output Character; path of the file the call is expected to write.
#' @param what Character; short description used in the failure message.
#' @param quiet Logical; if \code{TRUE} no message is printed on failure.
#'
#' @return Logical; \code{TRUE} if the file was written and is not empty.
#'
#' @seealso \link{helper_ffmpeg_args}, \link{helper_ffmpeg_path}
#'
#' @export
#'
#' @examples
#' \dontrun{
#' a <- act::helper_ffmpeg_args(output = "still.jpg", input = "video.mp4", startsec = 12.5)
#' act::helper_ffmpeg_run(a, output = "still.jpg")
#' }
#'
helper_ffmpeg_run <- function(args, output, what = "ffmpeg", quiet = FALSE) {
	if (file.exists(output)) unlink(output)
	dir.create(dirname(output), recursive = TRUE, showWarnings = FALSE)
	res <- tryCatch(
		processx::run(helper_ffmpeg_path(), args = args, error_on_status = FALSE),
		error = function(e) list(status = -1L, stderr = conditionMessage(e))
	)
	ok <- identical(as.integer(res$status), 0L) && file.exists(output) &&
		isTRUE(file.size(output) > 0)
	if (ok) return(TRUE)
	if (file.exists(output)) unlink(output)
	if (!isTRUE(quiet)) {
		reason <- if (!identical(as.integer(res$status), 0L)) "ffmpeg exited with an error"
			else if (!file.exists(output)) "ffmpeg wrote no output file"
			else "ffmpeg wrote an empty output file"
		err <- stringr::str_trim(res$stderr %||% "")
		message(sprintf("%s failed - %s%s%s\n  ffmpeg %s%s", what, reason,
			.ffmpeg_seek_hint(args), .ffmpeg_filter_hint(args), paste(args, collapse = " "),
			if (nzchar(err)) paste0("\n  ", err) else ""))
	}
	FALSE
}

#' Find the keyframe a copied clip can start at
#'
#' A video stream can only be copied (\code{videoCodecCopy} in
#' \link{helper_ffmpeg_args_clip}) from a keyframe on. This function returns
#' the time of the last keyframe at or before \code{startsec}, on the same
#' timeline as \code{startsec} (the one players and ELAN show, see the option
#' \code{act.media.timeline}). Only a short stretch before the start is read.
#'
#' @param input Character; path of the source video.
#' @param startsec Numeric; time in seconds.
#' @param videoOffset Numeric or \code{NULL}; edit list offset of the video
#'   track, see \link{helper_ffmpeg_args}. \code{NULL} reads it from the file.
#'
#' @return Numeric; the keyframe time in seconds, or \code{startsec} when
#'   the file is not a video or no keyframe was found. The attribute
#'   \code{found} tells the two apart: \code{TRUE} for a keyframe read from
#'   the file, \code{FALSE} when the lookup failed (not an .mp4/.mov file, file
#'   missing, ffprobe missing, failed or timed out, no keyframe at or before
#'   \code{startsec}).
#'
#' @seealso \link{helper_ffmpeg_args_clip}
#'
#' @export
helper_ffmpeg_keyframe <- function(input, startsec, videoOffset = NULL) {
	startsec <- max(0, as.numeric(startsec))
	if (!length(helper_ffmpeg_input_flags(input)) || !file.exists(input)) return(structure(startsec, found = FALSE))
	offset <- helper_media_video_timing_read(input, videoOffset)$offset
	raw <- startsec + offset
	for (back in c(12, 60, 600)) {
		out <- tryCatch(.metadata_ffprobe_run(c("-v", "error", "-ignore_editlist", "1",
			"-select_streams", "v:0", "-skip_frame", "nokey",
			"-read_intervals", paste0(.ffmpeg_seconds(max(0, raw - back)), "%", .ffmpeg_seconds(raw + 0.5)),
			"-show_entries", "frame=pts_time", "-of", "csv=p=0", input))$out,
			error = function(e) character(0))
		kf_all <- suppressWarnings(as.numeric(stringr::str_remove(out, ",.*$")))
		kf_all <- kf_all[is.finite(kf_all)]
		kf <- kf_all[kf_all <= raw + 1e-6]
		if (length(kf)) return(structure(max(0, max(kf) - offset), found = TRUE))
		# the start lies before the first frame of the file (raw timeline, first
		# frames): a copy from there begins with the first keyframe anyway
		if (raw - back <= 0 && length(kf_all)) return(structure(startsec, found = TRUE))
		if (raw - back <= 0) break
	}
	structure(startsec, found = FALSE)
}



# ===== INTERNAL HELPERS =====

#' Helper: FFmpeg input flags of an .mp4/.mov source
#'
#' The demuxer flags that go directly before the \code{-i} of a source in an
#' .mp4/.mov container (.mp4, .m4a, .m4v, .mov) whose picture is read: \code{-ignore_editlist 1 -avoid_negative_ts make_zero}.
#' Other files (images, .wav, ...) get none - the image demuxer would abort on
#' them.
#'
#' @param filePath Character string; path of the source.
#'
#' @return Character vector of FFmpeg arguments (empty for other files).
#'
#' @export
#'
#' @examples
#' act::helper_ffmpeg_input_flags("video.mp4")
helper_ffmpeg_input_flags <- function(filePath) {
	if (length(filePath) == 1 && !is.na(filePath) &&
	    stringr::str_detect(filePath, stringr::regex("\\.(mp4|m4a|m4v|mov)$", ignore_case = TRUE))) {
		c("-ignore_editlist", "1", "-avoid_negative_ts", "make_zero")
	} else {
		character(0)
	}
}

# [hum:a] in a graph and the file for it come only together
.ffmpeg_hum_check <- function(filterComplex, humInput) {
	reads <- !is.null(filterComplex) && grepl("[hum:a]", filterComplex, fixed = TRUE)
	if (reads && is.null(humInput)) cli::cli_abort("The filter graph reads {.val [hum:a]}: give {.arg humInput}.")
	if (!reads && !is.null(humInput)) cli::cli_abort("{.arg humInput} needs a filter graph that reads {.val [hum:a]}.")
	invisible(NULL)
}

.ffmpeg_quality_qv <- function(quality) {
	q <- suppressWarnings(as.numeric(quality)[1])
	if (is.na(q)) q <- 100
	q <- min(100, max(1, q))
	as.integer(round(2 + (100 - q) * 29 / 99))
}

.ffmpeg_seconds <- function(x) {
	s <- formatC(x, format = "f", digits = 6)
	s <- sub("0+$", "", s)
	sub("\\.$", "", s)
}

# Noise of one step of the 16 bit samples, the last step before the AAC encoder of
# ffmpeg: without it the encoder (9.1) runs for ever on some short sounds in digital
# silence. The same noise in every run; no parentheses, so script lines stay simple
.ffmpeg_audio_dither <- function() "aformat=sample_fmts=fltp,aresample=osf=s16:dither_method=triangular"

.ffmpeg_scale_filter <- function(maxHeight, maxWidth = NULL) {
	h <- if (is.null(maxHeight)) NA_integer_ else suppressWarnings(as.integer(maxHeight)[1])
	w <- if (is.null(maxWidth))  NA_integer_ else suppressWarnings(as.integer(maxWidth)[1])
	h_ok <- length(h) == 1 && !is.na(h) && h > 0
	w_ok <- length(w) == 1 && !is.na(w) && w > 0
	if (h_ok && w_ok) {
		return(sprintf("scale=w=min(iw\\,%d):h=min(ih\\,%d):force_original_aspect_ratio=decrease:force_divisible_by=2", w, h))
	}
	if (h_ok) return(sprintf("scale=-2:min(ih\\,%d)", h))
	if (w_ok) return(sprintf("scale=min(iw\\,%d):-2", w))
	NULL
}

.ffmpeg_filter_hint <- function(args) {
	tryCatch({
		missing <- attr(helper_ffmpeg_check("ffmpeg"), "filters_missing")
		used <- missing[vapply(missing, function(f) any(stringr::str_detect(args, paste0("(^|[\\],;])", f, "="))), logical(1))]
		if (!length(used)) return("")
		sprintf("\n  this FFmpeg has no filter %s - on a Mac install 'ffmpeg-full' (see the README of act)",
			paste0("'", used, "'", collapse = ", "))
	}, error = function(e) "")
}

.ffmpeg_seek_hint <- function(args) {
	tryCatch({
		ii <- which(args == "-i")
		ss <- which(args == "-ss")
		if (!length(ii) || !length(ss) || ss[1] > ii[1]) return("")
		src <- args[[ii[1] + 1L]]
		sk  <- suppressWarnings(as.numeric(args[[ss[1] + 1L]]))
		if (!file.exists(src) || !is.finite(sk)) return("")
		out <- .metadata_ffprobe_run(c("-v", "error", "-show_entries", "format=duration",
			"-of", "csv=p=0", src))$out
		dur <- suppressWarnings(as.numeric(out[1]))
		if (!is.finite(dur)) return("")
		sprintf("\n  seek %.3fs in a file of %.3fs%s", sk, dur,
			if (sk > dur) " - BEHIND THE END (offset wrong?)" else "")
	}, error = function(e) "")
}

.ffmpeg_cmd_line <- function(args, os = c("mac", "win"),
                             executable = getOption("act.cutlist.ffmpeg", "ffmpeg"),
                             inputVariable = NULL) {
	os <- match.arg(os)
	if (os == "win") args <- .ffmpeg_args_software(args)
	# a script runs in a terminal: -loglevel error of the builder hides the progress line too, and a slow
	# clip looks like a hang (measured 14.12.2026, ffmpeg 9.1); the R run keeps it quiet
	at <- match("-loglevel", args)
	if (!is.na(at) && !"-stats" %in% args) args <- append(args, "-stats", after = at + 1L)
	if (is.null(executable) || !nzchar(executable)) executable <- "ffmpeg"
	q <- .cutlist_quote(args, os)
	if (!is.null(inputVariable))
		q[args == inputVariable] <- if (os == "mac") '"$PATH_INPUT"' else '"%PATH_INPUT%"'
	paste(c(.cutlist_quote(executable, os), q), collapse = " ")
}

.exif_cmd_line <- function(argv, os = c("mac", "win")) {
	os <- match.arg(os)
	if (length(argv) == 0) return(character(0))
	if (os == "mac") {
		paste(c("command -v exiftool >/dev/null 2>&1 && exiftool", .cutlist_quote(argv, "mac"), "|| :"), collapse = " ")
	} else {
		paste(c("where exiftool >nul 2>nul && exiftool", .cutlist_quote(argv, "win")), collapse = " ")
	}
}

.cutlist_win_path <- function(x) {
	ifelse(startsWith(x, "/"), gsub("/", "\\", x, fixed = TRUE), x)
}

.cutlist_quote <- function(x, os = c("mac", "win")) {
	os <- match.arg(os)
	x <- as.character(x)
	if (!length(x)) return(character(0))
	simple <- stringr::str_detect(x, "^[A-Za-z0-9_.:+=,@/-]+$")
	if (os == "mac") return(ifelse(simple, x, vapply(x, shQuote, character(1), type = "sh", USE.NAMES = FALSE)))
	a <- gsub("%", "%%", .cutlist_win_path(x), fixed = TRUE)
	ifelse(simple, a, paste0('"', gsub('"', '""', a, fixed = TRUE), '"'))
}

.FFMPEG_TIMING_CACHE <- new.env(parent = emptyenv())

#' Helper: Does a media file have a sound track?
#'
#' Asks ffprobe for the streams of a file (cached per file).
#'
#' @param filePath Character string; path of the media file.
#'
#' @return \code{TRUE} or \code{FALSE}; \code{NA} when the file does not
#'   exist or could not be read.
#'
#' @export
helper_media_audio_track_exists <- function(filePath) {
	if (is.null(filePath) || !length(filePath) || is.na(filePath[1]) || !file.exists(filePath[1])) return(NA)
	info <- file.info(filePath[1])
	key <- paste("streams", normalizePath(filePath[1], mustWork = FALSE), info$size, as.numeric(info$mtime), sep = "|")
	hit <- .FFMPEG_TIMING_CACHE[[key]]
	if (is.null(hit)) {
		hit <- tryCatch(.metadata_ffprobe_run(c("-v", "error", "-show_entries", "stream=codec_type",
			"-of", "csv=p=0", filePath[1]))$out, error = function(e) character(0))
		hit <- stringr::str_trim(stringr::str_remove(hit, ",.*$"))
		hit <- hit[nzchar(hit)]
		if (length(hit)) assign(key, hit, envir = .FFMPEG_TIMING_CACHE)
	}
	if (!length(hit)) return(NA)
	"audio" %in% hit
}

.ffmpeg_video_encoder <- function(hardware, crf = NULL) {
	if (!isTRUE(hardware) || !is.null(crf)) return("libx264")
	if (.ffmpeg_has_videotoolbox()) return("h264_videotoolbox")
	if (!isTRUE(.FFMPEG_TIMING_CACHE[["hardware_warned"]])) {
		assign("hardware_warned", TRUE, envir = .FFMPEG_TIMING_CACHE)
		check <- helper_ffmpeg_check("ffmpeg")
		if (!isTRUE(check) && identical(unname(Sys.info()[["sysname"]]), "Darwin")) {
			cli::cli_alert_warning("FFmpeg cannot run here ({.path {attr(check, 'path')}}: {attr(check, 'reason')}), so the Mac video encoder cannot be checked - clips are encoded with libx264.")
		} else {
			cli::cli_alert_warning("Option {.code act.ffmpeg.video.hardware} is TRUE, but the Mac video encoder (h264_videotoolbox) is not available here (no Mac or an ffmpeg without it) - clips are encoded with libx264.")
		}
	}
	"libx264"
}

.ffmpeg_has_videotoolbox <- function() {
	hit <- .FFMPEG_TIMING_CACHE[["videotoolbox"]]
	if (!is.null(hit)) return(hit)
	ok <- identical(unname(Sys.info()[["sysname"]]), "Darwin") && tryCatch({
		out <- suppressWarnings(system2(helper_ffmpeg_path(), c("-hide_banner", "-encoders"),
		                                stdout = TRUE, stderr = FALSE))
		any(grepl("h264_videotoolbox", out, fixed = TRUE))
	}, error = function(e) FALSE)
	assign("videotoolbox", ok, envir = .FFMPEG_TIMING_CACHE)
	ok
}

.ffmpeg_args_software <- function(args) {
	i <- which(args == "h264_videotoolbox")
	if (!length(i)) return(args)
	args[i] <- "libx264"
	j <- which(args == "-allow_sw")
	if (length(j)) args <- args[-c(j, j + 1L)]
	args
}

.ffmpeg_audio_stream <- function(path) {
	if (!file.exists(path)) return(list(codec = NA_character_, fmt = NA_character_, bits = NA_real_))
	key <- .ffmpeg_cache_key("astream", path)
	hit <- .FFMPEG_TIMING_CACHE[[key]]
	if (!is.null(hit)) return(hit)
	out <- tryCatch(.metadata_ffprobe_run(c("-v", "error", "-select_streams", "a:0",
		"-show_entries", "stream=codec_name,sample_fmt,bits_per_raw_sample,bits_per_sample",
		"-of", "default=noprint_wrappers=1", path))$out, error = function(e) character(0))
	val <- function(k) { v <- sub(paste0("^", k, "="), "", grep(paste0("^", k, "="), out, value = TRUE)[1]); if (is.na(v)) NA_character_ else v }
	bits <- suppressWarnings(as.numeric(val("bits_per_raw_sample")))
	if (!is.finite(bits)) bits <- suppressWarnings(as.numeric(val("bits_per_sample")))
	res <- list(codec = val("codec_name"), fmt = val("sample_fmt"), bits = bits)
	if (!is.na(res$codec)) assign(key, res, envir = .FFMPEG_TIMING_CACHE)
	res
}

.ffmpeg_audio_is_pcm <- function(path) {
	codec <- .ffmpeg_audio_stream(path)$codec
	!is.na(codec) && startsWith(codec, "pcm_")
}

.ffmpeg_pcm_codec <- function(path) {
	st <- .ffmpeg_audio_stream(path)
	if (!is.na(st$codec) && startsWith(st$codec, "pcm_")) {
		if (st$codec %in% c("pcm_s16le", "pcm_s24le", "pcm_s32le", "pcm_f32le", "pcm_f64le")) return(st$codec)
		if (is.finite(st$bits) && st$bits == 24) return("pcm_s24le")
		if (is.finite(st$bits) && st$bits == 32) return("pcm_s32le")
	}
	"pcm_s16le"
}

.ffmpeg_audio_rate <- function(path) {
	if (!file.exists(path)) return(NA_real_)
	key <- .ffmpeg_cache_key("rate", path)
	hit <- .FFMPEG_TIMING_CACHE[[key]]
	if (!is.null(hit)) return(hit)
	out <- tryCatch(.metadata_ffprobe_run(c("-v", "error", "-select_streams", "a:0",
		"-show_entries", "stream=sample_rate", "-of", "csv=p=0", path))$out, error = function(e) character(0))
	rate <- suppressWarnings(as.numeric(out[1]))
	res <- if (length(rate) == 1 && is.finite(rate) && rate > 0) rate else NA_real_
	if (is.finite(res)) assign(key, res, envir = .FFMPEG_TIMING_CACHE)
	res
}

.ffmpeg_cache_key <- function(prefix, path) {
	info <- file.info(path)
	paste(prefix, normalizePath(path, mustWork = FALSE), info$size, as.numeric(info$mtime), sep = "|")
}

#' Helper: Timing of a video file
#'
#' Reads the edit list offset of the video track, the frame duration and the
#' start time of a video file (cached per file). Values passed in are used
#' instead of reading the file. With the option
#' \code{act.media.timeline = "raw"} the offset is 0.
#'
#' The start time is the time of the first frame or sample of the file when
#' the edit list is ignored. FFmpeg counts a seek before the input from there:
#' a file whose only track is a video with B-frames starts at the delay of its
#' first frame (two frames), a file with a sound track at 0. \code{seek} is
#' the offset to add to a time of the recording for such a seek.
#'
#' @param filePath Character string; path of the video file.
#' @param videoOffset Numeric or \code{NULL}; known edit list offset in seconds.
#' @param videoFps Numeric or \code{NULL}; known frame rate.
#' @param videoStart Numeric or \code{NULL}; known start time of the file in
#'   seconds (edit list ignored). The file is read only when the offset or the
#'   frame rate is missing; with both given and no start time, 0 is taken.
#'
#' @return List with \code{offset} (seconds), \code{frame_dur} (seconds,
#'   \code{NA} when unknown), \code{start} (seconds) and \code{seek}
#'   (seconds: \code{offset - start}).
#'
#' @export
helper_media_video_timing_read <- function(filePath, videoOffset = NULL, videoFps = NULL, videoStart = NULL) {
	timeline <- getOption("act.media.timeline", "editlist")
	if (!timeline %in% c("editlist", "raw")) {
		cli::cli_abort("Option {.code act.media.timeline} must be {.val editlist} or {.val raw}, not {.val {timeline}}.")
	}
	offset <- suppressWarnings(as.numeric(videoOffset)[1])
	fps    <- suppressWarnings(as.numeric(videoFps)[1])
	start  <- suppressWarnings(as.numeric(videoStart)[1])
	# the file is touched only when asked for it: a stat on a hanging drive holds R
	if ((length(offset) == 0 || !is.finite(offset) || length(fps) == 0 || !is.finite(fps) || fps <= 0) &&
	    length(filePath) == 1L && !is.na(filePath) && file.exists(filePath)) {
		from_file <- .ffmpeg_video_timing(filePath)
		if (length(offset) == 0 || !is.finite(offset)) offset <- from_file$offset
		if (length(fps) == 0 || !is.finite(fps) || fps <= 0) fps <- 1 / from_file$frame_dur
		if (length(start) == 0 || !is.finite(start)) start <- from_file$start
	}
	if (length(offset) == 0 || !is.finite(offset)) offset <- 0
	if (length(start) == 0 || !is.finite(start)) start <- 0
	raw <- identical(timeline, "raw")
	list(offset    = if (raw) 0 else offset,
	     frame_dur = if (length(fps) == 1 && is.finite(fps) && fps > 0) 1 / fps else NA_real_,
	     start     = start,
	     seek      = if (raw) 0 else offset - start)
}

.ffmpeg_video_timing <- function(path) {
	info <- file.info(path)
	if (is.na(info$size)) return(list(offset = 0, frame_dur = NA_real_, start = 0))
	key <- paste(normalizePath(path, mustWork = FALSE), info$size, as.numeric(info$mtime), sep = "|")
	hit <- .FFMPEG_TIMING_CACHE[[key]]
	if (!is.null(hit)) return(hit)
	offset <- tryCatch(.mp4_video_editlist_offset(path), error = function(e) 0)
	fps <- tryCatch(.metadata_probe_fps(path), error = function(e) NA_real_)
	start <- .media_file_start_raw(path)
	res <- list(offset = if (is.finite(offset)) offset else 0,
	            frame_dur = if (is.finite(fps) && fps > 0) 1 / fps else NA_real_,
	            start = if (is.finite(start)) start else 0)
	# a failed fps read is not kept: one ffprobe timeout would drop the frame
	# rate from every later command of the session
	if (is.finite(res$frame_dur)) assign(key, res, envir = .FFMPEG_TIMING_CACHE)
	res
}

# The start time of a file with the edit list ignored: where FFmpeg counts a
# seek before the input from (-ss t reads at start + t). NA when it cannot be read.
.media_file_start_raw <- function(path) {
	out <- tryCatch(.metadata_ffprobe_run(c("-v", "error", "-ignore_editlist", "1",
		"-show_entries", "format=start_time", "-of", "csv=p=0", path))$out, error = function(e) character(0))
	start <- suppressWarnings(as.numeric(out[1]))
	if (length(start) == 1 && is.finite(start)) start else NA_real_
}

.mp4_video_editlist_offset <- function(path) {
	.mp4_editlist_offset(path, handler = "vide")
}

.mp4_editlist_offset <- function(path, handler = c("vide", "soun")) {
	handler <- match.arg(handler)
	con <- file(path, "rb")
	on.exit(close(con), add = TRUE)
	file_size <- file.info(path)$size
	pos <- 0
	moov <- NULL
	while (pos + 8 <= file_size) {
		seek(con, where = pos)
		h <- .mp4_box_header(con)
		if (is.null(h)) break
		if (h$size <= 0) h$size <- file_size - pos
		if (identical(h$type, "moov")) {
			seek(con, where = pos + h$header)
			moov <- readBin(con, "raw", n = h$size - h$header)
			break
		}
		pos <- pos + h$size
	}
	if (is.null(moov)) return(0)
	movie_ts <- NA_real_
	for (b in .mp4_children(moov)) {
		if (b$type == "mvhd") movie_ts <- .mp4_mvhd_timescale(b$data)
	}
	for (trak in Filter(function(b) b$type == "trak", .mp4_children(moov))) {
		kids <- .mp4_children(trak$data)
		mdia <- Filter(function(b) b$type == "mdia", kids)
		if (!length(mdia)) next
		mkids <- .mp4_children(mdia[[1]]$data)
		hdlr <- Filter(function(b) b$type == "hdlr", mkids)
		if (!length(hdlr) || rawToChar(hdlr[[1]]$data[9:12]) != handler) next
		mdhd <- Filter(function(b) b$type == "mdhd", mkids)
		media_ts <- .mp4_mdhd_timescale(mdhd[[1]]$data)
		edts <- Filter(function(b) b$type == "edts", kids)
		if (!length(edts)) return(0)
		elst <- Filter(function(b) b$type == "elst", .mp4_children(edts[[1]]$data))
		if (!length(elst)) return(0)
		e <- .mp4_elst_entries(elst[[1]]$data)
		if (!nrow(e)) return(0)
		empty <- e$media_time < 0
		lead <- cumprod(empty) == 1
		delay <- sum(e$segment_duration[lead]) / movie_ts
		first <- which(!empty)[1]
		media_time <- if (is.na(first)) 0 else e$media_time[first] / media_ts
		return(media_time - delay)
	}
	0
}

.mp4_u32 <- function(r) sum(as.numeric(as.integer(r)) * 256^(3:0))
.mp4_u64 <- function(r) .mp4_u32(r[1:4]) * 2^32 + .mp4_u32(r[5:8])
.mp4_s32 <- function(r) { v <- .mp4_u32(r); if (v >= 2^31) v - 2^32 else v }
.mp4_s64 <- function(r) { hi <- .mp4_u32(r[1:4]); v <- hi * 2^32 + .mp4_u32(r[5:8]); if (hi >= 2^31) v - 2^64 else v }

.mp4_box_header <- function(con) {
	r <- readBin(con, "raw", n = 8)
	if (length(r) < 8) return(NULL)
	size <- .mp4_u32(r[1:4])
	type <- rawToChar(r[5:8])
	header <- 8
	if (size == 1) {
		size <- .mp4_u64(readBin(con, "raw", n = 8))
		header <- 16
	}
	list(size = size, type = type, header = header)
}

.mp4_children <- function(data) {
	out <- list()
	pos <- 1
	n <- length(data)
	while (pos + 7 <= n) {
		size <- .mp4_u32(data[pos:(pos + 3)])
		type <- rawToChar(data[(pos + 4):(pos + 7)])
		header <- 8
		if (size == 1) { size <- .mp4_u64(data[(pos + 8):(pos + 15)]); header <- 16 }
		if (size == 0) size <- n - pos + 1
		if (size < header || pos + size - 1 > n) break
		out[[length(out) + 1]] <- list(type = type,
			data = if (size > header) data[(pos + header):(pos + size - 1)] else raw(0))
		pos <- pos + size
	}
	out
}

.mp4_mvhd_timescale <- function(d) {
	if (as.integer(d[1]) == 1) .mp4_u32(d[21:24]) else .mp4_u32(d[13:16])
}

.mp4_mdhd_timescale <- function(d) {
	if (as.integer(d[1]) == 1) .mp4_u32(d[21:24]) else .mp4_u32(d[13:16])
}

.mp4_elst_entries <- function(d) {
	version <- as.integer(d[1])
	n <- .mp4_u32(d[5:8])
	step <- if (version == 1) 20 else 12
	rows <- lapply(seq_len(n), function(i) {
		p <- 9 + (i - 1) * step
		if (version == 1) {
			c(segment_duration = .mp4_u64(d[p:(p + 7)]), media_time = .mp4_s64(d[(p + 8):(p + 15)]))
		} else {
			c(segment_duration = .mp4_u32(d[p:(p + 3)]), media_time = .mp4_s32(d[(p + 4):(p + 7)]))
		}
	})
	if (!length(rows)) return(data.frame(segment_duration = numeric(0), media_time = numeric(0)))
	as.data.frame(do.call(rbind, rows))
}
