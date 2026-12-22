# The engines of the voice disguise. Methods and numbers are those of the
# listening test of 2026-12 (their measured protection values belong to exactly
# these steps), so a number changed here needs a new measurement.

# one step of the specification: the engine writes a file, which is then brought
# to the rate and the sample count of the input
.audio_voice_step <- function(step, input, output, info, seed, work) {
	rate <- info$rate
	raw <- file.path(work, "engine.wav")
	unlink(raw)
	timbre <- step$timbre %||% 1
	pitch <- step$pitch %||% 1
	switch(step$kind,
		together  = .audio_voice_ffmpeg_filter(input, raw, .audio_voice_fixed_pitch(step$factor, rate)),
		shift     = .audio_voice_praat_run("voice_disguise_factor.praat", input, raw,
			c(timbre, pitch, step$range %||% 1)),
		wpitch    = .audio_voice_praat_run("voice_wander.praat", input, raw,
			c(timbre, pitch, step$range %||% 1, step$wander, .audio_voice_phases(seed))),
		melody    = .audio_voice_praat_run("voice_wander.praat", input, raw,
			c(timbre, pitch, 0, step$wander, .audio_voice_phases(seed))),
		wtimbre   = .audio_voice_timbre_wander(input, raw,
			c(step$timbre_from, round((step$timbre_from + step$timbre_to) / 2, 3), step$timbre_to),
			pitch, rate, seed, work),
		coarse    = .audio_voice_praat_run("voice_coarse_envelope.praat", input, raw,
			c(timbre, step$order)),
		source    = .audio_voice_praat_run("voice_new_source.praat", input, raw,
			c(timbre, step$pitch, 0.06, .audio_voice_phases(seed), 0.25)),
		whisper   = .audio_voice_praat_run("voice_whisper.praat", input, raw, timbre),
		rbshift   = .audio_voice_rubberband(input, raw, step$timbre, step$pitch, rate, info$samples, work),
		mcadams   = .audio_voice_mcadams_file(input, raw, step$alpha, rate),
		telephone = .audio_voice_ffmpeg_filter(input, raw, "highpass=f=300,lowpass=f=3400"),
		.audio_voice_ffmpeg_filter(input, raw, .audio_voice_effect(step)))

	pin <- sprintf("aresample=%d,apad=whole_len=%d,atrim=end_sample=%d", rate, info$samples, info$samples)
	.audio_voice_ffmpeg(c("-i", raw, "-af", pin, "-ar", as.character(rate), "-c:a", "pcm_s16le"), output)
	invisible(output)
}

.audio_voice_effect <- function(step) {
	strength <- step$strength %||% 0.8
	effect <- switch(step$kind,
		vibrato = list(on = TRUE, freq = 5, depth = strength),
		tremolo = list(on = TRUE, freq = 5, depth = strength),
		list(on = TRUE, intensity = strength))
	paste(.audio_distort_parts(stats::setNames(list(effect), step$kind)), collapse = ",")
}

# asetrate relabels the rate, so the sound is first brought to `rate` and the
# tempo follows from the whole-numbered rate in between
.audio_voice_fixed_pitch <- function(factor, rate) {
	between <- round(rate * factor)
	sprintf("aresample=%d,asetrate=%d,aresample=%d,atempo=%.10f", rate, between, rate, rate / between)
}

.audio_voice_ffmpeg_filter <- function(input, output, chain) {
	.audio_voice_ffmpeg(c("-i", input, "-af", chain, "-c:a", "pcm_s16le"), output)
}

.audio_voice_ffmpeg <- function(args, output) {
	ok <- helper_ffmpeg_run(c("-hide_banner", "-loglevel", "error", args, "-y", output), output, what = "Voice disguise (ffmpeg)")
	if (!ok) cli::cli_abort("FFmpeg could not write the disguised sound.")
	invisible(output)
}

.audio_voice_probe <- function(path) {
	out <- processx::run(helper_ffprobe_path(), c("-v", "error", "-select_streams", "a:0",
		"-show_entries", "stream=sample_rate,duration_ts", "-of", "default=noprint_wrappers=1", path))$stdout
	found <- stringr::str_match(out, c("sample_rate=([0-9]+)", "duration_ts=([0-9]+)"))[, 2]
	rate <- suppressWarnings(as.numeric(found[1]))
	samples <- suppressWarnings(as.numeric(found[2]))
	if (!isTRUE(rate > 0) || !isTRUE(samples > 0)) cli::cli_abort("The sound file holds no sound.")
	list(rate = as.integer(rate), samples = as.integer(samples))
}

# ===== PRAAT =====

.audio_voice_praat_path <- function() .praat_binary(getOption("act.path.praat", ""))

.audio_voice_praat_run <- function(script, input, output, values) {
	praat <- .audio_voice_praat_path()
	# Praat 7 asks before a script writes a file; --run would stop there
	version <- processx::run(praat, "--version", error_on_status = FALSE)$stdout
	major <- suppressWarnings(as.integer(stringr::str_match(version, "Praat ([0-9]+)")[, 2]))
	script_path <- system.file("praat", script, package = "act", mustWork = TRUE)
	result <- processx::run(praat,
		c(if (isTRUE(major >= 7)) "--FULL-TRUST", "--run", script_path, input, output, vapply(values, format, character(1))),
		error_on_status = FALSE)
	if (!identical(as.integer(result$status), 0L) || !file.exists(output)) {
		message <- stringr::str_trim(paste(result$stderr, result$stdout))
		message <- paste(grep("sandbox_extension", strsplit(message, "\n", fixed = TRUE)[[1]], value = TRUE, invert = TRUE), collapse = "\n")
		cli::cli_abort(c("Praat could not disguise the sound.", "x" = "{message}"))
	}
	invisible(output)
}

# ===== WANDERING VALUES =====

# The curves must differ in every run, also after set.seed() in the calling
# script; the caller's random numbers are left as they were
.audio_voice_random <- function(seed, draw) {
	old <- get0(".Random.seed", envir = globalenv(), inherits = FALSE)
	on.exit(if (is.null(old)) {
		suppressWarnings(rm(".Random.seed", envir = globalenv()))
	} else {
		assign(".Random.seed", old, envir = globalenv())
	})
	set.seed(seed)
	draw()
}

.audio_voice_phases <- function(seed) {
	.audio_voice_random(seed, function() round(stats::runif(2, 0, 2 * pi), 2))
}

# The clip is made with several timbre factors and the sound moves from one
# version to the next every 3 to 6 seconds (cross-fade 150 ms)
.audio_voice_timbre_wander <- function(input, output, factors, pitch, rate, seed, work) {
	versions <- lapply(seq_along(factors), function(k) {
		file <- file.path(work, sprintf("timbre%d.wav", k))
		.audio_voice_praat_run("voice_disguise_factor.praat", input, file, c(factors[k], pitch, 1))
		.audio_voice_read_pcm(file, rate, work)
	})
	n <- min(lengths(versions))
	plan <- .audio_voice_random(seed, function() .audio_voice_wander_plan(n, length(factors), rate))
	cuts <- plan$cuts
	which_version <- plan$which_version
	fade <- round(0.15 * rate)
	ramp <- 0.5 - 0.5 * cos(pi * seq_len(fade) / fade)
	out <- numeric(n)
	for (k in seq_along(factors)) {
		w <- numeric(n)
		for (j in which(which_version == k)) {
			a <- cuts[j] + 1
			b <- cuts[j + 1]
			w[a:b] <- 1
			if (j > 1) w[a:min(n, a + fade - 1)] <- ramp[seq_len(min(n, a + fade - 1) - a + 1)]
			if (j < length(which_version)) {
				e <- min(n, b + fade)
				if (e > b) w[(b + 1):e] <- 1 - ramp[seq_len(e - b)]
			}
		}
		out <- out + w * versions[[k]][seq_len(n)]
	}
	.audio_voice_write_pcm(out, output, rate, work)
}

.audio_voice_wander_plan <- function(n, n_factors, rate) {
	cuts <- 0
	while (utils::tail(cuts, 1) < n) cuts <- c(cuts, utils::tail(cuts, 1) + round(stats::runif(1, 3, 6) * rate))
	cuts <- pmin(cuts, n)
	which_version <- integer(length(cuts) - 1)
	last <- 0
	for (j in seq_along(which_version)) {
		which_version[j] <- sample(setdiff(seq_len(n_factors), last), 1)
		last <- which_version[j]
	}
	list(cuts = cuts, which_version = which_version)
}

.audio_voice_read_pcm <- function(path, rate, work) {
	raw <- tempfile("pcm", tmpdir = work, fileext = ".raw")
	on.exit(unlink(raw))
	.audio_voice_ffmpeg(c("-i", path, "-ac", "1", "-ar", as.character(rate), "-f", "s16le"), raw)
	readBin(raw, integer(), n = file.info(raw)$size / 2, size = 2, signed = TRUE) / 32768
}

.audio_voice_write_pcm <- function(x, path, rate, work) {
	raw <- tempfile("pcm", tmpdir = work, fileext = ".raw")
	on.exit(unlink(raw))
	writeBin(as.integer(round(pmax(-1, pmin(1, x)) * 32767)), raw, size = 2)
	.audio_voice_ffmpeg(c("-f", "s16le", "-ar", as.character(rate), "-ac", "1", "-i", raw, "-c:a", "pcm_s16le"), path)
}

# ===== RUBBER BAND =====

.audio_voice_rubberband_path <- function() {
	path <- getOption("act.path.rubberband", "")
	if (length(path) == 1 && !is.na(path) && nzchar(path)) {
		return(if (file.exists(path) && !dir.exists(path)) path else "")
	}
	found <- unname(Sys.which("rubberband"))
	if (nzchar(found)) return(found)
	# R started from an application does not see the Homebrew folders
	known <- c("/opt/homebrew/bin/rubberband", "/usr/local/bin/rubberband")
	known <- known[file.exists(known)]
	if (length(known)) known[1] else ""
}

# timbre is moved by ffmpeg (which moves the pitch with it), then Rubber Band
# sets the pitch with the formants kept and the length held
.audio_voice_rubberband <- function(input, output, timbre, pitch, rate, samples, work) {
	shifted <- file.path(work, "rubberband_in.wav")
	between <- round(rate * timbre)
	.audio_voice_ffmpeg_filter(input, shifted, sprintf("aresample=%d,asetrate=%d,aresample=%d", rate, between, rate))
	result <- processx::run(.audio_voice_rubberband_path(),
		c("-q", "-3", "-F", "-f", sprintf("%.10f", pitch * rate / between), "-D", sprintf("%.6f", samples / rate), shifted, output),
		error_on_status = FALSE)
	if (!identical(as.integer(result$status), 0L) || !file.exists(output)) {
		message <- stringr::str_trim(result$stderr)
		cli::cli_abort(c("Rubber Band could not disguise the sound.", "x" = "{message}"))
	}
	invisible(output)
}

# ===== MCADAMS =====

.audio_voice_mcadams_file <- function(input, output, alpha, rate, work = dirname(output)) {
	x <- .audio_voice_read_pcm(input, 16000, work)
	if (length(x) < 320) cli::cli_abort("The sound is too short for this method (less than 20 ms).")
	.audio_voice_write_pcm(.audio_voice_mcadams(x, alpha), output, 16000, work)
}

.audio_voice_poly_from_roots <- function(z) {
	p <- 1 + 0i
	for (r in z) p <- c(p, 0) - r * c(0, p)
	Re(p)
}

# McAdams transformation: per frame the angles of the LPC poles are raised to the
# power alpha (the formants move non-linearly), the residual drives the new filter
.audio_voice_mcadams <- function(x, alpha = 0.8, rate = 16000, order = 20, win_s = 0.02) {
	n <- round(win_s * rate)
	hop <- n %/% 2
	w <- sin(pi * (seq_len(n) - 0.5) / n)
	out <- numeric(length(x))
	for (s in seq(1, length(x) - n + 1, by = hop)) {
		fr <- x[s:(s + n - 1)] * w
		if (sum(fr^2) < 1e-8) next
		r <- stats::acf(fr, lag.max = order, type = "covariance", plot = FALSE, demean = FALSE)$acf[, 1, 1]
		a <- tryCatch(c(1, -solve(stats::toeplitz(r[1:order]) + diag(1e-9 * r[1], order), r[2:(order + 1)])),
			error = function(e) NULL)
		if (is.null(a)) {
			out[s:(s + n - 1)] <- out[s:(s + n - 1)] + fr * w
			next
		}
		res <- as.numeric(stats::filter(c(rep(0, order), fr), a, method = "convolution", sides = 1))[-seq_len(order)]
		z <- polyroot(rev(a))
		up <- Im(z) > 1e-8
		ang <- Arg(z[up])
		a_new <- .audio_voice_poly_from_roots(c(Mod(z[up]) * exp(1i * ang^alpha), Mod(z[up]) * exp(-1i * ang^alpha), z[abs(Im(z)) <= 1e-8]))
		y <- as.numeric(stats::filter(res, -a_new[-1], method = "recursive"))
		if (any(!is.finite(y))) y <- fr
		out[s:(s + n - 1)] <- out[s:(s + n - 1)] + y * w
	}
	out * sqrt(mean(x^2) / max(mean(out^2), 1e-12))
}
