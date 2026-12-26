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
	unlink(raw)
	invisible(output)
}

.audio_voice_effect <- function(step) {
	strength <- step$strength %||% 0.8
	freq <- step$freq %||% 5
	effect <- switch(step$kind,
		vibrato = list(on = TRUE, freq = freq, depth = strength),
		tremolo = list(on = TRUE, freq = freq, depth = strength),
		list(on = TRUE, intensity = strength))
	paste(.audio_distort_parts(stats::setNames(list(effect), step$kind)), collapse = ",")
}

# asetrate relabels the rate, so the sound is first brought to `rate` and the
# tempo follows from the whole-numbered rate in between
.audio_voice_fixed_pitch <- function(factor, rate) {
	between <- round(rate * factor)
	# atempo at 1 still moves its windows, so the sound would not stay as it was
	if (between == rate) return(sprintf("aresample=%d", rate))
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
		"-show_entries", "stream=sample_rate,duration_ts,channels", "-of", "default=noprint_wrappers=1", path))$stdout
	found <- stringr::str_match(out, c("sample_rate=([0-9]+)", "duration_ts=([0-9]+)", "channels=([0-9]+)"))[, 2]
	rate <- suppressWarnings(as.numeric(found[1]))
	samples <- suppressWarnings(as.numeric(found[2]))
	if (!isTRUE(rate > 0) || !isTRUE(samples > 0)) cli::cli_abort("The sound file holds no sound.")
	list(rate = as.integer(rate), samples = as.integer(samples), channels = as.integer(found[3]))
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
		c(if (isTRUE(major >= 7)) "--FULL-TRUST", "--run", script_path, input, output, .audio_voice_praat_values(values)),
		error_on_status = FALSE)
	if (!identical(as.integer(result$status), 0L) || !file.exists(output)) {
		message <- stringr::str_trim(paste(result$stderr, result$stdout))
		message <- paste(grep("sandbox_extension", strsplit(message, "\n", fixed = TRUE)[[1]], value = TRUE, invert = TRUE), collapse = "\n")
		cli::cli_abort(c("Praat could not disguise the sound.", "x" = "{message}"))
	}
	invisible(output)
}

# not format(): it follows options(OutDec) and options(digits), Praat reads a point
.audio_voice_praat_values <- function(values) {
	vapply(values, function(value) sprintf("%.7g", value), character(1))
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
# version to the next every 3 to 6 seconds (cross-fade 150 ms). One plan and one
# set of weights for all channels, so they stay in step
.audio_voice_timbre_wander <- function(input, output, factors, pitch, rate, seed, work) {
	channels <- .audio_voice_probe(input)$channels
	versions <- vapply(seq_along(factors), function(k) {
		file <- file.path(work, sprintf("timbre%d.wav", k))
		.audio_voice_praat_run("voice_disguise_factor.praat", input, file, c(factors[k], pitch, 1))
		raw <- .audio_voice_to_pcm(file, rate, work)
		unlink(file)
		raw
	}, character(1))
	n <- min(file.size(versions)) %/% (2 * channels)
	plan <- .audio_voice_random(seed, function() .audio_voice_wander_plan(n, length(factors), rate))
	mixed <- tempfile("pcm", tmpdir = work, fileext = ".raw")
	on.exit(unlink(c(versions, mixed)))
	.audio_voice_wander_mix(versions, mixed, plan, n, channels, round(0.15 * rate))
	.audio_voice_from_pcm(mixed, output, rate, channels)
}

# block by block, so the memory does not grow with the length
.audio_voice_wander_mix <- function(versions, mixed, plan, n, channels, fade) {
	connections <- list()
	on.exit(for (connection in connections) close(connection))
	for (path in versions) connections <- c(connections, list(file(path, "rb")))
	target <- file(mixed, "wb")
	connections <- c(connections, list(target))
	from <- 1
	while (from <= n) {
		to <- min(n, from + .audio_voice_block() - 1)
		out <- matrix(0, channels, to - from + 1)
		for (k in seq_along(versions)) {
			w <- .audio_voice_wander_weights(plan, k, from, to, n, fade)
			out <- out + rep(w, each = channels) * .audio_voice_read_pcm(connections[[k]], channels, to - from + 1)
		}
		.audio_voice_write_pcm(out, target)
		from <- to + 1
	}
}

# the weights of version k for the samples from .. to of the whole sound
.audio_voice_wander_weights <- function(plan, k, from, to, n, fade) {
	ramp <- 0.5 - 0.5 * cos(pi * seq_len(fade) / fade)
	w <- numeric(to - from + 1)
	for (j in which(plan$which_version == k)) {
		a <- plan$cuts[j] + 1
		b <- plan$cuts[j + 1]
		w[.audio_voice_overlap(a, b, from, to) - from + 1] <- 1
		if (j > 1) {
			at <- .audio_voice_overlap(a, min(n, a + fade - 1), from, to)
			w[at - from + 1] <- ramp[at - a + 1]
		}
		if (j < length(plan$which_version)) {
			at <- .audio_voice_overlap(b + 1, min(n, b + fade), from, to)
			w[at - from + 1] <- 1 - ramp[at - b]
		}
	}
	w
}

.audio_voice_overlap <- function(low, high, from, to) {
	low <- max(low, from)
	high <- min(high, to)
	if (low <= high) low:high else integer(0)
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

# ===== RAW PCM =====

# samples per channel handled at a time
.audio_voice_block <- function() 2^17

# 16 bit samples, the channels interleaved as in the source
.audio_voice_to_pcm <- function(path, rate, work) {
	raw <- tempfile("pcm", tmpdir = work, fileext = ".raw")
	.audio_voice_ffmpeg(c("-i", path, "-ar", as.character(rate), "-f", "s16le", "-c:a", "pcm_s16le"), raw)
	raw
}

.audio_voice_from_pcm <- function(raw, path, rate, channels) {
	.audio_voice_ffmpeg(c("-f", "s16le", "-ar", as.character(rate), "-ac", as.character(channels), "-i", raw, "-c:a", "pcm_s16le"), path)
}

# one row per channel
.audio_voice_read_pcm <- function(connection, channels, samples) {
	x <- readBin(connection, integer(), n = samples * channels, size = 2, signed = TRUE)
	matrix(x / 32768, nrow = channels)
}

.audio_voice_write_pcm <- function(x, connection) {
	writeBin(as.integer(round(pmax(-1, pmin(1, x)) * 32767)), connection, size = 2)
}

# ===== RUBBER BAND =====

# a set option counts alone: it must not silently give way to another program
.audio_voice_rubberband_path <- function() {
	path <- getOption("act.path.rubberband", "")
	set <- is.character(path) && length(path) == 1 && !is.na(path) && nzchar(path)
	candidates <- if (set) path else .act_program_candidates_rubberband()
	found <- candidates[nzchar(candidates) & file.exists(candidates) & !dir.exists(candidates)]
	if (length(found)) found[1] else ""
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
	unlink(shifted)
	if (!identical(as.integer(result$status), 0L) || !file.exists(output)) {
		message <- stringr::str_trim(result$stderr)
		cli::cli_abort(c("Rubber Band could not disguise the sound.", "x" = "{message}"))
	}
	invisible(output)
}

# ===== MCADAMS =====

# Every channel on its own, at 16 kHz
.audio_voice_mcadams_file <- function(input, output, alpha, rate, work = dirname(output)) {
	channels <- .audio_voice_probe(input)$channels
	source_raw <- .audio_voice_to_pcm(input, 16000, work)
	on.exit(unlink(source_raw))
	samples <- file.size(source_raw) %/% (2 * channels)
	if (samples < 320) cli::cli_abort("The sound is too short for this method (less than 20 ms).")
	unscaled <- tempfile("pcm", tmpdir = work, fileext = ".dbl")
	scaled <- tempfile("pcm", tmpdir = work, fileext = ".raw")
	on.exit(unlink(c(unscaled, scaled)), add = TRUE)
	power <- .audio_voice_mcadams_pass(source_raw, unscaled, alpha, channels)
	if (power$failed > 0) {
		cli::cli_alert_warning("McAdams: {power$failed} of {power$frames} frames could not be transformed and are silent.")
	}
	# the loudness of the whole channel is restored, so it is known only after a first pass
	gain <- sqrt((power$input / samples) / pmax(power$output / samples, 1e-12))
	.audio_voice_scale_pcm(unscaled, scaled, gain)
	.audio_voice_from_pcm(scaled, output, 16000, channels)
}

# writes the unscaled result as doubles and returns the sums of squares per channel
.audio_voice_mcadams_pass <- function(source_raw, unscaled, alpha, channels) {
	source_connection <- file(source_raw, "rb")
	on.exit(close(source_connection))
	target <- file(unscaled, "wb")
	on.exit(close(target), add = TRUE)
	frame <- 320
	hop <- frame %/% 2
	block <- .audio_voice_block()
	power_input <- numeric(channels)
	power_output <- numeric(channels)
	tried <- 0
	failed <- 0
	x <- matrix(0, channels, 0)
	out <- matrix(0, channels, 0)
	repeat {
		chunk <- .audio_voice_read_pcm(source_connection, channels, block)
		last <- ncol(chunk) < block
		power_input <- power_input + rowSums(chunk^2)
		x <- cbind(x, chunk)
		out <- cbind(out, matrix(0, channels, ncol(chunk)))
		frames <- if (ncol(x) >= frame) (ncol(x) - frame) %/% hop + 1 else 0
		for (channel in seq_len(channels)) {
			result <- .audio_voice_mcadams(x[channel, ], out[channel, ], (seq_len(frames) - 1) * hop + 1, alpha)
			failed <- failed + attr(result, "failed")
			out[channel, ] <- result
		}
		tried <- tried + frames * channels
		# what no later frame can reach is finished; the rest is carried over
		done <- if (last) ncol(x) else frames * hop
		finished <- out[, seq_len(done), drop = FALSE]
		power_output <- power_output + rowSums(finished^2)
		writeBin(as.vector(finished), target)
		if (last) break
		keep <- seq_len(ncol(x) - done) + done
		x <- x[, keep, drop = FALSE]
		out <- out[, keep, drop = FALSE]
	}
	list(input = power_input, output = power_output, frames = tried, failed = failed)
}

.audio_voice_scale_pcm <- function(unscaled, scaled, gain) {
	source_connection <- file(unscaled, "rb")
	on.exit(close(source_connection))
	target <- file(scaled, "wb")
	on.exit(close(target), add = TRUE)
	repeat {
		x <- readBin(source_connection, double(), n = .audio_voice_block() * length(gain))
		if (!length(x)) break
		.audio_voice_write_pcm(matrix(x, nrow = length(gain)) * gain, target)
	}
}

.audio_voice_poly_from_roots <- function(z) {
	p <- 1 + 0i
	for (r in z) p <- c(p, 0) - r * c(0, p)
	Re(p)
}

# McAdams transformation: per frame the angles of the LPC poles are raised to the
# power alpha (the formants move non-linearly), the residual drives the new filter.
# The frames starting at `starts` are added to `out`. A frame that cannot be
# transformed adds nothing (the voice as recorded must not pass); the number of
# these frames is the attribute "failed" of the result
.audio_voice_mcadams <- function(x, out, starts, alpha = 0.8, rate = 16000, order = 20, win_s = 0.02) {
	n <- round(win_s * rate)
	w <- sin(pi * (seq_len(n) - 0.5) / n)
	failed <- 0L
	for (s in starts) {
		fr <- x[s:(s + n - 1)] * w
		if (sum(fr^2) < 1e-8) next
		r <- stats::acf(fr, lag.max = order, type = "covariance", plot = FALSE, demean = FALSE)$acf[, 1, 1]
		a <- tryCatch(c(1, -solve(stats::toeplitz(r[1:order]) + diag(1e-9 * r[1], order), r[2:(order + 1)])),
			error = function(e) NULL)
		if (is.null(a)) {
			failed <- failed + 1L
			next
		}
		res <- as.numeric(stats::filter(c(rep(0, order), fr), a, method = "convolution", sides = 1))[-seq_len(order)]
		z <- polyroot(rev(a))
		up <- Im(z) > 1e-8
		ang <- Arg(z[up])
		a_new <- .audio_voice_poly_from_roots(c(Mod(z[up]) * exp(1i * ang^alpha), Mod(z[up]) * exp(-1i * ang^alpha), z[abs(Im(z)) <= 1e-8]))
		y <- as.numeric(stats::filter(res, -a_new[-1], method = "recursive"))
		if (any(!is.finite(y))) {
			failed <- failed + 1L
			next
		}
		out[s:(s + n - 1)] <- out[s:(s + n - 1)] + y * w
	}
	attr(out, "failed") <- failed
	out
}
