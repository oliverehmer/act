form Buzz
  sentence In_file
  sentence Out_file
  real Formant_ratio 1
  real Pitch_factor 0.9
  real Wander 0.06
  real Phase1 0
  real Phase2 0
  real Breath 0.25
endform
snd = Read from file: in_file$
dur = Get total duration
sr = Get sampling frequency
channels = Get number of channels
for c to channels
  selectObject: snd
  one = Extract one channel: c
  level = Get intensity (dB)
  # a channel of pure digital silence has no level and nothing to disguise; it stays as it is
  if level = undefined
    selectObject: one
    out'c' = Copy: "silent"
  else
    loud = To Intensity: 100, 0, "yes"
    loudTier = Down to IntensityTier
    selectObject: one
    if formant_ratio <> 1
      one = Change gender: 75, 600, formant_ratio, 0, 1, 1
    endif
    selectObject: one
    low = Resample: 16000, 50
    lpc = To LPC (burg): 18, 0.025, 0.005, 50
    selectObject: low
    pitch = To Pitch: 0.01, 75, 600
    median = Get quantile: 0, 0, 0.5, "Hertz"
    Formula: "if self > 0 then median * pitch_factor * (1 + wander * sin (2 * pi * x / 6.1 + phase1) + 0.5 * wander * sin (2 * pi * x / 2.3 + phase2)) else self fi"
    points = To PointProcess
    pulses = To Sound (pulse train): 16000, 1, 0.05, 2000
    Formula: "self + breath * randomGauss (0, 0.1)"
    selectObject: lpc, pulses
    synth = Filter: "no"
    flat = To Intensity: 100, 0, "yes"
    flatTier = Down to IntensityTier
    Formula: "-self"
    selectObject: synth, flatTier
    even = Multiply: "yes"
    selectObject: even, loudTier
    shaped = Multiply: "yes"
    out'c' = Resample: sr, 50
    Scale intensity: level
  endif
endfor
selectObject: out1
for c from 2 to channels
  plusObject: out'c'
endfor
if channels > 1
  Combine to stereo
endif
Save as WAV file: out_file$
