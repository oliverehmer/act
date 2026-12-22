form Wander
  sentence In_file
  sentence Out_file
  real Formant_ratio 1.15
  real Pitch_factor 0.85
  real Range_factor 0.6
  real Wander 0.08
  real Phase1 0
  real Phase2 0
endform
snd = Read from file: in_file$
dur = Get total duration
sr = Get sampling frequency
channels = Get number of channels
for c to channels
  selectObject: snd
  one = Extract one channel: c
  pitch = To Pitch: 0.8 / 75, 75, 600
  median = Get quantile: 0, 0, 0.5, "Hertz"
  selectObject: one
  if formant_ratio <> 1
    one = Change gender: 75, 600, formant_ratio, 0, 1, 1
  endif
  selectObject: one
  manip = To Manipulation: 0.01, 75, 600
  tier = Extract pitch tier
  Formula: "median * pitch_factor * (self / median) ^ range_factor * (1 + wander * sin (2 * pi * x / 7.3 + phase1) + 0.5 * wander * sin (2 * pi * x / 2.9 + phase2))"
  selectObject: manip, tier
  Replace pitch tier
  selectObject: manip
  out'c' = Get resynthesis (overlap-add)
endfor
selectObject: out1
for c from 2 to channels
  plusObject: out'c'
endfor
if channels > 1
  Combine to stereo
endif
Save as WAV file: out_file$
