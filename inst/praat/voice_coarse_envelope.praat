form Coarse
  sentence In_file
  sentence Out_file
  real Formant_ratio 1
  real Order 6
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
    if formant_ratio <> 1
      one = Change gender: 75, 600, formant_ratio, 0, 1, 1
    endif
    selectObject: one
    low = Resample: 16000, 50
    fine = To LPC (burg): 18, 0.025, 0.005, 50
    selectObject: low, fine
    residual = Filter (inverse)
    selectObject: low
    coarse = To LPC (burg): order, 0.025, 0.005, 50
    selectObject: coarse, residual
    synth = Filter: "no"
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
