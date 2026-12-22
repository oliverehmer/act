form Whisper
  sentence In_file
  sentence Out_file
  real Formant_ratio 1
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
    lpc = To LPC (burg): 18, 0.025, 0.005, 50
    noise = Create Sound from formula: "noise", 1, 0, dur, 16000, "randomGauss (0, 0.1)"
    selectObject: lpc, noise
    whisper = Filter: "yes"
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
