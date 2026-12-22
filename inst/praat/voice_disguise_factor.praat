form Voice disguise
  sentence In_file
  sentence Out_file
  real Formant_ratio 1.15
  real Pitch_factor 1
  real Range_factor 1
endform
snd = Read from file: in_file$
dur = Get total duration
sr = Get sampling frequency
channels = Get number of channels
for c to channels
  selectObject: snd
  one = Extract one channel: c
  new_median = 0
  if pitch_factor <> 1
    pitch = To Pitch: 0.8 / 75, 75, 600
    median = Get quantile: 0, 0, 0.5, "Hertz"
    if median <> undefined
      new_median = median * pitch_factor
    endif
  endif
  selectObject: one
  out'c' = Change gender: 75, 600, formant_ratio, new_median, range_factor, 1
endfor
selectObject: out1
for c from 2 to channels
  plusObject: out'c'
endfor
if channels > 1
  Combine to stereo
endif
Save as WAV file: out_file$
