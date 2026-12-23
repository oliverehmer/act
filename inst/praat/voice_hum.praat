form Hum
  sentence In_file
  sentence Out_file
endform
snd = Read from file: in_file$
level = Get intensity (dB)
mono = Convert to mono
pitch = To Pitch: 0.8 / 75, 75, 600
hum = To Sound (hum)
rms = Get root-mean-square: 0, 0
if rms > 0 and level <> undefined
  Scale intensity: level
  peak = Get absolute extremum: 0, 0, "None"
  if peak > 0.99
    Scale peak: 0.99
  endif
endif
Save as WAV file: out_file$
