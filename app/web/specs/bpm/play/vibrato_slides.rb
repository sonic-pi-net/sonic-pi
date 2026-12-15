# blade's vibrato_rate_slide and vibrato_depth_slide are beats, as every slide, so they scale with bpm too
use_bpm 120
s = synth :blade, note: 60, sustain: 4, vibrato_rate_slide: 2, vibrato_depth_slide: 1
sleep 1
control s, vibrato_rate: 12, vibrato_rate_slide: 2, vibrato_depth: 0.5, vibrato_depth_slide: 1
