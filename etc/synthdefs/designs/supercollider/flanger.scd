"./makeFX.scd".loadRelative;

~makeFX.value("sonic-pi-fx_flanger", {
  |dry_l, dry_r,
  phase = 4, phase_slide = 0, phase_slide_shape = 1, phase_slide_curve = 0,
  phase_offset = 0, wave = 4, invert_wave = 0, stereo_invert_wave = 0,
  pulse_width = 0.5, pulse_width_slide = 0, pulse_width_slide_shape = 1, pulse_width_slide_curve = 0,
  delay = 5, delay_slide = 0, delay_slide_shape = 1, delay_slide_curve = 0,
  max_delay = 20,
  depth = 5, depth_slide = 0, depth_slide_shape = 1, depth_slide_curve = 0,
  feedback = 0, feedback_slide = 0, feedback_slide_shape = 1, feedback_slide_curve = 0,
  decay = 2, decay_slide = 0, decay_slide_shape = 1, decay_slide_curve = 0,
  invert_flange = 0|
  var rate, local_l, local_r, double_phase_offset, ctl_wave, inverted_ctl_wave, ctl_wave_r, ctl_wave_l,
  delay_l, delay_r, flange_wave_mul, wet_l, wet_r;

  phase = VarLag.kr(phase, phase_slide, phase_slide_curve, phase_slide_shape);
  pulse_width = VarLag.kr(pulse_width, pulse_width_slide, pulse_width_slide_curve, pulse_width_slide_shape);
  delay = VarLag.kr(delay, delay_slide, delay_slide_curve, delay_slide_shape);
  depth = VarLag.kr(depth, depth_slide, depth_slide_curve, depth_slide_shape);
  feedback = VarLag.kr(feedback, feedback_slide, feedback_slide_curve, feedback_slide_shape);
  decay = VarLag.kr(decay, decay_slide, decay_slide_curve, decay_slide_shape);
  feedback = feedback.min(1).max(0);

  # local_l, local_r = LocalIn.ar(2);

  double_phase_offset = 2 * phase_offset;
  rate = 1 / phase;
  ctl_wave = Select.kr(wave, [
    -1 * LFSaw.kr(rate, double_phase_offset + 1),
    (2 * LFPulse.kr(rate, phase_offset, pulse_width)) - 1,
    LFTri.kr(rate, double_phase_offset + 1),
    SinOsc.kr(rate, (phase_offset + 0.25) * (pi * 2)),
    LFCub.kr(rate, phase_offset + 0.5)
  ]);
  ctl_wave = (ctl_wave + 1) / 2;
  inverted_ctl_wave = 1 - ctl_wave;
  ctl_wave_r = Select.kr(invert_wave, [ctl_wave, inverted_ctl_wave]);
  ctl_wave_l = Select.kr(stereo_invert_wave, [ctl_wave_r, 1 - ctl_wave_r]);

  delay_l = AllpassC.ar(Limiter.ar(local_l * feedback) + ((1 - feedback) * dry_l),
    max_delay / 1000,
    max(ctl_wave_l.madd(depth / 1000, delay / 1000), 0),
    decay / 1000);
  delay_r = AllpassC.ar(Limiter.ar(local_r * feedback) + ((1 - feedback) * dry_r),
    max_delay / 1000,
    max(ctl_wave_r.madd(depth / 1000, delay / 1000), 0),
    decay / 1000);

  flange_wave_mul = (-2 * (invert_flange > 0)) + 1;
  wet_l = dry_l + (flange_wave_mul * delay_l);
  wet_r = dry_r + (flange_wave_mul * delay_r);
  LocalOut.ar([wet_l, wet_r]);
  [wet_l, wet_r];
}, [], 2);
