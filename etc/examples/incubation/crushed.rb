with_fx :bitcrusher do
  loop do
    use_synth :mod_fm
    play 50 + [5, 0].choose, mod_phase: 0.5, release: 2, mod_range: [24, 27, 12].choose
    sleep 1
    use_synth :mod_dsaw
    play 50, mod_phase: 0.5, release: 3, mod_range: [24, 27].choose, attack: 1
    sleep 3
  end
end
