# with_fx left early: the fx is freed and what follows plays outside it
use_bpm 120   # at twice the tempo: specs/left_early/with_fx.rb
with_fx :reverb, kill_delay: 0.1 do
  play 60, release: 0.1
  break
end
play 61, release: 0.1
begin
  with_fx :echo, kill_delay: 0.1 do
    play 62, release: 0.1
    raise "rescued"
  end
rescue => e
  puts e.message
end
play 63, release: 0.1
sleep 0.5
