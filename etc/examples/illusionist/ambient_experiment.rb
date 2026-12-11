# Coded by Darin Wilson
#
# The piece consists of three long loops, each of which
# plays one of two randomly selected pitches. Each note
# has different attack, release and sleep values, so that
# they move in and out of phase with each other. This can
# play for quite awhile without repeating itself :)

use_synth :hollow
with_fx :reverb, mix: 0.7 do

  live_loop :note1 do
    play choose([:D4,:E4]), attack: 12, release: 12
    sleep 16
  end

  live_loop :note2 do
    play choose([:Fs4,:G4]), attack: 8, release: 10
    sleep 20
  end

  live_loop :note3 do
    play choose([:A4, :Cs5]), attack: 10, release: 10
    sleep 22
  end

end
