# sleeping for something that is not a number is an error
use_bpm 120   # at twice the tempo: specs/sleep/not_a_number.rb
play 60
sleep 0 / 0.0
play 62
