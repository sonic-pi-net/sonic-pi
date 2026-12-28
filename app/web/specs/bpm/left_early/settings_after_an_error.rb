# a setting is put back when an error leaves its block and the program rescues it, however many settings it crosses
use_bpm 120   # at twice the tempo: specs/left_early/settings_after_an_error.rb
use_bpm 120   # its own: on Link a note after a new schedule-ahead isn't where the desktop has it (specs/sleep/sched_ahead_independent.rb)
define :try do |&blk|
  begin
    blk.call
  rescue => e
    puts e.message
  end
end
try do
  with_synth :saw do
    with_transpose 12 do
      with_synth_defaults amp: 0.1 do
        with_random_seed 42 do
          with_sched_ahead_time 2 do
            play 60
            raise "from the middle"
          end
        end
      end
    end
  end
end
puts current_synth, current_transpose, current_synth_defaults, current_random_seed, current_sched_ahead_time
play 60
# a setting the block's own error came from
try { with_real_time { with_random_source(:pink) { note(:not_a_note) } } }
puts current_sched_ahead_time, current_random_source
play 61
