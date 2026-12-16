# time_warp gives its block the time, the param and the index, as many as the block takes
use_bpm 120   # at twice the tempo: specs/sleep/time_warp_block_args.rb
time_warp [0, 0.5, 1], [60, 64] do |n|
  play n
end
time_warp [0, 0.5, 1], [60, 64] do |t, n|
  puts t, n
  play n
end
time_warp [0, 0.5, 1], [60, 64] do |t, n, i|
  puts t, n, i
  play n + i
end
time_warp [0.25, 0.75] do |t, n, i|   # with no params, the times are the params
  puts t, n, i
  play 70 + i
end
