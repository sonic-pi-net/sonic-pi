# expected: by hand
# every Run gives its threads the same random numbers, whether or not its sample was loaded and its defonce done by a Run before it: loading a sample and a defonce's block are not counted as threads when random streams are given out. In Sonic Pi they are, so the first Run differs from the rest
defonce(:notes) { [60, 64, 67].shuffle }
sample :elec_tick
in_thread { puts rrand_i(0, 10_000) }
sleep 1
sample :elec_blip
in_thread { puts rrand_i(0, 10_000) }
# run again at 3
defonce(:notes) { [60, 64, 67].shuffle }
sample :elec_tick
in_thread { puts rrand_i(0, 10_000) }
sleep 1
sample :elec_blip
in_thread { puts rrand_i(0, 10_000) }
