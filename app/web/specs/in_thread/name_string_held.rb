# expected: by hand
# a string name and a symbol name are two names; each is free again as soon as its thread's code ends, so all three play. Sonic Pi holds a name while its thread still sounds
in_thread(name: "drums") do
  play 36
end
sleep 0.5
in_thread(name: :drums) do
  play 99
end
sleep 0.5
in_thread(name: "drums") do
  play 50
end
