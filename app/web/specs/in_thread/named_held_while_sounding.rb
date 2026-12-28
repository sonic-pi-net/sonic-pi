# expected: by hand
# a named thread's name is free again as soon as its code ends, so both play. Sonic Pi holds it until the thread's own sounds have ended
in_thread(name: :short) do
  play 60
end
sleep 0.5
in_thread(name: :short) do
  play 62
end
