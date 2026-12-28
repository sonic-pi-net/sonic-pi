# expected: by hand
# in_thread returns to the parent without running the block first: the parent has all of its turn, up to its sleep, before the thread's begins. In Sonic Pi either can be first
x = 1
in_thread do
  x = 2
  sleep 0.1
end
puts x
sleep 0.2
puts x
