# expected: by hand
# priority: is 0 to 9, and 9 goes first; :low is 2, :medium 5 and :high 8. A thread that isn't given one has that of the thread it is in, and a program's is :medium. Each adds its number to what those before it left: 9 8 7 6 5 3 2 0
set :order, []
define(:mine) { |n| sleep 1; set :order, get(:order) + [n] }
in_thread(priority: 0) { mine 0 }
in_thread(priority: :low) { mine 2 }
in_thread(priority: 3) { mine 3 }
in_thread { mine 5 }
in_thread(priority: 6) { mine 6 }
in_thread(priority: :high) { in_thread { mine 8 } }
in_thread(priority: 9) { mine 9 }
in_thread(priority: 7) { mine 7 }
sleep 2
puts get(:order)
