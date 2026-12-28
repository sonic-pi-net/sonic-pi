# expected: by hand
# a priority: that is no whole number from 0 to 9, and none of the three names, is an error that says what it can be
[10, -1, 5.5, :highest, "high"].each do |x|
  begin
    in_thread(priority: x) { puts "no" }
  rescue ArgumentError => e
    puts e.message
  end
  begin
    live_loop(:l, priority: x) { puts "no"; sleep 1 }
  rescue ArgumentError => e
    puts e.message
  end
end
in_thread(priority: nil) { puts "none given" }
