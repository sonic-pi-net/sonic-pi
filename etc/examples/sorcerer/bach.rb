# Bach Minuet in G
#
# Coded by Robin Newman

use_synth_defaults release: 1, amp: 0.7, cutoff: 90
use_synth :beep

## Each section of the minuet is repeated
2.times do

  ## First start a thread for the first 8 bars of the bass left hand part
  in_thread do
    play_chord [55,59]#b1
    sleep 2
    play_pattern_timed [57],[1]
    play_pattern_timed [59],[3] #b2
    play_pattern_timed [60],[3] #b3
    play_pattern_timed [59],[3] #b4
    play_pattern_timed [57],[3] #b5
    play_pattern_timed [55],[3] #b6
    play_pattern_timed [62,59,55],[1] #b7
    play_pattern_timed [62],[1] #b8
    play_pattern_timed [50,60,59,57],[0.5]
  end

  ## Play concurrently the first 8 bars of the right hand part
  play_pattern_timed [74],[1]#b1
  play_pattern_timed [67,69,71,72],[0.5]
  play_pattern_timed [74,67,67],[1]#b2
  play_pattern_timed [76],[1]#b3
  play_pattern_timed [72,74,76,78],[0.5]
  play_pattern_timed [79,67,67],[1]#b4
  play_pattern_timed [72],[1] #b5
  play_pattern_timed [74,72,71,69],[0.5]
  play_pattern_timed [71],[1] #b6
  play_pattern_timed [72,71,69,67],[0.5]
  play_pattern_timed [66],[1] #b7
  play_pattern_timed [67,69,71,67],[0.5]
  play_pattern_timed [71,69],[1,2] #b8

  ## Start a new thread for bars 9-16 of the left hand part
  in_thread do
    play_chord [55,59]#b9=b1
    sleep 2
    play 57
    sleep 1
    play_pattern_timed [55,59,55],[1] #b10
    play_pattern_timed [60],[3] #b11=b3
    play_pattern_timed [59,60,59,57,5],[1,0.5,0.5,0.5,0.5] #b12=b4]
    play_pattern_timed [57,54],[2,1] #b13
    play_pattern_timed [55,59],[2,1] #b14
    play_pattern_timed [60,62,50],[1] #b15
    play_pattern_timed [55,43],[2,1] #b16
  end

  ## Play concurrently bars 9-16 of the right hand part the first six
  ## bars repeat bars 1-6
  play_pattern_timed [74],[1]#b9 = b1
  play_pattern_timed [67,69,71,72],[0.5]
  play_pattern_timed [74,67,67],[1]#b10=b2
  play_pattern_timed [76],[1]#b11=b3
  play_pattern_timed [72,74,76,78],[0.5]
  play_pattern_timed [79,67,67],[1]#b12=b4
  play_pattern_timed [72],[1] #b13=b5
  play_pattern_timed [74,72,71,69],[0.5]
  play_pattern_timed [71],[1] #b14=b6
  play_pattern_timed [72,71,69,67],[0.5]
  play_pattern_timed [69],[1] #b15
  play_pattern_timed [71,69,67,66],[0.5]
  play_pattern_timed [67],[3] #b16
end


## ==========second section starts here======
## The second section is also repeated
2.times do

  ## Start a thread for bars 17-24 of the left hand part
  in_thread do
    play_pattern_timed [55],[3] #b17
    play_pattern_timed [54],[3] #b18
    play_pattern_timed [52,54,52],[1] #b19
    play_pattern_timed [57,45],[2,1] #b20
    play_pattern_timed [57],[3] #b21
    play_pattern_timed [59,62,61],[1] #b22
    play_pattern_timed [62,54,57],[1] #b23
    play_pattern_timed [62,50,60],[1] #b24
  end

  ## Play bars 17 to 24 of the right hand concurrently with the left
  ## hand thread
  play_pattern_timed [83],[1] #b17
  play_pattern_timed [79,81,83,79],[0.5]
  play_pattern_timed [81],[1] #b18
  play_pattern_timed [74,76,78,74],[0.5]
  play_pattern_timed [79],[1] #b19
  play_pattern_timed [76,78,79,74],[0.5]
  play_pattern_timed [73,71,73,69],[1,0.5,0.5,1] #b20
  play_pattern_timed [69,71,73,74,76,78],[0.5] #b21
  play_pattern_timed [79,78,76],[1] #b22
  play_pattern_timed [78,69,73],[1] #b23
  play 74 #b24
  sleep 3

  ## Start a new thread for bars 25-32 of the left hand part
  in_thread do
    play_pattern_timed [59,62,59],[1] #b25
    play_pattern_timed [60,64,60],[1] #b26
    play_pattern_timed [59,57,55],[1] #b27
    play 62 #b28
    sleep 3 #includes a rest
    play_pattern_timed [50,54],[2,1] #b29
    play_pattern_timed [52,55,54],[1] #b30
    play_pattern_timed [55,47,50],[1] #b31
    play_pattern_timed [55,50,43],[1] #b32
  end

  ## Play bars 25-32 of the right hand part concurrently with the left
  ## hand thread
  play_pattern_timed [74,67,66,67],[1,0.5,0.5,1] #b25
  play_pattern_timed [76,67,66,67],[1,0.5,0.5,1] #b26
  play_pattern_timed [74,72,71],[1] #b27
  play_pattern_timed [69,67,66,67,69],[0.5,0.5,0.5,0.5,1] #b28
  play_pattern_timed [62,64,66,67,69,71],[0.5] #b29
  play_pattern_timed [72,71,69],[1] #b30
  play_pattern_timed [71,74,67,66],[0.5,0.5,1,1] #b31
  play_chord [67,59] #b32
  sleep 3
end
