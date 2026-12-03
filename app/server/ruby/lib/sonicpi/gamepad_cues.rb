#--
# This file is part of Sonic Pi: http://sonic-pi.net
# Full project source: https://github.com/sonic-pi-net/sonic-pi
# License: https://github.com/sonic-pi-net/sonic-pi/blob/main/LICENSE.md
#
# Copyright 2026 by Sam Aaron (http://sam.aaron.name).
# All rights reserved.
#
# Permission is granted for use, copying, modification, and
# distribution of modified versions of this work as long as this
# notice is included.
#++

# What a game controller's message is to a program: its cues.
#
# Clockwork says what a controller did, and which controllers there are:
#
#   /clockwork/gamepad/in/button   <pad> <button> <pressed> <value> <edge> [when]
#   /clockwork/gamepad/in/axis     <pad> <axis> <value> [when]
#   /clockwork/gamepad/devices     <n> [name enabled]*
#
# This file is the only place that turns those into the cues a program syncs on:
#
#   /gamepad:<pad>/button/<name>        [pressed, value]  every change
#   /gamepad:<pad>/button/<name>/down   [value]           the press
#   /gamepad:<pad>/button/<name>/up     [value]           the release
#   /gamepad:<pad>/axis/<name>          [value]           a stick moving (-1..1, up and right positive)
#   /gamepad/devices                    [name, ...]       a controller connecting or leaving
#
# The press and the release are Clockwork's to say: the edge is 1 for a press, -1 for a release and 0 for a change in
# a button that stays as it was (a trigger squeezed further). So nothing is remembered here, and there is no table of
# held buttons to go stale when a controller is unplugged.
#
# Plain Ruby on purpose, with nothing required: Sonic Pi's own runtimes are not all MRI, and each of them runs this
# file as it is.

module SonicPi
  module GamepadCues
    BUTTON  = "/clockwork/gamepad/in/button"
    AXIS    = "/clockwork/gamepad/in/axis"
    DEVICES = "/clockwork/gamepad/devices"
    # the cue the devices message becomes: Sonic Pi's own name for it, as "/gamepad:<pad>/…" is for what a pad does
    DEVICES_CUE = "/gamepad/devices"

    # The cues for one message from Clockwork, as [[path, args], ...] in the order they are to be cued. None for a
    # message that names no cue: an answer to a question (devices.reply), one cut short, anything that is not a
    # controller's.
    def self.from(address, args)
      if address == BUTTON
        return [] if args.length < 5
        pad, button, pressed, value, edge = args
        base = "/gamepad:#{pad}/button/#{button}"
        cues = [[base, [pressed, value]]]
        cues << ["#{base}/down", [value]] if edge == 1
        cues << ["#{base}/up", [value]] if edge == -1
        cues
      elsif address == AXIS
        return [] if args.length < 3
        pad, axis, value = args
        [["/gamepad:#{pad}/axis/#{axis}", [value]]]
      elsif address == DEVICES
        names = []
        devices(args).each { |pad| names << pad[0] }
        [[DEVICES_CUE, names]]
      else
        []
      end
    end

    # The controllers in a devices message or its reply, as [[name, enabled], ...]: enabled is 1 for one the program
    # hears and 0 for one that is muted. A row cut short is left out.
    def self.devices(args)
      pads = []
      i = 1
      while i + 1 < args.length
        pads << [args[i].to_s, args[i + 1].to_i]
        i += 2
      end
      pads
    end
  end
end
