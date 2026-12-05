#--
# This file is part of Sonic Pi: http://sonic-pi.net
# Full project source: https://github.com/sonic-pi-net/sonic-pi
# License: https://github.com/sonic-pi-net/sonic-pi/blob/main/LICENSE.md
#
# Copyright 2021 by Sam Aaron (http://sam.aaron.name).
# All rights reserved.
#
# Permission is granted for use, copying, modification, and
# distribution of modified versions of this work as long as this
# notice is included.
#++

require "open3"
require_relative "util"

module SonicPi
  module Daemon
    class ProcessBooter
      attr_reader :pid, :args, :cmd, :log
      def initialize(cmd, args, log_path, record_log=false, env=nil, mirror_log=true)
        @env = env
        @pid = nil
        @log_file = nil
        @args = args.map {|el| el.to_s}
        @cmd = cmd
        @log = ""
        @record_log = record_log
        # Whether to also echo this process's output into the shared daemon log.
        # SuperSonic and Spider are already surfaced live in the GUI (shm debug
        # ring / OSC), so mirroring them just doubles their own log files as noise.
        @mirror_log = mirror_log
        @log_path = log_path
        @shutdown_requested = false
        @log_tail_logged = false
        @log_tail_mutex = Mutex.new
        if log_path
          begin
            @log_file = File.open(log_path, 'a')
          rescue StandardError => e
            STDERR.puts "Unable to open log file #{log_path}"
            STDERR.puts e.inspect
            STDERR.puts "----\n\n"
            @log_file = nil
          end
        end

        begin
          boot
        rescue StandardError => e
          Util.log "Error: something went wrong booting process: #{cmd}, #{args}, #{log_path}"
          Util.log_error(e)
          @log_file.close if @log_file
        end
      end

      def inspect
        "<ProcessBooter - cmd: #{@cmd}, pid: #{@pid.inspect}, args: #{@args.inspect}>"
      end

      def enable_internal_log_recording!
        @record_log = true
      end

      def disable_internal_log_recording!
        @record_log = false
      end

      def boot
        Util.log "Process Booter - booting #{@cmd}"

        # Uncomment for debugging
        # Util.log "Process Booter - booting #{@cmd} with args #{@args.inspect}"
        # Util.log "#{@cmd} #{@args.join(' ')}"
        if @env
          @stdin, @stdout_and_err, @wait_thr = Open3.popen2e @env, @cmd, *@args
        else
          @stdin, @stdout_and_err, @wait_thr = Open3.popen2e @cmd, *@args
        end
        @pid = @wait_thr.pid
        # What the process reads from its stdin before anything else: the
        # engine's secret, for SuperSonic and for Spider. Closed after, so a
        # process that reads to the end of its stdin is not held; except for one
        # that stops when its stdin ends (@keep_stdin_open: SuperSonic), for which
        # closing it stops it (stop_by_closing_stdin). If the
        # daemon itself ends, however it ends, the system closes it, and the
        # process stops then too.
        @stdin.write(@stdin_line) if @stdin_line
        if @keep_stdin_open
          @stdin.flush
        else
          @stdin.close
        end
        if @log_file
          @io_thr = Thread.new do
            @stdout_and_err.each do |line|
              begin
                line = line.force_encoding("UTF-8")
                # Stamp here rather than in each child process so every
                # per-process log file shares the unified line format.
                @log_file << "#{Util.timestamp_for_log} #{line}"
                @log_file.flush
                @log << line if @record_log
                Util.log "[#{File.basename(@cmd, ".*")}] #{line}" if @mirror_log
              rescue IOError
                # don't attempt to write
              end
            end
            # EOF here means the process has exited. If we didn't ask it
            # to, surface its final output in the daemon log for triage -
            # for non-mirrored processes the failure would otherwise only
            # be visible in the process's own log file.
            unless @shutdown_requested
              log_tail_to_daemon_log
              @unexpected_exit_blk.call if @unexpected_exit_blk
            end
          end
        end
      end

      # Register a block to run when the process exits without kill having
      # been requested. Runs on this process's log-reader thread, after the
      # log tail has been surfaced. A booter rebooted from inside the block
      # gets a fresh log-reader thread, so the block fires again if the new
      # process also dies.
      def on_unexpected_exit(&blk)
        @unexpected_exit_blk = blk
      end

      # Append the tail of this process's own log file to the daemon log,
      # clearly labelled with the process name. Only needed for
      # non-mirrored processes - mirrored ones already have their output
      # in the daemon log. Idempotent, so it's safe to call from both the
      # unexpected-exit and failed-boot paths.
      def log_tail_to_daemon_log(num_lines=30)
        return if @mirror_log || !@log_path
        @log_tail_mutex.synchronize do
          return if @log_tail_logged
          @log_tail_logged = true
        end
        name = File.basename(@cmd, ".*")
        begin
          tail = File.readlines(@log_path).last(num_lines)
          Util.log "Last #{tail.size} lines of #{@log_path} for #{name}:"
          tail.each { |line| Util.log "[#{name}] #{line.chomp}" }
        rescue StandardError => e
          Util.log "Unable to read log file #{@log_path} for #{name}"
          Util.log_error(e)
        end
      end

      # How long a process has to stop after its stdin is closed, in seconds.
      STDIN_CLOSE_GRACE = 5
      def stdin_close_grace
        STDIN_CLOSE_GRACE
      end

      # A process that stops when its stdin ends (@keep_stdin_open) is stopped by closing it, and has
      # STDIN_CLOSE_GRACE seconds to finish: SuperSonic then shuts down as on /quit, closing its audio device. On
      # Windows it is the only way, as no TERM reaches a process there. kill goes on to TERM and KILL if the process
      # is still running.
      def stop_by_closing_stdin
        return unless @keep_stdin_open && @stdin && !@stdin.closed?
        name = File.basename(@cmd)
        Util.log "Closing #{name}'s stdin, so it shuts down by itself"
        @stdin.close
        deadline = Time.now + stdin_close_grace
        sleep 0.1 while process_running? && Time.now < deadline
        Util.log(process_running? ? "#{name} still running #{stdin_close_grace}s after its stdin closed" : "#{name} shut down after its stdin closed")
      end

      def process_running?
        return false unless @wait_thr
        @wait_thr.status
      end

      def wait
        begin
          @wait_thr.join if @wait_thr
        rescue Interrupt => e
          Util.log "Got interrupted waiting for #{@cmd} to complete"
        end
      end

      def kill
        @shutdown_requested = true
        if process_running? && @pid
          Util.log "Process Booter - killing #{@cmd} with pid #{@pid} and args #{@args.inspect}, wait_thr status: #{@wait_thr}, #{@wait_thr.status}"
          stop_by_closing_stdin

          if process_running? && Util.os != :windows
            begin
              Util.log "Sending TERM kill command to #{@pid.inspect}"
              Process.kill("TERM", @pid)
            rescue Errno::ESRCH
              Util.log "Unable to send TERM kill command to #{@pid.inspect} as it's no longer running"
            end

            countdown = 5

            while process_running? && countdown >= 0
              Util.log "Process #{@pid.inspect} still running, waiting for it to finish... [#{countdown}]"
              sleep 1
              countdown -= 1
            end
          end

          if process_running?

            # We're either running on Windows (which doesn't seem to
            # support SIGTERM) or we attempted to kill the process nicely,
            # but unfortunately that didn't work, so let's forcefully kill
            # it
            begin
              Util.log "Sending KILL kill command to #{@pid.inspect}"
              Process.kill("KILL", @pid)
            rescue Errno::ESRCH
              Util.log "Unable to send KILL kill command to #{@pid.inspect} as it's no longer running"
            end

            countdown = 5

            while process_running? && countdown >= 0
              Util.log "Process #{@pid.inspect} still running, waiting for it to finish... [#{countdown}]"
              sleep 1
              countdown -= 1
            end
          end

          if process_running?
            Util.log "Unable to terminate process #{@pid.inspect}"
          else
            Util.log "Process #{@pid.inspect} terminated"
          end
        else
          # @wait_thr is nil when boot itself failed (e.g. the binary doesn't
          # exist) - this log must not raise or it aborts the cleanup sweep.
          Util.log "Process Booter - no need to kill #{@cmd} with pid #{@pid} and args #{@args.inspect} - already terminated, wait_thr status: #{@wait_thr}, #{@wait_thr ? @wait_thr.status : 'never spawned'}"
        end


        unless @pid
          Util.log "Process Booter - Unfortunately we don't have a @pid for  #{@cmd} with args #{@args.inspect}. wait_thr: #{@wait_thr}"
        end

        @io_thr.kill if @io_thr
        @log_file.close if @log_file

      end
    end
  end
end
