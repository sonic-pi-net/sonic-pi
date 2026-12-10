# Security

This covers Sonic Pi Plugin, which is made and sold by Sonic Pi Limited (company number 11286307, registered in
England and Wales).

## Reporting a vulnerability

Email <security@sonic-pi.net>. Please do not open a public issue, pull request or forum post for a vulnerability.

A useful report says:

- what is affected: the plugin's version, your system and your DAW
- what an attacker needs: you opening a crafted project, save, sound file or share link; access to your network; an
  account on your computer
- how to reproduce it, ideally with the smallest input that does
- whether you know of it being **actively exploited**. If so, put that in the subject line.

A hang from a crafted project or file is an ordinary bug: open an issue for it. Anything that corrupts memory, runs
code, or reads, writes or sends data it should not is a vulnerability: email it.

A vulnerability in a component the plugin contains is welcome at the same address. If you have already reported it to
the component's own maintainers, please say so.

## What happens next

- Your report is acknowledged, and you are told who is handling it.
- A confirmed vulnerability is fixed without undue delay in a new release of the plugin, free to everyone with a
  licence.
- Disclosure is coordinated: you tell us before you publish, and we tell you before we do. When the fix is out, an
  [advisory](https://github.com/sonic-pi-net/sonic-pi/security/advisories) says what the vulnerability was, which
  versions it affects, how severe it is and what to do. You are credited unless you ask otherwise.
- If a vulnerability in the plugin is being actively exploited, or an incident affects its security, it is reported to
  ENISA and the responsible national CSIRT within the time limits of the EU Cyber Resilience Act (Regulation (EU)
  2024/2847), and everyone with a licence is told by email what to do.

There is no bug bounty.

## What the plugin contains

Each release from 1.2 has a software bill of materials (SBOM) for every platform, as CycloneDX documents, listing the
plugin's components and their versions. They are with the plugin's
[releases](https://github.com/sonic-pi-net/sonic-pi/releases).
