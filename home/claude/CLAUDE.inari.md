
## inari

- A server others depend on. Never reboot it; that is the user's job.
- No password-less `sudo`. What needs root is prepared and handed to the
  user, or goes through the deployment from the thinkpad.
- Check `/proc/mdstat` before anything that touches disks or the boot
  loader: the mirror has run on one disk before, and a switch then fails at
  the boot loader step.
- Disk space: store paths are hard-linked, sizes of single paths mislead.
  Real space goes to build directories under `~/dev`, `/tmp` and `~/.claude`.
