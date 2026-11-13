# State

Open findings and decisions for this machine's config. Each entry is dated and
names what produced it; it records what was seen then, not how things are now.
Remove an entry when it is settled.

## Leftover kernel module folders (seen 2026-11-13)

`/usr/lib/modules/` held six folders while the installed kernel package was
`linux 7.3.4.arch1-1` and the running kernel was still `7.2.14-arch1-1` (not
yet rebooted after a `pacman -Syu`). Only the 7.3.4 folder belongs to the
installed kernel. Source: `pacman -Qo` and `du -sh` on each folder.

| Folder | Owner (`pacman -Qo`) | Size | Holds |
|---|---|---|---|
| `6.8.9-arch1-2` | no package | 60K | `updates/` |
| `6.10.2-arch1-1` | no package | 32K | `modules.*` index files |
| `6.10.4-arch2-1` | no package | 8K | `modules.weakdep` |
| `6.10.5-arch1-1` | no package | 8K | `modules.weakdep` |
| `7.1.11-arch1-1` | `tp_smapi 0.45-98` | 44K | `extramodules/` |
| `7.3.4-arch1-1` | `linux`, `linux-headers` 7.3.4.arch1-1 | 536M | the kernel's modules |

- The four unowned folders are small leftovers of removed kernels. Not looked
  into: what left them behind (`updates/` in 6.8.9 suggests an out-of-tree
  module build, unverified). Removing them needs root and is not done.
- `tp_smapi 0.45-98` installs its module for kernel 7.1.11, two kernels behind
  the installed 7.3.4, so its module cannot load on the installed kernel.
  Unverified: whether this machine still uses tp_smapi (ThinkPad battery
  thresholds) and whether a rebuilt package exists.

## Memory guards (2026-11-13)

- Live since `63ba5a0`: `bin/memguard` runs a command in its own cgroup
  (throttled at 4G, killed at 5G, 2G swap). Unverified: whether 5G is enough
  for a cold Rust build; only a warm `just quick` ran under it.
- zram: `bin/memguard-setup` prints the root commands. On 2026-11-13 the
  package and both `/etc` files were installed; the zram device waited for a
  reboot, because the upgrade replaced the kernel and the running kernel's
  modules were gone (`Timed out waiting for device /dev/zram0`).
- `vm.swappiness` was 10 before `99-zram.conf` (kernel default is 60), so some
  other file sets it. Not traced: `grep -r swappiness /etc/sysctl.d /usr/lib/sysctl.d`.
- systemd-oomd: tried on paper, dropped the same day. It chooses its own
  victim among the session's cgroups; on 2026-11-13 the largest was a terminal
  tab at 7.9 GiB (an agent session), against a 4-5 GiB build scope. To revisit
  only with a test of which cgroup dies, and `ManagedOOMPreference=avoid` on
  niri, the shell and the terminal.
