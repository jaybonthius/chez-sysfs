# Fixtures

Each folder is laid out as `/sys` is, symbolic links included.

- `sys/`: copied from a Linux 6.8 x86-64 machine, unedited: its six hardware-monitor chips (`acpitz`, two `nvme`, `k10temp`, `iwlwifi_1`, `amdgpu`), the processors' frequency and topology files, the `amdgpu` card and its connectors, the disk `nvme0n1`, and six network interfaces (`lo`, `enp2s0`, `wlp3s0`, a Docker `veth`, a Docker bridge and `tailscale0`). A file whose read the kernel refused, such as `wlp3s0/speed`, is absent.
- `synthetic/`: written by hand from Linux's documentation (`Documentation/ABI/testing/sysfs-class-power`, `Documentation/hwmon/sysfs-interface.rst`), for what the machine lacks: a mains supply `AC0`; batteries reporting energy (`BAT0`), charge (`BAT1`) and no status (`BAT2`); a chip with a fan, a PWM output and a low critical limit (`hwmon0`); and a chip whose first temperature's file is a link to nothing (`hwmon1`).
