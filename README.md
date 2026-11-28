# chez-sysfs

Linux's `/sys` for Chez Scheme 10.4.1: hardware-monitor sensors with their limits, processor frequencies, graphics cards, power supplies, block devices and network interfaces, in base units. A handle holds only the root it reads, so a program reads a copied tree as easily as the machine's own, and the library keeps no state. It needs [chez-host](https://github.com/jaybonthius/chez-host) and no C of its own.

```scheme
(import (chezscheme) (sysfs))

(define fs (make-sysfs))
(for-each
  (lambda (chip)
    (for-each
      (lambda (s)
        (printf "~a ~a ~a: ~a\n" (hwmon-chip-name chip) (hwmon-chip-device chip) (hwmon-sensor-label s)
          (hwmon-sensor-value fs s (sensor-attribute input))))
      (hwmon-chip-sensors chip)))
  (sysfs-hwmon-chips fs))
```

A reader returns `#f` for a file that is absent or that the kernel answers with no value, as a chip does at times; one that is refused raises `&i/o-file-protection`, any other failure `&i/o-filename`, and a bad argument `&assertion`. Some reads ask the device itself, such as an NVMe drive's temperature, so a program that must not wait reads on another thread; each read lets other threads collect while it waits.

| Form | What it reads and returns |
|---|---|
| `(make-sysfs)`, `(make-sysfs root)`, `sysfs?`, `sysfs-root` | a handle on `/sys`, or on `root`, which must name a directory |
| `(sysfs-hwmon-chips fs)` | each `class/hwmon/hwmonN`: `hwmon-chip-name` (its `name` file), `-device` (the last part of its `device` link, or `#f`), `-path` and `-sensors`. Two chips may share a name, so a chip is told apart by its name and device, never by its number |
| `hwmon-sensor-kind`, `-index`, `-name`, `-label`, `-attributes` | a sensor's kind, `(sensor-kind temperature)` and `voltage`, `current`, `power`, `energy`, `fan`, `humidity`, `pwm`, `frequency`; its number; its files' stem and number, such as `"temp1"`; its `_label` text or `#f`; and the `(sensor-attribute input)` and `average`, `max`, `min`, `crit`, `lcrit`, `alarm`, `highest`, `lowest` files it has |
| `(hwmon-sensor-value fs sensor attribute)` | the attribute in the kind's base unit: degrees Celsius, volts and amperes from thousandths, watts and joules from millionths, fans in rpm, frequency in hertz, humidity as a ratio, PWM as the file's 0-255; an alarm 0 or 1; `#f` when absent or unreadable |
| `(sysfs-cpu-online fs)` | the online processors' numbers |
| `(sysfs-cpu-frequencies fs)` | `cpu-frequency-cpu`, `-current`, `-minimum`, `-maximum` in hertz, `-governor`, `-driver`, for each processor with `cpufreq` |
| `(sysfs-cpu-topology fs)` | `cpu-topology-cpu`, `-core`, `-package` |
| `(sysfs-drm-cards fs)` | each `card<N>`, not its connectors: `drm-card-name`, `-driver` (`"amdgpu"`), `-device` (the PCI slot) |
| `(drm-card-attribute fs card name)` | the card's `device/<name>` file as a number, or as text when it is not one, or `#f`: any driver's file, such as amdgpu's `gpu_busy_percent` or Intel's `gt_cur_freq_mhz` |
| `(sysfs-power-supplies fs)` | each `class/power_supply/*`: `power-supply-name`, `-type`, `-status`, `-online`, `-capacity` (a ratio), `-energy-now`, `-energy-full`, `-energy-full-design` (joules), `-power-now` (watts), `-voltage-now` (volts), `-current-now` (amperes), `-charge-now`, `-charge-full` (coulombs), `-time-to-empty` (the file's value), `-cycle-count`, `-technology`, `-model`; `#f` where the supply has no such file |
| `(power-supply-seconds-left battery)` | energy over power, else charge over current, else the kernel's estimate, as a flonum; `#f` with none of them or no draw |
| `(power-supply-plugged supplies battery)` | `(plugged-state plugged)`, `unplugged` or `unknown`: from a supply of type `Mains` when there is one, else from the battery's status |
| `(sysfs-block-devices fs)` | each `block/*`: `block-device-name`, `-size` (bytes), `-rotational?`, `-removable?`, `-model` |
| `(sysfs-net-interfaces fs)` | each `class/net/*`: `net-interface-name`, `-kind` (the `DEVTYPE`, such as `"bridge"` or `"wlan"`, or `#f`), `-virtual?` (no device behind it), `-operstate`, `-speed` (bits per second, or `#f` when unknown), `-mtu`, `-address` |

## Building and testing

```sh
make SCHEME=/path/to/chez-10.4.1/scheme deps build
make SCHEME=/path/to/chez-10.4.1/scheme test
```

The tests read trees copied from a machine into `tests/fixtures/`, and the machine itself. They need [chez-host](https://github.com/jaybonthius/chez-host) and [chez-test](https://github.com/jaybonthius/chez-test), found beside this library or at `HOST_DIR` and `TEST_DIR`. Programs import `(sysfs)` with `--libdirs /path/to/chez-sysfs/src::/path/to/chez-sysfs/build/obj/src` and chez-host's directories. `CAP` prefixes every build and test process.
