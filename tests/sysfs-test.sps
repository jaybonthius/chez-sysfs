(import (chezscheme) (test) (host) (sysfs))

(define fixture (make-sysfs "tests/fixtures/sys"))
(define synthetic (make-sysfs "tests/fixtures/synthetic"))
(define machine (make-sysfs))

(define (chip fs name device)
  (find (lambda (c) (and (string=? (hwmon-chip-name c) name) (equal? (hwmon-chip-device c) device)))
        (sysfs-hwmon-chips fs)))

(define (sensor c kind index)
  (find (lambda (s) (and (eq? (hwmon-sensor-kind s) kind) (= (hwmon-sensor-index s) index))) (hwmon-chip-sensors c)))

(define (named name items name-of) (find (lambda (x) (equal? (name-of x) name)) items))

(test "chips are named by their name file and their device, never by the kernel's number"
  (let ([chips (sysfs-hwmon-chips fixture)])
    (check-equal? '("acpitz" "nvme" "nvme" "k10temp" "iwlwifi_1" "amdgpu") (map hwmon-chip-name chips))
    (check-equal? '("thermal_zone0" "nvme0" "nvme1" "0000:00:18.3" "thermal_zone1" "0000:c5:00.0")
      (map hwmon-chip-device chips))))

(test "a temperature with its label, in degrees"
  (let ([tctl (sensor (chip fixture "k10temp" "0000:00:18.3") (sensor-kind temperature) 1)])
    (check-equal? "Tctl" (hwmon-sensor-label tctl))
    (check-equal? "temp1" (hwmon-sensor-name tctl))
    (check-equal? (list (sensor-attribute input)) (hwmon-sensor-attributes tctl))
    (check-equal? 88625/1000 (hwmon-sensor-value fixture tctl (sensor-attribute input)))
    (check-equal? #f (hwmon-sensor-value fixture tctl (sensor-attribute crit)))))

(test "frequency in hertz, voltage in volts and power in watts"
  (let ([gpu (chip fixture "amdgpu" "0000:c5:00.0")])
    (check-equal? 800000000 (hwmon-sensor-value fixture (sensor gpu (sensor-kind frequency) 1) (sensor-attribute input)))
    (check-equal? 1297/1000 (hwmon-sensor-value fixture (sensor gpu (sensor-kind voltage) 0) (sensor-attribute input)))
    (check-equal? 27041/1000
      (hwmon-sensor-value fixture (sensor gpu (sensor-kind power) 1) (sensor-attribute average)))))

(test "limits and alarms are read with the value"
  (let ([composite (sensor (chip fixture "nvme" "nvme0") (sensor-kind temperature) 1)])
    (check-equal? "Composite" (hwmon-sensor-label composite))
    (check-equal? (list (sensor-attribute input) (sensor-attribute max) (sensor-attribute min) (sensor-attribute crit)
                        (sensor-attribute alarm))
      (hwmon-sensor-attributes composite))
    (check-equal? 8485/100 (hwmon-sensor-value fixture composite (sensor-attribute crit)))
    (check-equal? 0 (hwmon-sensor-value fixture composite (sensor-attribute alarm)))))

(test "a fan in rpm, a PWM output's 0-255 value, and a low critical limit"
  (let ([it87 (chip synthetic "it87" #f)])
    (check-equal? 1200 (hwmon-sensor-value synthetic (sensor it87 (sensor-kind fan) 1) (sensor-attribute input)))
    (check-equal? 300 (hwmon-sensor-value synthetic (sensor it87 (sensor-kind fan) 1) (sensor-attribute min)))
    (check-equal? 128 (hwmon-sensor-value synthetic (sensor it87 (sensor-kind pwm) 1) (sensor-attribute input)))
    (check-equal? "pwm1" (hwmon-sensor-name (sensor it87 (sensor-kind pwm) 1)))
    (check-equal? "in0" (hwmon-sensor-name (sensor (chip fixture "amdgpu" "0000:c5:00.0") (sensor-kind voltage) 0)))
    (check-equal? 5 (hwmon-sensor-value synthetic (sensor it87 (sensor-kind temperature) 1) (sensor-attribute lcrit)))))

(test "a read that fails with EIO or ENODATA is no value, as a missing file is, so the other sensors still read"
  (check-equal? (errno-kind absent) (host-errno-kind 5))
  (check-equal? (errno-kind absent) (host-errno-kind 61))
  (let ([broken (chip synthetic "broken" #f)])
    (check-equal? #f (hwmon-sensor-value synthetic (sensor broken (sensor-kind temperature) 1) (sensor-attribute input)))
    (check-equal? 30 (hwmon-sensor-value synthetic (sensor broken (sensor-kind temperature) 2) (sensor-attribute input)))))

(test "on this machine every chip is listed once, and every input reads a number or #f"
  (let ([chips (sysfs-hwmon-chips machine)])
    (check-equal? (length (directory-list "/sys/class/hwmon")) (length chips))
    (for-each
      (lambda (c)
        (for-each
          (lambda (s)
            (when (memq (sensor-attribute input) (hwmon-sensor-attributes s))
              (let ([v (hwmon-sensor-value machine s (sensor-attribute input))])
                (check (or (not v) (real? v))))))
          (hwmon-chip-sensors c)))
      chips)))

(test "processor frequencies in hertz, the online processors and their cores"
  (let ([cpu0 (car (sysfs-cpu-frequencies fixture))])
    (check-equal? 0 (cpu-frequency-cpu cpu0))
    (check-equal? 2196123000 (cpu-frequency-current cpu0))
    (check-equal? 400000000 (cpu-frequency-minimum cpu0))
    (check-equal? 5263000000 (cpu-frequency-maximum cpu0))
    (check-equal? "powersave" (cpu-frequency-governor cpu0))
    (check-equal? "amd-pstate-epp" (cpu-frequency-driver cpu0)))
  (check-equal? (iota 16) (sysfs-cpu-online fixture))
  (check-equal? (iota 16) (map cpu-frequency-cpu (sysfs-cpu-frequencies fixture)))
  (let ([topology (sysfs-cpu-topology fixture)])
    (check-equal? 16 (length topology))
    (check-equal? 0 (cpu-topology-package (car topology)))))

(test "a card is card<N>, its connectors are not, and any driver's attribute reads as a number or text"
  (let ([cards (sysfs-drm-cards fixture)])
    (check-equal? '("card0") (map drm-card-name cards))
    (check-equal? "amdgpu" (drm-card-driver (car cards)))
    (check-equal? "0000:c5:00.0" (drm-card-device (car cards)))
    (check-equal? 0 (drm-card-attribute fixture (car cards) "gpu_busy_percent"))
    (check (positive? (drm-card-attribute fixture (car cards) "mem_info_vram_total")))
    (check-equal? #f (drm-card-attribute fixture (car cards) "gt_cur_freq_mhz"))
    (check-raises assertion-violation? (drm-card-attribute fixture (car cards) "../uevent"))))

(test "network interfaces: virtual ones, kinds and speeds"
  (let ([interfaces (sysfs-net-interfaces fixture)])
    (define (interface name) (named name interfaces net-interface-name))
    (let ([wired (interface "enp2s0")])
      (check-equal? #f (net-interface-virtual? wired))
      (check-equal? 1000000000 (net-interface-speed wired))
      (check-equal? "up" (net-interface-operstate wired))
      (check-equal? 1500 (net-interface-mtu wired))
      (check-equal? "58:47:ca:75:b1:8b" (net-interface-address wired)))
    (check-equal? '(#f "wlan") (list (net-interface-speed (interface "wlp3s0")) (net-interface-kind (interface "wlp3s0"))))
    (check-equal? '(#t #f) (list (net-interface-virtual? (interface "veth01b5e61")) (net-interface-kind (interface "veth01b5e61"))))
    (check-equal? "bridge" (net-interface-kind (interface "br-0323da22e6a4")))
    (check-equal? '(#t #f) (list (net-interface-virtual? (interface "tailscale0")) (net-interface-speed (interface "tailscale0"))))
    (check (net-interface-virtual? (interface "lo")))))

(test "a battery's energy in joules, power in watts, voltage in volts and capacity as a ratio"
  (let ([battery (named "BAT0" (sysfs-power-supplies synthetic) power-supply-name)])
    (check-equal? 144000 (power-supply-energy-now battery))
    (check-equal? 10 (power-supply-power-now battery))
    (check-equal? 12 (power-supply-voltage-now battery))
    (check-equal? 4/5 (power-supply-capacity battery))
    (check-equal? "Discharging" (power-supply-status battery))
    (check-equal? 42 (power-supply-cycle-count battery))
    (check-equal? "Example Cell" (power-supply-model battery))
    (check-equal? #f (power-supply-charge-now battery))))

(test "on this machine no battery is listed"
  (check-equal? #f (exists (lambda (s) (equal? (power-supply-type s) "Battery")) (sysfs-power-supplies machine))))

(test "the disk's size in bytes and whether it rotates"
  (let ([disk (named "nvme0n1" (sysfs-block-devices fixture) block-device-name)])
    (check-equal? (* 3907029168 512) (block-device-size disk))
    (check-equal? #f (block-device-rotational? disk))
    (check-equal? #f (block-device-removable? disk))
    (check-equal? "Samsung SSD 990 PRO 2TB" (block-device-model disk))))

(test "seconds left are energy over power, and plugged comes from a mains supply, else the battery's status"
  (let* ([supplies (sysfs-power-supplies synthetic)]
         [bat0 (named "BAT0" supplies power-supply-name)]
         [bat1 (named "BAT1" supplies power-supply-name)]
         [bat2 (named "BAT2" supplies power-supply-name)])
    (check-equal? 14400.0 (power-supply-seconds-left bat0))
    (check-equal? (plugged-state plugged) (power-supply-plugged supplies bat0))
    (check-equal? (plugged-state unplugged) (power-supply-plugged (list bat0) bat0))
    (check-equal? (plugged-state plugged) (power-supply-plugged (list bat1) bat1))
    (check-equal? (plugged-state unknown) (power-supply-plugged (list bat2) bat2))
    (check-equal? #f (power-supply-seconds-left bat2))))

(test "a battery that reports charge gives coulombs, and its seconds left are charge over current"
  (let ([bat1 (named "BAT1" (sysfs-power-supplies synthetic) power-supply-name)])
    (check-equal? 7200 (power-supply-charge-now bat1))
    (check-equal? 9000 (power-supply-charge-full bat1))
    (check-equal? 1 (power-supply-current-now bat1))
    (check-equal? 7200.0 (power-supply-seconds-left bat1))))

(test "a handle reads under its root, which must be a directory"
  (check-equal? "/sys" (sysfs-root machine))
  (check-raises assertion-violation? (make-sysfs "tests/fixtures/missing"))
  (check-raises assertion-violation? (hwmon-sensor-value fixture 'sensor (sensor-attribute input))))

(test "on this machine every interface reads, and one whose speed read is refused, as lo's is, has no speed"
  (let ([interfaces (sysfs-net-interfaces machine)])
    (check-equal? (length (directory-list "/sys/class/net")) (length interfaces))
    (check-equal? #f (net-interface-speed (named "lo" interfaces net-interface-name)))))
