(library (sysfs)
  (export
    ;; Handles
    make-sysfs sysfs? sysfs-root

    ;; Hardware monitors
    sysfs-hwmon-chips hwmon-chip? hwmon-chip-name hwmon-chip-device hwmon-chip-path hwmon-chip-sensors
    hwmon-sensor? hwmon-sensor-kind hwmon-sensor-index hwmon-sensor-name hwmon-sensor-label hwmon-sensor-attributes
    hwmon-sensor-value sensor-kind sensor-attribute

    ;; Processors
    sysfs-cpu-online
    sysfs-cpu-frequencies cpu-frequency? cpu-frequency-cpu cpu-frequency-current cpu-frequency-minimum
    cpu-frequency-maximum cpu-frequency-governor cpu-frequency-driver
    sysfs-cpu-topology cpu-topology? cpu-topology-cpu cpu-topology-core cpu-topology-package

    ;; Graphics
    sysfs-drm-cards drm-card? drm-card-name drm-card-driver drm-card-device drm-card-attribute

    ;; Power supplies
    sysfs-power-supplies power-supply? power-supply-name power-supply-type power-supply-status
    power-supply-online power-supply-capacity power-supply-energy-now power-supply-energy-full
    power-supply-energy-full-design power-supply-power-now power-supply-voltage-now power-supply-current-now
    power-supply-charge-now power-supply-charge-full power-supply-time-to-empty power-supply-cycle-count
    power-supply-technology power-supply-model
    power-supply-seconds-left power-supply-plugged plugged-state

    ;; Block devices and network interfaces
    sysfs-block-devices block-device? block-device-name block-device-size block-device-rotational?
    block-device-removable? block-device-model
    sysfs-net-interfaces net-interface? net-interface-name net-interface-kind net-interface-virtual?
    net-interface-operstate net-interface-speed net-interface-mtu net-interface-address)
  (import (chezscheme) (host))

  (define-record-type (sysfs new-sysfs sysfs?)
    (sealed #t)
    (fields root))

  (define make-sysfs
    (case-lambda
      [() (make-sysfs "/sys")]
      [(root)
       (unless (and (string? root) (file-directory? root))
         (assertion-violation 'make-sysfs "not the path of a directory" root))
       (new-sysfs root)]))

  (define (check-sysfs who fs)
    (unless (sysfs? fs) (assertion-violation who "not a sysfs handle" fs)))

  (define (join . parts)
    (fold-left (lambda (path part) (string-append path "/" part)) (car parts) (cdr parts)))

  (define (full fs relative) (join (sysfs-root fs) relative))

  (define (entries fs relative)
    (let ([folder (full fs relative)])
      (if (file-directory? folder) (sort string<? (directory-list folder)) '())))

  (define (trim s)
    (let loop ([start 0] [end (string-length s)])
      (cond
        [(and (fx< start end) (char-whitespace? (string-ref s start))) (loop (fx+ start 1) end)]
        [(and (fx< start end) (char-whitespace? (string-ref s (fx- end 1)))) (loop start (fx- end 1))]
        [else (substring s start end)])))

  (define (text fs relative)
    (let ([t (host-read-file (full fs relative))])
      (and t (trim t))))

  (define (number fs relative)
    (let ([t (text fs relative)])
      (and t (string->number t 10))))

  (define (scaled n factor) (and n (* n factor)))

  (define (link-last fs relative)
    (let ([target (host-read-link (full fs relative))])
      (and target (path-last target))))

  (define (split s c)
    (let loop ([i 0] [start 0] [acc '()])
      (cond
        [(fx= i (string-length s)) (reverse (cons (substring s start i) acc))]
        [(char=? (string-ref s i) c) (loop (fx+ i 1) (fx+ i 1) (cons (substring s start i) acc))]
        [else (loop (fx+ i 1) start acc)])))

  (define (contains? s part)
    (let ([n (string-length s)] [m (string-length part)])
      (let loop ([i 0])
        (and (fx<= (fx+ i m) n)
             (or (string=? part (substring s i (fx+ i m))) (loop (fx+ i 1)))))))

  (define (digits? s) (and (fx> (string-length s) 0) (for-all char-numeric? (string->list s))))

  ;; Hardware monitors

  (define-enumeration sensor-kind (temperature voltage current power energy fan humidity pwm frequency) sensor-kinds)

  (define-enumeration sensor-attribute (input average max min crit lcrit alarm highest lowest) sensor-attributes)

  (define stems
    '(("temp" . temperature) ("in" . voltage) ("curr" . current) ("power" . power) ("energy" . energy)
      ("fan" . fan) ("humidity" . humidity) ("pwm" . pwm) ("freq" . frequency)))

  (define-record-type hwmon-chip
    (sealed #t)
    (fields name device path sensors))

  (define-record-type hwmon-sensor
    (sealed #t)
    (fields kind index label attributes chip-path))

  ;; "temp1_input" is the stem temp, the index 1 and the attribute input;
  ;; a file with no suffix, such as pwm1, is the sensor's value.
  (define (sensor-file name)
    (exists
      (lambda (stem)
        (let ([prefix (car stem)])
          (and (fx> (string-length name) (string-length prefix))
               (string=? prefix (substring name 0 (string-length prefix)))
               (let* ([rest (substring name (string-length prefix) (string-length name))]
                      [parts (split rest #\_)]
                      [suffix (if (null? (cdr parts)) "input" (apply string-append (cdr parts)))])
                 (and (digits? (car parts)) (fx<= (length parts) 2)
                      (list (cdr stem) (string->number (car parts)) suffix))))))
      stems))

  (define (stem-of kind) (car (find (lambda (stem) (eq? (cdr stem) kind)) stems)))

  (define (hwmon-sensor-name sensor)
    (unless (hwmon-sensor? sensor) (assertion-violation 'hwmon-sensor-name "not a hwmon sensor" sensor))
    (format "~a~a" (stem-of (hwmon-sensor-kind sensor)) (hwmon-sensor-index sensor)))

  (define (chip-sensors fs relative)
    (let ([found (filter values (map sensor-file (entries fs relative)))])
      (let loop ([found found] [sensors '()])
        (if (null? found)
            (list-sort (lambda (a b)
                         (or (string<? (symbol->string (hwmon-sensor-kind a)) (symbol->string (hwmon-sensor-kind b)))
                             (and (eq? (hwmon-sensor-kind a) (hwmon-sensor-kind b))
                                  (< (hwmon-sensor-index a) (hwmon-sensor-index b)))))
                       sensors)
            (let* ([kind (caar found)] [index (cadar found)]
                   [same (filter (lambda (f) (and (eq? (car f) kind) (= (cadr f) index))) found)]
                   [suffixes (map caddr same)]
                   [attributes (filter (lambda (a) (member (symbol->string a) suffixes))
                                       (enum-set->list (enum-set-universe (sensor-attributes))))])
              (loop (remp (lambda (f) (memq f same)) found)
                    (if (null? attributes)
                        sensors
                        (cons (make-hwmon-sensor kind index
                                (and (member "label" suffixes)
                                     (text fs (join relative (format "~a~a_label" (stem-of kind) index))))
                                attributes relative)
                              sensors))))))))

  (define (sysfs-hwmon-chips fs)
    (check-sysfs 'sysfs-hwmon-chips fs)
    (filter values
      (map (lambda (entry)
             (let* ([relative (join "class/hwmon" entry)] [name (text fs (join relative "name"))])
               (and name
                    (make-hwmon-chip name (link-last fs (join relative "device")) relative
                                     (chip-sensors fs relative)))))
           (entries fs "class/hwmon"))))

  ;; lm-sensors' scales: millidegrees, millivolts and milliamperes;
  ;; microwatts and microjoules.
  (define (scale kind)
    (case kind
      [(temperature voltage current) 1/1000]
      [(power energy) 1/1000000]
      [(humidity) 1/100000]
      [else 1]))

  (define (hwmon-sensor-value fs sensor attribute)
    (check-sysfs 'hwmon-sensor-value fs)
    (unless (hwmon-sensor? sensor) (assertion-violation 'hwmon-sensor-value "not a hwmon sensor" sensor))
    (unless (enum-set-member? attribute (enum-set-universe (sensor-attributes)))
      (assertion-violation 'hwmon-sensor-value "not a sensor-attribute" attribute))
    (and (memq attribute (hwmon-sensor-attributes sensor))
         (let* ([kind (hwmon-sensor-kind sensor)]
                [file (if (and (eq? kind 'pwm) (eq? attribute 'input))
                          (format "pwm~a" (hwmon-sensor-index sensor))
                          (format "~a~a_~a" (stem-of kind) (hwmon-sensor-index sensor) attribute))]
                [n (number fs (join (hwmon-sensor-chip-path sensor) file))])
           (and n (if (eq? attribute 'alarm) n (* n (scale kind)))))))

  ;; Processors

  (define (ranges s)
    (apply append
      (map (lambda (part)
             (let ([bounds (map string->number (split part #\-))])
               (if (null? (cdr bounds))
                   bounds
                   (let loop ([i (cadr bounds)] [acc '()])
                     (if (< i (car bounds)) acc (loop (- i 1) (cons i acc)))))))
           (filter (lambda (part) (fx> (string-length part) 0)) (split s #\,)))))

  (define (sysfs-cpu-online fs)
    (check-sysfs 'sysfs-cpu-online fs)
    (let ([t (text fs "devices/system/cpu/online")])
      (and t (ranges t))))

  (define (cpu-folders fs)
    (let ([names (filter (lambda (e) (and (fx> (string-length e) 3) (string=? (substring e 0 3) "cpu")
                                          (digits? (substring e 3 (string-length e)))))
                         (entries fs "devices/system/cpu"))])
      (list-sort (lambda (a b) (< (car a) (car b)))
                 (map (lambda (e) (cons (string->number (substring e 3 (string-length e))) (join "devices/system/cpu" e)))
                      names))))

  (define-record-type cpu-frequency
    (sealed #t)
    (fields cpu current minimum maximum governor driver))

  (define (sysfs-cpu-frequencies fs)
    (check-sysfs 'sysfs-cpu-frequencies fs)
    (fold-right
      (lambda (cpu acc)
        (let ([freq (join (cdr cpu) "cpufreq")])
          (if (file-directory? (full fs freq))
              (cons (make-cpu-frequency (car cpu)
                      (scaled (number fs (join freq "scaling_cur_freq")) 1000)
                      (scaled (number fs (join freq "scaling_min_freq")) 1000)
                      (scaled (number fs (join freq "scaling_max_freq")) 1000)
                      (text fs (join freq "scaling_governor")) (text fs (join freq "scaling_driver")))
                    acc)
              acc)))
      '() (cpu-folders fs)))

  (define-record-type cpu-topology
    (sealed #t)
    (fields cpu core package))

  (define (sysfs-cpu-topology fs)
    (check-sysfs 'sysfs-cpu-topology fs)
    (fold-right
      (lambda (cpu acc)
        (let ([core (number fs (join (cdr cpu) "topology/core_id"))])
          (if core
              (cons (make-cpu-topology (car cpu) core (number fs (join (cdr cpu) "topology/physical_package_id"))) acc)
              acc)))
      '() (cpu-folders fs)))

  ;; Graphics

  (define-record-type drm-card
    (sealed #t)
    (fields name driver device))

  ;; card0-DP-1 and the like are the card's connectors.
  (define (sysfs-drm-cards fs)
    (check-sysfs 'sysfs-drm-cards fs)
    (map (lambda (name)
           (let ([relative (join "class/drm" name)])
             (make-drm-card name (link-last fs (join relative "device/driver")) (link-last fs (join relative "device")))))
         (filter (lambda (e) (and (fx> (string-length e) 4) (string=? (substring e 0 4) "card")
                                  (digits? (substring e 4 (string-length e)))))
                 (entries fs "class/drm"))))

  (define (drm-card-attribute fs card name)
    (check-sysfs 'drm-card-attribute fs)
    (unless (drm-card? card) (assertion-violation 'drm-card-attribute "not a DRM card" card))
    (unless (and (string? name) (not (memv #\/ (string->list name))))
      (assertion-violation 'drm-card-attribute "not a file name" name))
    (let ([t (text fs (join "class/drm" (drm-card-name card) "device" name))])
      (and t (or (string->number t 10) t))))

  ;; Power supplies

  (define-record-type power-supply
    (sealed #t)
    (fields name type status online capacity energy-now energy-full energy-full-design power-now voltage-now
            current-now charge-now charge-full time-to-empty cycle-count technology model))

  ;; Energy is in microwatt-hours and charge in microampere-hours, so
  ;; each becomes joules or coulombs by 3.6/1000.
  (define (sysfs-power-supplies fs)
    (check-sysfs 'sysfs-power-supplies fs)
    (map (lambda (name)
           (let* ([relative (join "class/power_supply" name)]
                  [n (lambda (file) (number fs (join relative file)))]
                  [t (lambda (file) (text fs (join relative file)))])
             (make-power-supply name (t "type") (t "status") (n "online") (scaled (n "capacity") 1/100)
                                (scaled (n "energy_now") 36/10000) (scaled (n "energy_full") 36/10000)
                                (scaled (n "energy_full_design") 36/10000) (scaled (n "power_now") 1/1000000)
                                (scaled (n "voltage_now") 1/1000000) (scaled (n "current_now") 1/1000000)
                                (scaled (n "charge_now") 36/10000) (scaled (n "charge_full") 36/10000)
                                (n "time_to_empty_now") (n "cycle_count") (t "technology") (t "model_name"))))
         (entries fs "class/power_supply")))

  (define (check-supply who v)
    (unless (power-supply? v) (assertion-violation who "not a power supply" v)))

  (define (ratio-of numerator divisor)
    (and numerator divisor (not (zero? divisor)) (inexact (/ numerator (abs divisor)))))

  ;; As psutil's secsleft: energy over power, else charge over current;
  ;; else the kernel's own estimate.
  (define (power-supply-seconds-left battery)
    (check-supply 'power-supply-seconds-left battery)
    (cond
      [(and (power-supply-energy-now battery) (power-supply-power-now battery))
       (ratio-of (power-supply-energy-now battery) (power-supply-power-now battery))]
      [(and (power-supply-charge-now battery) (power-supply-current-now battery))
       (ratio-of (power-supply-charge-now battery) (power-supply-current-now battery))]
      [(power-supply-time-to-empty battery) => inexact]
      [else #f]))

  (define-enumeration plugged-state (plugged unplugged unknown) plugged-states)

  ;; psutil looks at supplies named AC0 and AC; any supply of type Mains
  ;; is the same thing under another name.
  (define (power-supply-plugged supplies battery)
    (unless (and (list? supplies) (for-all power-supply? supplies))
      (assertion-violation 'power-supply-plugged "not a list of power supplies" supplies))
    (check-supply 'power-supply-plugged battery)
    (let ([mains (find (lambda (s) (and (equal? (power-supply-type s) "Mains") (power-supply-online s))) supplies)])
      (cond
        [mains (if (eqv? (power-supply-online mains) 1) (plugged-state plugged) (plugged-state unplugged))]
        [(equal? (power-supply-status battery) "Discharging") (plugged-state unplugged)]
        [(member (power-supply-status battery) '("Charging" "Full")) (plugged-state plugged)]
        [else (plugged-state unknown)])))

  ;; Block devices and network interfaces

  (define-record-type block-device
    (sealed #t)
    (fields name size rotational? removable? model))

  (define (sysfs-block-devices fs)
    (check-sysfs 'sysfs-block-devices fs)
    (map (lambda (name)
           (let ([relative (join "block" name)])
             (make-block-device name (scaled (number fs (join relative "size")) 512)
                                (eqv? (number fs (join relative "queue/rotational")) 1)
                                (eqv? (number fs (join relative "removable")) 1)
                                (text fs (join relative "device/model")))))
         (entries fs "block")))

  (define-record-type net-interface
    (sealed #t)
    (fields name kind virtual? operstate speed mtu address))

  (define (uevent-value fs relative key)
    (let ([t (text fs (join relative "uevent"))])
      (and t
           (exists (lambda (line)
                     (let ([prefix (string-append key "=")])
                       (and (fx> (string-length line) (string-length prefix))
                            (string=? prefix (substring line 0 (string-length prefix)))
                            (substring line (string-length prefix) (string-length line)))))
                   (split t #\newline)))))

  ;; An interface that is down, or has no link speed, such as a wireless
  ;; one, reads -1 or refuses the read.
  (define (sysfs-net-interfaces fs)
    (check-sysfs 'sysfs-net-interfaces fs)
    (map (lambda (name)
           (let* ([relative (join "class/net" name)]
                  [target (host-read-link (full fs relative))]
                  [speed (number fs (join relative "speed"))])
             (make-net-interface name (uevent-value fs relative "DEVTYPE")
                                 (and target (contains? target "/devices/virtual/") #t)
                                 (text fs (join relative "operstate"))
                                 (and speed (positive? speed) (* speed 1000000))
                                 (number fs (join relative "mtu"))
                                 (text fs (join relative "address")))))
         (entries fs "class/net")))

  (record-writer (record-type-descriptor sysfs)
    (lambda (fs p wr) (fprintf p "#<sysfs ~a>" (sysfs-root fs)))))
