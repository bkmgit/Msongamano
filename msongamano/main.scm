;; SPDX identifier GPL-3.0-or-later

(define vehicle-types
  (list
    "Motorcycle" "Tuk tuk"
    "Car" "Pickup, van, jeep or SUV"
    "Microbus" "Minibus"
    "Bus" "Omnibus"
    "Light Truck" "Medium Truck"
    "Heavy Truck" "Articulated Truck"))


(define vehicle-table
  (list
    #f #f
    #f #f
    #f #f
    #f #f
    #f #f
    #f #f ))


(define keypad-button-symbols
  `( "Motorcycle" "Tuk tuk"
     "Car" "Pickup, van, jeep or SUV"
     "Microbus\n10-14 seats" "Minibus\n15-25 seats"
     "Bus\n26-52 seats" "Omnibus\n53+ seats"
     "Light Truck\n0-3.5 Tonnes, 2 axles" "Medium Truck\n3.5-7.5 Tonnes, 2 axles"
     "Heavy Truck\n7.5-12 Tonnes, 3-4 axles" "Articulated Truck\n5-7 axles"))

(define keypad-icons
   (list
     motorcycle.img tuk-tuk.img
     car.img big-car.img
     microbus.img minibus.img
     bus.img omnibus.img
     light-truck.img medium-truck.img
     heavy-truck.img articulated-truck.img))

(define keypad-buttons
  (list
    #f #f
    #f #f
    #f #f
    #f #f
    #f #f
    #f #f ))

(define rectangle-height 60)
(define rectangle-width 160)
(define rectangle-border 2)
(define inner-rectangle-width (- rectangle-width (* rectangle-border 2)))
(define inner-rectangle-height (- rectangle-height (* rectangle-border 2)))

(define msongamano-display #f)

(define main-menu-button #f)
(define count-vehicles-button #f)
(define view-data-button #f)
(define export-data-button #f)
(define about-button #f)

(define (xind button-number)
  (fxremainder button-number 2))

(define (yind button-number)
  (fxquotient button-number 2))

(define (get-button-x x)
  (- (fxquotient x rectangle-width) 2))

(define (get-button-y y)
  (- 8 (fxquotient y rectangle-height) 1))

(define (button-callback gui b t x y)
 (let* ((button-number (+ (get-button-x x)
			   (* (get-button-y y) 2)))
         (transaction-time (current-seconds))
         (vehicle-type (list-ref vehicle-types button-number)))
        (glgui-widget-set! gui msongamano-display 'label vehicle-type)
        (new-record vehicle-type transaction-time)))


(define (create-button button-number)
         (list-set! keypad-buttons
                    button-number
                    (glgui-button-string
		      gui
                      (+ (* (xind button-number) rectangle-width) rectangle-border)
                      (- (glgui-height-get) (+ 120 (* rectangle-height (yind button-number))))
                      inner-rectangle-width
                      inner-rectangle-height
                      (list-ref keypad-button-symbols button-number)
                      ascii_12.fnt   
                      button-callback
                      (list-ref keypad-icons button-number)))
  (glgui-widget-set! gui (list-ref keypad-buttons button-number) 'align GUI_ALIGNCENTER)
  (glgui-widget-set! gui (list-ref keypad-buttons button-number) 'icon-align GUI_ALIGNTOP)
  (glgui-widget-set! gui (list-ref keypad-buttons button-number) 'solid-color #t)
  (glgui-widget-set! gui (list-ref keypad-buttons button-number) 'multiline #t)
  (glgui-widget-set! gui (list-ref keypad-buttons button-number) 'button-normal-color DarkGreen))

;; Recorded quantities
(define (new-record vehicle-type transaction-time)
  (let ((db (sqlite-open (string-append (system-directory) (system-pathseparator) "vehicles.db"))))
         (sqlite-query db "create table if not exists vehicle_tbl(type varchar(100), datetime text)")
         (sqlite-query db (string-append "insert into vehicle_tbl values('"vehicle-type"','"
                                  (seconds->string transaction-time "%Y-%m-%d-%H:%M:%S")"')"))
	 (sqlite-close db)))

(define (hide-gui-entries entry-list)
  (let loop((counter (length entry-list)))
    (if (= counter 0)
      (set! counter 0) ;; exit
      (begin (glgui-widget-set! gui (list-ref entry-list (- counter 1)) 'hidden #t)
	     (loop (- counter 1))))))

(define (show-gui-entries entry-list)
  (let loop((counter (length entry-list)))
    (if (= counter 0)
      (set! counter 0) ;; exit
      (begin (glgui-widget-set! gui (list-ref entry-list (- counter 1)) 'hidden #f)
	     (loop (- counter 1))))))


(define (hide-main-menu-buttons)
  (glgui-widget-set! gui main-menu-button 'hidden #f)
  (glgui-widget-set! gui export-data-button 'hidden #t)
  (glgui-widget-set! gui view-data-button 'hidden #t)
  (glgui-widget-set! gui count-vehicles-button 'hidden #t))

(define (show-main-menu-buttons)
  (glgui-widget-set! gui main-menu-button 'hidden #t)
  (glgui-widget-set! gui export-data-button 'hidden #f)
  (glgui-widget-set! gui view-data-button 'hidden #f)
  (glgui-widget-set! gui count-vehicles-button 'hidden #f))

(define (count-vehicles-callback gui b t x y)
  (glgui-widget-set! gui msongamano-display 'label "Count Vehicles")
  (hide-main-menu-buttons)
  (show-gui-entries keypad-buttons))

(define (main-menu-callback gui b t x y)
  (glgui-widget-set! gui msongamano-display 'label "Msongamano")
  (show-main-menu-buttons)
  (hide-gui-entries vehicle-table)
  (hide-gui-entries keypad-buttons))

(define (export-data-callback gui b t x y)
  (glgui-widget-set! gui msongamano-display 'label "Exported Data")
  (hide-main-menu-buttons)
  (let* ((sysdir (system-directory))
         (db (sqlite-open (string-append sysdir (system-pathseparator) "vehicles.db")))
         (file (string-append sysdir (system-pathseparator) "vehicles.csv")))
    (csv-write file (sqlite-query db "select * from vehicle_tbl")) 
    (sqlite-close db)))

 (define (create-table-entry vehicle-number)
         (list-set! vehicle-table
                    vehicle-number
                    (glgui-label
		      gui
                      (+ (* (xind vehicle-number) rectangle-width) rectangle-border)
                      (- (glgui-height-get) (+ 120 (* rectangle-height (yind vehicle-number))))
                      inner-rectangle-width
                      inner-rectangle-height
                      ""
                      ascii_12.fnt
		      Yellow)) 
  (glgui-widget-set! gui (list-ref vehicle-table vehicle-number) 'align GUI_ALIGNCENTER)
  (glgui-widget-set! gui (list-ref vehicle-table vehicle-number) 'solid-color #t)
  (glgui-widget-set! gui (list-ref vehicle-table vehicle-number) 'multiline #t))


(define (view-data-callback gui b t x y)
  (glgui-widget-set! gui msongamano-display 'label "Vehicle Counts")
  (hide-main-menu-buttons)
  (let* ((sysdir (system-directory))
         (db (sqlite-open (string-append sysdir (system-pathseparator) "vehicles.db"))))
        (let loop((vehicle-number (length vehicle-types)))
           (if (= vehicle-number 0)
             (set! vehicle-number 0) ;; exit
	     (begin
               (set! vehicle-count
                 (car
                   (car
                     (sqlite-query db (string-append "select count (*) from vehicle_tbl where type ='"
                                                      (list-ref vehicle-types (- vehicle-number 1))
                                                      "'")))))
               (glgui-widget-set! gui
                                  (list-ref vehicle-table (- vehicle-number 1))
                                  'label (string-append (list-ref vehicle-types (- vehicle-number 1))
                                                        ": "
                                                        (number->string vehicle-count)))
              (loop (- vehicle-number 1)))))
  (sqlite-close db))
  (show-gui-entries vehicle-table))


(define gui #f)

(main
;; initialization
  (lambda (w h)
    (make-window 320 480)
    (glgui-orientation-set! GUI_PORTRAIT)
    (set! gui (make-glgui))
    (let* ((w (glgui-width-get))
           (h (glgui-height-get)))
      (glgui-box gui 0 0 w h Blue)
      (set! msongamano-display (glgui-label gui 0 (- h 60) w  30
					    "Msongamano" ascii_14.fnt Orange))
      (glgui-widget-set! gui msongamano-display 'align GUI_ALIGNCENTER)
      ;; Create buttons
      (set! main-menu-button (glgui-button-string gui (- w 60) (- h 30) 60 30 "Main Menu" ascii_12.fnt main-menu-callback))
      ;; Vehicle entry buttons and vehicle count table
      (let loop((counter (length keypad-button-symbols)))
        (if (= counter 0)
          (set! counter 0) ;; exit
          (begin (create-button (- counter 1))
                 (create-table-entry (- counter 1))
                 (loop (- counter 1)))))
      (set! count-vehicles-button (glgui-button-string gui (/ w 4) (- h 100) (/ w 2) 30 "Count Vehicles" ascii_12.fnt count-vehicles-callback))
      (set! view-data-button (glgui-button-string gui (/ w 4) (- h 160) (/ w 2) 30 "View Data" ascii_12.fnt view-data-callback))
      (set! export-data-button (glgui-button-string gui (/ w 4) (- h 220) (/ w 2) 30 "Export Data" ascii_12.fnt export-data-callback))
      (show-main-menu-buttons)
      (hide-gui-entries vehicle-table)
      (hide-gui-entries keypad-buttons)
    ))

;; events
  (lambda (t x y)
    (if (= t EVENT_KEYPRESS) (begin
      (if (= x EVENT_KEYESCAPE) (terminate))))
    (glgui-event gui t x y))

;; termination
  (lambda () #t)
;; suspend
  (lambda () (glgui-suspend))
;; resume
  (lambda () (glgui-resume))
)

;; eof
