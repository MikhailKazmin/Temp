# Temp
(defun c:PCBSPIRAL ( / cx cy dOuter turns width gap pitch halfW rOuter
                       stepDeg exitLen totalAng ang r x y pts firstPt lastPt)

  (setq cx (getreal "\nCenter X: "))
  (setq cy (getreal "\nCenter Y: "))

  (setq dOuter (getreal "\nOuter copper diameter, mm: "))
  (setq turns (getint "\nNumber of turns: "))
  (setq width (getreal "\nTrace width, mm: "))
  (setq gap (getreal "\nGap between traces, mm: "))
  (setq exitLen (getreal "\nRight exit length, mm: "))

  ;; Main parameters
  (setq pitch (+ width gap))
  (setq halfW (/ width 2.0))

  ;; Radius of outer centerline.
  ;; Outer copper diameter will remain equal to dOuter.
  (setq rOuter (- (/ dOuter 2.0) halfW))

  ;; Angle step. Smaller value = smoother spiral.
  (setq stepDeg 2.0)

  ;; Total spiral angle
  (setq totalAng (* turns 360.0))

  (setq pts nil)
  (setq ang 0.0)

  ;; Build Archimedean spiral.
  ;; Radius decreases by pitch per one full turn.
  (while (<= ang totalAng)

    (setq r (- rOuter (* pitch (/ ang 360.0))))

    (if (> r halfW)
      (progn
        (setq x (+ cx (* r (cos (* pi (/ ang 180.0))))))
        (setq y (+ cy (* r (sin (* pi (/ ang 180.0))))))

        (setq pts (append pts (list (list x y))))
      )
    )

    (setq ang (+ ang stepDeg))
  )

  ;; Add right outer exit before the first point
  (setq firstPt (car pts))
  (setq pts
    (append
      (list
        (list (+ (car firstPt) exitLen) (cadr firstPt))
        firstPt
      )
      (cdr pts)
    )
  )

  ;; Add short inner end to the right
  (setq lastPt (last pts))
  (setq lastPt (car lastPt))

  (setq pts
    (append
      pts
      (list
        (list (+ (car lastPt) exitLen) (cadr lastPt))
      )
    )
  )

  ;; Draw polyline
  (command "_.PLINE")

  (foreach p pts
    (command p)
  )

  (command "")

  ;; Set polyline width
  (command "_.PEDIT" "_L" "_W" width "")

  (princ "\nPCB spiral created successfully.")
  (princ)
)
