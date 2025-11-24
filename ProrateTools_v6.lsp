;; ============================================================
;; ProrateTools_v6.lsp   -   FULL VERSION
;; Single command: PRORATE  → Lines or Curves
;;
;; CURVES (PRORATEC):
;;   - Get RECORD total by Type or Add segments
;;   - Get MEASURED total by Type or Select ARC
;;   - Enter segment deltas until DONE
;;   - Optional radius & arc lengths
;;   - If MEASURED = Select ARC, can DRAW prorated curve segments
;;     on same circle as selected ARC, on layer "PRORATED"
;;
;; LINES (PRORATEL):
;;   - Record total distance (typed)
;;   - Measured total by:
;;       • Type   → type distance
;;       • Pick   → pick two points (COGO-friendly)
;;       • Select → select a LINE entity in CAD (no polylines)
;;   - Enter segment distances until DONE
;;   - If measured by Pick or Select, can DRAW prorated line segments
;;     starting from measured line start point, along its bearing,
;;     on layer "PRORATED"
;; ============================================================

;; ------------------ Utility Functions -----------------------

(defun my-round (n)
  ;; Custom round function for AutoLISP compatibility
  (fix (+ n (if (minusp n) -0.5 0.5)))
)

(defun dms->deg (d m s)
  (+ d (/ m 60.0) (/ s 3600.0))
)

(defun deg->dms (ang)
  (setq ang (abs ang))
  (setq d (fix ang))
  (setq m (fix (* (- ang d) 60)))
  (setq s (my-round (* (- (* (- ang d) 60) m) 60)))
  (if (= s 60) (progn (setq s 0) (setq m (1+ m))))
  (if (= m 60) (progn (setq m 0) (setq d (1+ d))))
  (list d m s)
)

(defun format-dms (d m s)
  (strcat (itoa d) "°" (itoa m) "'" (itoa s) "\"")
)

(defun deg2rad (a)
  (* pi (/ a 180.0))
)

(defun arc-length (radius delta-deg)
  (* radius (deg2rad delta-deg))
)

(defun parse-dms (str)
  ;; Accepts: "67 07 22"
  (if (and str (/= str ""))
    (read (strcat "(" str ")"))
    nil
  )
)

(defun str->real (s)
  (if (and s (/= s "")) (atof s) nil)
)

;; ------------------ ANGLE UTILITIES -------------------------

(defun angle-on-arc (cen pt)
  ;; Returns angle (radians) from center to point
  (angle cen pt)
)

(defun normalize-angle (ang)
  ;; Normalize angle to 0-2pi range
  (setq ang (rem ang (* 2.0 pi)))
  (if (< ang 0.0) (setq ang (+ ang (* 2.0 pi))))
  ang
)

(defun ccw-from-to (ang1 ang2)
  ;; Returns CCW delta from ang1 to ang2 (radians, 0-2pi)
  (setq ang1 (normalize-angle ang1))
  (setq ang2 (normalize-angle ang2))
  (setq delta (- ang2 ang1))
  (if (< delta 0.0) (setq delta (+ delta (* 2.0 pi))))
  delta
)

(defun determine-arc-direction (cen startAng pt2)
  ;; Returns 1 for CCW, -1 for CW
  ;; Based on whether pt2 is CCW or CW from startAng
  (setq ang2 (angle-on-arc cen pt2))
  (setq ccwDelta (ccw-from-to startAng ang2))
  (if (< ccwDelta pi) 1 -1)  ;; if less than 180°, it's CCW
)

;; ------------------ ARC GEOMETRY FUNCTION -------------------
;; Returns: (center radius startAngle endAngle deltaDeg)
;; Angles in radians, deltaDeg in degrees

(defun get-arc-geom ( / sel en ed cen rad sa ea delta)
  (setq sel (entsel "\nSelect measured/base ARC: "))
  (if (null sel)
    (progn (prompt "\nNothing selected.") nil)
    (progn
      (setq en (car sel))
      (setq ed (entget en))
      (if (/= (cdr (assoc 0 ed)) "ARC")
        (progn (prompt "\nSelected entity is NOT an ARC.") nil)
        (progn
          (setq cen (cdr (assoc 10 ed))
                rad (cdr (assoc 40 ed))
                sa  (cdr (assoc 50 ed))
                ea  (cdr (assoc 51 ed)))
          (setq delta (- ea sa))
          (if (< delta 0.0)
            (setq delta (+ delta (* 2.0 pi)))
          )
          (list cen rad sa ea (* 180.0 (/ delta pi)))
        )
      )
    )
  )
)

;; ------------------ PICK 2 POINTS (COGO-FRIENDLY) -----------
;; Returns: (p1 p2 dist)

(defun get-line-geom-by-points ( / p1 p2)
  (prompt "\nSnap to COGO points, endpoints, etc. for measured distance.")
  (setq p1 (getpoint "\nSelect first point: "))
  (if (null p1)
    (progn (prompt "\nFirst point not selected.") nil)
    (progn
      (setq p2 (getpoint "\nSelect second point: "))
      (if (null p2)
        (progn (prompt "\nSecond point not selected.") nil)
        (list p1 p2 (distance p1 p2))
      )
    )
  )
)

;; ------------------ SELECT LINE ENTITY FOR DISTANCE ---------
;; Returns: (p1 p2 dist) for LINE only

(defun get-line-geom-by-entity ( / sel en ed p1 p2)
  (setq sel (entsel "\nSelect measured LINE entity: "))
  (if (null sel)
    (progn (prompt "\nNothing selected.") nil)
    (progn
      (setq en (car sel))
      (setq ed (entget en))
      (if (/= (cdr (assoc 0 ed)) "LINE")
        (progn (prompt "\nSelected entity is NOT a LINE.") nil)
        (progn
          (setq p1 (cdr (assoc 10 ed)))
          (setq p2 (cdr (assoc 11 ed)))
          (list p1 p2 (distance p1 p2))
        )
      )
    )
  )
)

;; ============================================================
;;                 CURVE PRORATION (PRORATEC)
;; ============================================================

(defun c:PRORATEC (/ rMode recStr rec recdeg
                     mMode measStr meas measdeg
                     n segRecStr segRec
                     ratio radstr radius
                     segStr seg segdeg prorated dmslist d m s
                     segList keepGoing i
                     arcData cen radArc sa ea
                     drawMode oldLayer curAng deltaRad p1 p2 newAng
                     pickPt1 pickPt2 direction)

  (prompt "\n=== CURVE PRORATION ===")

  ;; ---------------- RECORD TOTAL -----------------
  (initget "Type Add")
  (setq rMode (getkword "\nGet RECORD delta by [Type/Add] <Type>: "))
  (if (null rMode) (setq rMode "Type"))

  (cond
    ;; Type overall record delta
    ((= rMode "Type")
     (setq recStr (getstring T "\nEnter RECORD overall delta (D M S): "))
     (setq rec (parse-dms recStr))
     (if rec
       (setq recdeg (apply 'dms->deg rec))
       (setq recdeg nil)
     )
    )

    ;; Add multiple record segments to compute total
    ((= rMode "Add")
     (setq n (atoi (getstring "\nHow many record segments to ADD for total: ")))
     (setq recdeg 0.0)
     (setq i 1)

     (while (<= i n)
       (setq segRecStr (getstring T (strcat "\n  Record segment " (itoa i) " (D M S): ")))
       (setq segRec (parse-dms segRecStr))
       (if segRec
         (setq recdeg (+ recdeg (apply 'dms->deg segRec)))
         (prompt "\n  Invalid segment, skipping.")
       )
       (setq i (1+ i))
     )

     (setq dmslist (deg->dms recdeg))
     (prompt
       (strcat "\nComputed RECORD total delta: "
               (format-dms (car dmslist) (cadr dmslist) (caddr dmslist))
               "  (" (rtos recdeg 2 8) "°)"
       )
     )
    )
  )

  (if (or (null recdeg) (equal recdeg 0.0 1e-9))
    (progn (prompt "\nInvalid or zero RECORD delta.") (princ) (exit))
  )

  ;; ---------------- MEASURED TOTAL -----------------

  (initget "Type Select")
  (setq mMode (getkword "\nGet MEASURED delta by [Type/Select] <Type>: "))
  (if (null mMode) (setq mMode "Type"))

  (setq measdeg nil)
  (setq arcData nil)

  (cond
    ;; Type measured delta
    ((= mMode "Type")
     (setq measStr (getstring T "\nEnter MEASURED delta (D M S): "))
     (setq meas (parse-dms measStr))
     (if meas
       (setq measdeg (apply 'dms->deg meas))
       (prompt "\nInvalid measured DMS.")
     )
    )

    ;; Select ARC for measured delta & geometry
    ((= mMode "Select")
     (setq arcData (get-arc-geom))
     (if arcData
       (progn
         (setq cen    (nth 0 arcData)
               radArc (nth 1 arcData)
               sa     (nth 2 arcData)
               ea     (nth 3 arcData)
               measdeg (nth 4 arcData))
         (setq dmslist (deg->dms measdeg))
         (prompt
           (strcat "\nMeasured from ARC: "
             (format-dms (car dmslist) (cadr dmslist) (caddr dmslist))
             "  (" (rtos measdeg 2 8) "°)"
           )
         )
       )
       (prompt "\nNo valid ARC selected.")
     )
    )
  )

  (if (null measdeg)
    (progn (prompt "\nInvalid measured delta.") (princ) (exit))
  )

  ;; ---------------- RATIO -----------------

  (setq ratio (/ measdeg recdeg))
  (prompt (strcat "\nProration Ratio = " (rtos ratio 2 9)))

  ;; ---------------- Radius (for length only) -----------------

  (setq radstr (getstring "\nEnter radius (ft) for lengths, or press Enter to skip: "))
  (if (= radstr "") (setq radius nil) (setq radius (atof radstr)))

  ;; ---------------- PRORATE SEGMENTS - UNTIL DONE -----------------

  (prompt "\nEnter RECORD segment deltas (D M S). Type DONE when finished.")

  (setq segList '())
  (setq keepGoing T)

  (while keepGoing
    (setq segStr (getstring T "\n  Segment (D M S) or DONE: "))
    (cond
      ((= (strcase segStr) "DONE") (setq keepGoing nil))
      ((= segStr "") (setq keepGoing nil))
      (T
       (setq seg (parse-dms segStr))
       (if seg
         (setq segList (append segList (list seg)))
         (prompt "\n  Invalid DMS, skipped.")
       )
      )
    )
  )

  (prompt (strcat "\nYou entered " (itoa (length segList)) " segments."))

  ;; ---------------- OPTIONAL DRAWING SETUP -----------------

  (setq drawMode nil)
  (setq oldLayer nil)
  (setq curAng nil)

  (if arcData
    (progn
      (initget "Yes No")
      (setq drawMode (getkword "\nDraw prorated curve segments in drawing? [Yes/No] <No>: "))
      (if (null drawMode) (setq drawMode "No"))
      (if (= drawMode "Yes")
        (progn
          ;; ensure PRORATED layer exists and make it current
          (setq oldLayer (getvar "CLAYER"))
          (if (not (tblsearch "LAYER" "PRORATED"))
            (command "._LAYER" "M" "PRORATED" "")
          )
          (setvar "CLAYER" "PRORATED")

          ;; Get start point and direction from user
          (prompt "\nPick first point on/near arc (where to start drawing): ")
          (setq pickPt1 (getpoint))
          (if pickPt1
            (progn
              (prompt "\nPick second point on/near arc (which way to go): ")
              (setq pickPt2 (getpoint))
              (if pickPt2
                (progn
                  ;; Calculate starting angle from first pick
                  (setq curAng (angle-on-arc cen pickPt1))
                  ;; Determine direction: 1=CCW, -1=CW
                  (setq direction (determine-arc-direction cen curAng pickPt2))
                  (prompt (strcat "\nDirection: " (if (= direction 1) "CCW" "CW")))
                )
                (progn
                  (prompt "\nSecond point not selected, using arc start and CCW.")
                  (setq curAng sa)
                  (setq direction 1)
                )
              )
            )
            (progn
              (prompt "\nFirst point not selected, using arc start and CCW.")
              (setq curAng sa)
              (setq direction 1)
            )
          )
        )
      )
    )
    (prompt "\nNo base ARC geometry available; drawing skipped.")
  )

  ;; ---------------- Output & Drawing -----------------

  (setq i 1)
  (foreach seg segList
    (setq segdeg   (apply 'dms->deg seg))
    (setq prorated (* segdeg ratio))
    (setq dmslist (deg->dms prorated))
    (setq d (car dmslist) m (cadr dmslist) s (caddr dmslist))

    (prompt
      (strcat
        "\nSegment " (itoa i) ":"
        "\n  Record delta:   "
        (format-dms (car seg) (cadr seg) (caddr seg))
        "\n  Prorated delta: "
        (format-dms d m s)
        "\n  Decimal deg:    " (rtos prorated 2 8)
      )
    )

    (if radius
      (prompt
        (strcat "\n  Arc length (R=" (rtos radius 2 3) "): "
                (rtos (arc-length radius prorated) 2 3)
                " ft"
        )
      )
    )

    ;; --- Draw this prorated segment as an ARC, if requested ---

    (if (and arcData (= drawMode "Yes"))
      (progn
        ;; Calculate the delta angle in radians and apply direction
        (setq deltaRad (* pi (/ prorated 180.0)))
        (setq deltaRad (* deltaRad direction))  ;; Apply direction (1=CCW, -1=CW)
        ;; Starting point on base circle
        (setq p1 (polar cen curAng radArc))
        ;; Draw arc with center, start point, and included angle
        ;; Angle must be in degrees, positive=CCW, negative=CW
        (command "_.ARC" "_C" cen p1 "_A" (* prorated direction))
        ;; Advance start angle for next segment
        (setq curAng (+ curAng deltaRad))
      )
    )

    (setq i (1+ i))
  )

  ;; Restore original layer if we changed it
  (if (and arcData (= drawMode "Yes") oldLayer)
    (setvar "CLAYER" oldLayer)
  )

  (prompt "\n\nDone (CURVE PRORATION).\n")
  (princ)
)

;; ============================================================
;;                 LINE PRORATION (PRORATEL)
;; ============================================================

(defun c:PRORATEL (/ recdist measdist ratio
                     segList segStr seg keepGoing segpro i
                     mMode geom baseStart baseEnd drawMode
                     oldLayer dirAng curPt endPt
                     pickPt1 pickPt2 dist1 dist2)

  (prompt "\n=== LINE PRORATION ===")

  ;; Record distance: typed
  (setq recdist (getreal "\nEnter RECORD total distance (ft): "))
  (if (or (null recdist) (equal recdist 0.0 1e-9))
    (progn (prompt "\nInvalid or zero record distance.") (princ) (exit))
  )

  ;; Measured: Type / Pick points / Select LINE
  (initget "Type Pick Select")
  (setq mMode (getkword "\nGet MEASURED total by [Type/Pick/Select] <Type>: "))
  (if (null mMode) (setq mMode "Type"))

  (setq measdist nil
        baseStart nil
        baseEnd   nil)

  (cond
    ((= mMode "Type")
     (setq measdist (getreal "\nEnter MEASURED total distance (ft): "))
    )
    ((= mMode "Pick")
     (setq geom (get-line-geom-by-points))
     (if geom
       (progn
         (setq baseStart (nth 0 geom)
               baseEnd   (nth 1 geom)
               measdist  (nth 2 geom))
       )
       (setq measdist nil)
     )
    )
    ((= mMode "Select")
     (setq geom (get-line-geom-by-entity))
     (if geom
       (progn
         (setq baseStart (nth 0 geom)
               baseEnd   (nth 1 geom)
               measdist  (nth 2 geom))
       )
       (setq measdist nil)
     )
    )
  )

  (if (or (null measdist) (equal measdist 0.0 1e-9))
    (progn (prompt "\nInvalid or zero measured distance.") (princ) (exit))
  )

  (setq ratio (/ measdist recdist))
  (prompt (strcat "\nProration Ratio = " (rtos ratio 2 9)))

  (prompt "\nEnter RECORD segment distances (ft). Type DONE when finished.")

  (setq segList '())
  (setq keepGoing T)

  (while keepGoing
    (setq segStr (getstring "\n  Segment distance (ft) or DONE: "))
    (cond
      ((= (strcase segStr) "DONE") (setq keepGoing nil))
      ((= segStr "") (setq keepGoing nil))
      (T
       (setq seg (str->real segStr))
       (if seg
         (setq segList (append segList (list seg)))
         (prompt "\n  Invalid number, skipped.")
       )
      )
    )
  )

  (prompt (strcat "\nYou entered " (itoa (length segList)) " segments."))

  ;; Option to draw, only if we have base line geometry
  (setq drawMode nil
        oldLayer nil)

  (if (and baseStart baseEnd)
    (progn
      (initget "Yes No")
      (setq drawMode (getkword "\nDraw prorated line segments in drawing? [Yes/No] <No>: "))
      (if (null drawMode) (setq drawMode "No"))
      (if (= drawMode "Yes")
        (progn
          (setq oldLayer (getvar "CLAYER"))
          (if (not (tblsearch "LAYER" "PRORATED"))
            (command "._LAYER" "M" "PRORATED" "")
          )
          (setvar "CLAYER" "PRORATED")

          ;; Get start point and direction from user
          (prompt "\nPick first point on/near line (where to start drawing): ")
          (setq pickPt1 (getpoint))
          (if pickPt1
            (progn
              (prompt "\nPick second point on/near line (which way to go): ")
              (setq pickPt2 (getpoint))
              (if pickPt2
                (progn
                  ;; Determine which end is closer to first pick
                  (setq dist1 (distance pickPt1 baseStart))
                  (setq dist2 (distance pickPt1 baseEnd))
                  ;; Set starting point to closest endpoint
                  (if (< dist1 dist2)
                    (setq curPt baseStart)
                    (setq curPt baseEnd)
                  )
                  ;; Direction is from first pick toward second pick
                  (setq dirAng (angle pickPt1 pickPt2))
                  (prompt (strcat "\nStarting from: " (if (< dist1 dist2) "first end" "second end")))
                )
                (progn
                  (prompt "\nSecond point not selected, using default direction.")
                  (setq dirAng (angle baseStart baseEnd))
                  (setq curPt baseStart)
                )
              )
            )
            (progn
              (prompt "\nFirst point not selected, using default direction.")
              (setq dirAng (angle baseStart baseEnd))
              (setq curPt baseStart)
            )
          )
        )
      )
    )
    (prompt "\nNo base line geometry available (Type mode); drawing skipped.")
  )

  ;; Output & Drawing
  (setq i 1)
  (foreach seg segList
    (setq segpro (* seg ratio))
    (prompt
      (strcat
        "\nSegment " (itoa i) ":"
        "\n  Record distance:   " (rtos seg 2 3)
        "\n  Prorated distance: " (rtos segpro 2 3)
      )
    )

    (if (and (= drawMode "Yes") baseStart baseEnd)
      (progn
        (setq endPt (polar curPt dirAng segpro))
        (command "_.LINE" curPt endPt "")
        (setq curPt endPt)
      )
    )

    (setq i (1+ i))
  )

  (if (and (= drawMode "Yes") oldLayer)
    (setvar "CLAYER" oldLayer)
  )

  (prompt "\n\nDone (LINE PRORATION).\n")
  (princ)
)

;; ============================================================
;; MASTER COMMAND: PRORATE
;; ============================================================

(defun c:PRORATE ( / mode)
  (initget "Lines Curves")
  (setq mode (getkword "\nProration mode [Lines/Curves] <Lines>: "))
  (if (null mode) (setq mode "Lines"))

  (cond
    ((= mode "Lines")  (c:PRORATEL))
    ((= mode "Curves") (c:PRORATEC))
  )
  (princ)
)

(prompt "\nProrateTools_v6.lsp Loaded. Use PRORATE.\n")
(princ)