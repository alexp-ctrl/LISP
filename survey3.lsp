; ====================================================================
;;  SURVEY.LSP  --  v26.0 (Professional Office Suite - REVERTED STABLE)
; ====================================================================
(vl-load-com)

;; --------------------------------------------------------------------
;;  0. GLOBAL INITIALIZATION (Safety for Teammates)
;; --------------------------------------------------------------------
(defun sep_init_globals ()
  ;; LT-safe nil guards
  (setq _SEP_ELEV_LAYER "SURV_SPOT_ELEV")
  (if (not _SEP_MODE)          (setq _SEP_MODE         "C"))
  (if (not _SEP_FMT)           (setq _SEP_FMT          "A"))
  (if (not _SEP_PRE)           (setq _SEP_PRE           ""))
  (if (not _SEP_SUF)           (setq _SEP_SUF           ""))
  (if (not _SEP_FILTER_LAYER)  (setq _SEP_FILTER_LAYER  ""))
  (if (not _SEP_STYLE)         (setq _SEP_STYLE         "Standard"))
  (if (not _SEP_PREC)          (setq _SEP_PREC           2))
  (if (not _SEP_TH)            (setq _SEP_TH             6.0))
  (if (not _SEP_HEATMAP)       (setq _SEP_HEATMAP        nil))
  (if (not _SEP_UNITS_FEET)    (setq _SEP_UNITS_FEET     nil))
  (if (not _SEP_ZMIN)          (setq _SEP_ZMIN           nil))

  ;; Directory memory
  (setq _SEP_LAST_DIR (getvar "DWGPREFIX"))
  (if (not _SEP_LAST_DIR) (setq _SEP_LAST_DIR "C:\\"))
  (if (not (wcmatch _SEP_LAST_DIR "*\\"))
    (setq _SEP_LAST_DIR (strcat _SEP_LAST_DIR "\\"))
  )
  (princ)
)
(sep_init_globals)

;; --------------------------------------------------------------------
;;  1. UTILITIES
;; --------------------------------------------------------------------

(defun sep_fix_path (p)
  (if (and p (stringp p) (/= p ""))
    (if (wcmatch p "*\\") p (strcat p "\\"))
    (getvar "DWGPREFIX")))

(defun sep_style_list (/ s result)
  (setq result '())
  (setq s (tblnext "STYLE" T))
  (while s
    (setq result (cons (cdr (assoc 2 s)) result))
    (setq s (tblnext "STYLE")))
  result)

(defun sep_load_lt (lt)
  (if (not (tblsearch "LTYPE" lt))
    (vl-catch-all-apply 'vla-load (list (vla-get-Linetypes (vla-get-ActiveDocument (vlax-get-acad-object))) lt "acad.lin"))))

(defun sep_parse_label (str / val)
  (if (not str) (setq str ""))
  (if (wcmatch str "*;*") (setq str (substr str (+ (vl-string-search ";" str) 2))))
  (while (vl-string-search " - " str) (setq str (vl-string-subst "" " - " str)))
  (setq val (distof str 4))
  (if (not val) (setq val (distof str 2)))
  val)

(defun sep_get_elev_from_ent (msg / sel ent ed val)
  (setq sel (entsel msg))
  (if sel
    (progn
      (setq ent (car sel) ed (entget ent))
      (cond
        ((= (cdr (assoc 0 ed)) "POINT") (setq val (caddr (assoc 10 ed))))
        ((= (cdr (assoc 0 ed)) "INSERT") (setq val (caddr (assoc 10 ed))))
        ((member (cdr (assoc 0 ed)) '("MTEXT" "TEXT")) (setq val (sep_parse_label (cdr (assoc 1 ed)))))
        ((= (cdr (assoc 0 ed)) "MULTILEADER") (setq val (sep_parse_label (cdr (assoc 304 ed)))))
        (T (setq val nil)))))
  val)

(defun sep_get_dynamic_rgb (z zmin zmax / range pct)
  (if (or (not _SEP_HEATMAP) (equal zmin zmax 0.001)) nil 
    (progn (setq range (- zmax zmin) pct (/ (- z zmin) range))
      (cond ((< pct 0.2) 16711680) ((< pct 0.4) 16753920) ((< pct 0.6) 16776960) ((< pct 0.8) 65280) (T 255)))))

;; --------------------------------------------------------------------
;;  2. SMART SLOPE BLOCK TOOL
;; --------------------------------------------------------------------

(defun sep_slope_tool (/ p1 p2 z1 z2 dist slope ang bname old_os old_echo ss_slope th aw)
  (setq z1 (sep_get_elev_from_ent "\nSelect HIGH Elevation (Point/Label): "))
  (if (not z1) (setq z1 (getreal "\nEnter High Elevation manually: ")))
  (if z1 (progn (setq z2 (sep_get_elev_from_ent "\nSelect LOW Elevation (Point/Label): "))
      (if (not z2) (setq z2 (getreal "\nEnter Low Elevation manually: ")))
      (if z2 (progn (princ "\nPick start of arrow (High): ") (setq p1 (getpoint)) (princ "\nPick end of arrow (Low): ") (setq p2 (getpoint p1))
          (if (and p1 p2) (progn (setq dist (distance (list (car p1) (cadr p1)) (list (car p2) (cadr p2)))) (setq slope (* (/ (abs (- z1 z2)) dist) 100.0))
              (setq ang (angle p1 p2) bname (strcat "SLOPE_" (rtos (getvar "CDATE") 2 6)) th _SEP_TH aw (* th 0.5))
              (setq old_os (getvar "OSMODE") old_echo (getvar "CMDECHO")) (setvar "OSMODE" 0) (setvar "CMDECHO" 0)
              (entmake (list '(0 . "BLOCK") (cons 2 bname) '(70 . 0) (cons 10 '(0 0 0))))
              (entmake (list '(0 . "LINE") '(8 . "0") (cons 10 '(0 0 0)) (cons 11 (list dist 0 0))))
              (entmake (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity") '(8 . "0") '(100 . "AcDbPolyline") '(90 . 3) '(70 . 1) (cons 10 (list (- dist (* th 1.2)) aw)) (cons 10 (list dist 0.0)) (cons 10 (list (- dist (* th 1.2)) (- aw)))))
              (entmake (list '(0 . "MTEXT") '(100 . "AcDbEntity") '(8 . "0") '(100 . "AcDbMText") (cons 10 (list (/ dist 2.0) (* th 0.25) 0)) (cons 40 th) (cons 71 8) (cons 1 (strcat (rtos slope 2 1) "%"))))
              (entmake '((0 . "ENDBLK"))) 
              (if (not (tblsearch "LAYER" "SURV_SPOT_ELEV_LABEL")) (entmakex (list '(0 . "LAYER") '(100 . "AcDbSymbolTableRecord") '(100 . "AcDbLayerTableRecord") (cons 2 "SURV_SPOT_ELEV_LABEL") (cons 62 1) '(70 . 0))))
              (entmakex (list '(0 . "INSERT") (cons 8 "SURV_SPOT_ELEV_LABEL") (cons 2 bname) (cons 10 p1) '(41 . 1.0) '(42 . 1.0) '(43 . 1.0) (cons 50 ang)))
              (setvar "OSMODE" old_os) (setvar "CMDECHO" old_echo) (princ "\nSlope Created.")))))))) (princ))

;; --------------------------------------------------------------------
;;  3. CONTOUR ENGINE
;; --------------------------------------------------------------------

(defun sep_make_contour_masked_txt (pt txt lay rgb) (setq base (list '(0 . "MTEXT") '(100 . "AcDbEntity") (cons 8 lay) '(100 . "AcDbMText") (cons 10 pt) '(40 . 6.0) '(71 . 5) (cons 1 txt) '(90 . 3) '(63 . 256) '(45 . 1.1) '(441 . 16777215))) (if rgb (setq base (append base (list (cons 420 rgb)))) (setq base (append base '((62 . 2))))) (entmakex base))

(defun sep_import_contours (/ d_file bname ss i ent ed val last_ss old_echo startpt lay dist len pt next_block_name ss_block zmin zmax rgb use_heat ans etype ss_old j lname ldata z)
  (setq d_file (getfiled "Select Contour DXF" (sep_fix_path _SEP_LAST_DIR) "dxf" 0))
  (if (not d_file) (exit)) (setq _SEP_LAST_DIR (vl-filename-directory d_file) bname (vl-filename-base d_file))
  (initget "Yes No") (setq ans (getkword "\nApply Heatmap? [Yes/No] <Yes>: ")) (if (or (not ans) (= ans "Yes")) (setq use_heat T) (setq use_heat nil))
  (setq old_echo (getvar "CMDECHO")) (setvar "CMDECHO" 0) (sep_load_lt "DASHDOT2") (sep_load_lt "DASHED2")
  (foreach l '("contour-exist maj" "contour-exist min") (if (not (tblsearch "LAYER" l)) (entmakex (list '(0 . "LAYER") '(100 . "AcDbSymbolTableRecord") '(100 . "AcDbLayerTableRecord") (cons 2 l) '(70 . 0) (cons 62 2)))))
  (command "_.LAYER" "_C" "2" "contour-exist maj,contour-exist min" "_LT" "DASHDOT2" "contour-exist maj" "_LT" "DASHED2" "contour-exist min" "")
  (setq next_block_name (strcat "CONTOURS_" bname)) (setq ss_old (ssget "X" (list '(0 . "INSERT") (cons 2 next_block_name)))) (if ss_old (progn (setq j 0) (while (< j (sslength ss_old)) (entdel (ssname ss_old j)) (setq j (1+ j)))))
  (command "_.INSERT" d_file '(0 0 0) 12 12 0) (setq ent (entlast)) (command "_.EXPLODE" ent) (command "_.PURGE" "_B" bname "_N")
  (setq ss (ssget "X" (list '(0 . "*POLYLINE,LINE") '(-4 . "<NOT") '(8 . "contour-exist*") '(-4 . "NOT>")))) (setq ss_block (ssadd))
  (if ss (progn (setq i 0 zmin 1e99 zmax -1e99) (while (< i (sslength ss)) (setq z (/ (caddr (vlax-curve-getStartPoint (ssname ss i))) 12.0)) (if (< z zmin) (setq zmin z)) (if (> z zmax) (setq zmax z)) (setq i (1+ i)))
      (setq i 0) (while (< i (sslength ss)) (setq ent (ssname ss i) ed (entget ent) etype (cdr (assoc 0 ed)) val (/ (caddr (vlax-curve-getStartPoint ent)) 12.0)) (if use_heat (setq rgb (sep_get_dynamic_rgb val zmin zmax)) (setq rgb nil)) (if (equal 0.0 (rem (abs val) 5.0) 0.001) (setq lay "contour-exist maj") (setq lay "contour-exist min")) (command "_.MOVE" ent "" '(0 0 0) '(0 0 1e99)) (command "_.MOVE" ent "" '(0 0 0) '(0 0 -1e99)) (if (and (= etype "POLYLINE") (= 8 (logand 8 (cdr (assoc 70 ed))))) (progn (command "_.EXPLODE" ent) (setq last_ss (ssget "P")) (command "_.PEDIT" (ssname last_ss 0) "_Y" "_J" last_ss "" "_L" "_ON" "")) (command "_.PEDIT" ent "_Y" "_L" "_ON" "")) (setq ent (entlast) ed (entget ent)) (setq ed (subst (cons 8 lay) (assoc 8 ed) ed)) (if rgb (if (assoc 420 ed) (setq ed (subst (cons 420 rgb) (assoc 420 ed) ed)) (setq ed (append ed (list (cons 420 rgb))))) (if (assoc 62 ed) (setq ed (subst '(62 . 256) (assoc 62 ed) ed)))) (if (assoc 48 ed) (setq ed (subst '(48 . 50.0) (assoc 48 ed) ed)) (setq ed (append ed '((48 . 50.0))))) (entmod ed) (ssadd ent ss_block) (setq len (vlax-curve-getDistAtParam ent (vlax-curve-getEndParam ent))) (if (= lay "contour-exist maj") (progn (setq dist 300.0) (while (< dist len) (setq pt (vlax-curve-getPointAtDist ent dist)) (ssadd (sep_make_contour_masked_txt (list (car pt) (cadr pt) 0.0) (rtos val 2 0) lay rgb) ss_block) (setq dist (+ dist 600.0)))) (progn (setq pt (vlax-curve-getPointAtDist ent (* len 0.1))) (ssadd (sep_make_contour_masked_txt (list (car pt) (cadr pt) 0.0) (rtos val 2 0) lay rgb) ss_block) (setq pt (vlax-curve-getPointAtDist ent (* len 0.9))) (ssadd (sep_make_contour_masked_txt (list (car pt) (cadr pt) 0.0) (rtos val 2 0) lay rgb) ss_block))) (setq i (1+ i))) (if (tblsearch "BLOCK" next_block_name) (command "_.BLOCK" next_block_name "_Y" '(0 0 0) ss_block "") (command "_.BLOCK" next_block_name '(0 0 0) ss_block "")) (command "_.INSERT" next_block_name '(0 0 0) 1 1 0) (entmod (subst (cons 8 "contour-exist maj") (assoc 8 (entget (entlast))) (entget (entlast)))) (setq ldata (tblnext "LAYER" T)) (while ldata (setq lname (cdr (assoc 2 ldata))) (if (wcmatch (strcase lname) "POLYLINE_*") (vl-cmdf "_.LAYDEL" "_N" lname "" "_Y")) (setq ldata (tblnext "LAYER"))) (command "_.PURGE" "_A" "*" "_N"))) (setvar "CMDECHO" old_echo) (princ))

;; --------------------------------------------------------------------
;;  4. POINT ENGINE & IMAGE CORE
;; --------------------------------------------------------------------

(defun sep_format_elev (z / v v_in total ft inch res p) (setq v z p _SEP_PREC) (if (= _SEP_FMT "F") (setq res (strcat (rtos (if _SEP_UNITS_FEET v (/ v 12.0)) 2 p) "'")) (progn (setq v_in (if _SEP_UNITS_FEET (* v 12.0) v) total (fix (+ v_in 0.5)) ft (/ total 12) inch (- total (* ft 12))) (setq res (strcat (itoa ft) "' - " (itoa inch) "\"")))) (strcat (if _SEP_PRE _SEP_PRE "") res (if _SEP_SUF _SEP_SUF "")))
(defun sep_make_mleader (arrow_pt txt th lbl_lay style rgb / en ed dogleg_pt) (setq dogleg_pt (list (+ (car arrow_pt) (* th 1.5)) (+ (cadr arrow_pt) (* th 1.5)) 0.0)) (command "_.MLEADER" "_non" arrow_pt "_non" dogleg_pt txt) (while (> (getvar "CMDACTIVE") 0) (command "")) (setq en (entlast)) (if (and en (setq ed (entget en)) (= (cdr (assoc 0 ed)) "MULTILEADER")) (progn (if (and rgb _SEP_HEATMAP) (if (assoc 420 ed) (setq ed (subst (cons 420 rgb) (assoc 420 ed) ed)) (setq ed (append ed (list (cons 420 rgb))))) (setq ed (append (vl-remove-if '(lambda (x) (= (car x) 420)) ed) (list (cons 62 256))))) (if (assoc 304 ed) (setq ed (subst (cons 304 (strcat "\\H" (rtos th 2 4) ";" txt)) (assoc 304 ed) ed))) (setq ed (subst '(40 . 1.0) (assoc 40 ed) ed)) (setq ed (subst (cons 41 th) (assoc 41 ed) ed)) (setq ed (subst (cons 44 th) (assoc 44 ed) ed)) (setq ed (subst (cons 140 th) (assoc 140 ed) ed)) (setq ed (subst '(146 . 2) (assoc 146 ed) ed)) (setq ed (subst '(147 . 2) (assoc 147 ed) ed)) (entmod ed) (entupd en))))
(defun sep_setup_sublayers (pt_lay / sl ll) (setq sl (strcat pt_lay "_SYMBOL") ll (strcat pt_lay "_LABEL")) (foreach lay (list sl ll) (if (not (tblsearch "LAYER" lay)) (entmakex (list '(0 . "LAYER") '(100 . "AcDbSymbolTableRecord") '(100 . "AcDbLayerTableRecord") (cons 2 lay) (cons 62 1) '(70 . 0))))) (list sl ll))
(defun sep_make_sym_block (th / bname half_w arm_h) (setq bname "SEP_CARET_BLOCK" half_w (* 1.0 th) arm_h (* half_w 0.75)) (if (tblsearch "BLOCK" bname) (command "_.PURGE" "_B" bname "_N")) (entmake (list '(0 . "BLOCK") (cons 2 bname) '(70 . 0) (cons 10 '(0 0 0)))) (entmake (list '(0 . "LINE") (cons 8 "0") (cons 10 (list (- half_w) arm_h 0.0)) (cons 11 '(0.0 0.0 0.0)))) (entmake (list '(0 . "LINE") (cons 8 "0") (cons 10 (list half_w arm_h 0.0)) (cons 11 '(0.0 0.0 0.0)))) (entmake '((0 . "ENDBLK"))) bname)

(defun sep_run_label (/ ss i ed pt_lay pt z zmin zmax pts th style arm_h old_os old_echo rgb txt sl ll c_block)
  (setq th _SEP_TH style _SEP_STYLE arm_h (* th 0.75)) (setq ss (if (and _SEP_FILTER_LAYER (/= _SEP_FILTER_LAYER "")) (ssget "X" (list '(0 . "POINT") (cons 8 (strcat _SEP_ELEV_LAYER _SEP_FILTER_LAYER)))) (ssget "X" (list '(0 . "POINT") (cons 8 (strcat _SEP_ELEV_LAYER "*")))))) (if (not ss) (progn (alert "No points found.") (exit))) (setq i 0 zmin 1e99 zmax -1e99 pts '()) (while (< i (sslength ss)) (setq ed (entget (ssname ss i)) pt (cdr (assoc 10 ed)) pt_lay (cdr (assoc 8 ed)) z (caddr pt)) (if (if _SEP_ZMIN (>= z _SEP_ZMIN) T) (progn (setq pts (cons (list pt pt_lay) pts)) (if (< z zmin) (setq zmin z)) (if (> z zmax) (setq zmax z)))) (setq i (1+ i))) (setq old_os (getvar "OSMODE") old_echo (getvar "CMDECHO")) (setvar "OSMODE" 0) (setvar "CMDECHO" 0) 
  (setq c_block "SEP_CARET_BLOCK") (if (tblsearch "BLOCK" c_block) (command "_.PURGE" "_B" c_block "_N")) (entmake (list '(0 . "BLOCK") (cons 2 c_block) '(70 . 0) (cons 10 '(0 0 0)))) (entmake (list '(0 . "LINE") (cons 8 "0") (cons 10 (list (- th) (* th 0.75) 0.0)) (cons 11 '(0.0 0.0 0.0)))) (entmake (list '(0 . "LINE") (cons 8 "0") (cons 10 (list th (* th 0.75) 0.0)) (cons 11 '(0.0 0.0 0.0)))) (entmake '((0 . "ENDBLK")))
  (foreach item pts (setq p (car item) p_lay (cadr item) z (caddr p) rgb (if _SEP_HEATMAP (sep_get_dynamic_rgb z zmin zmax) nil) txt (sep_format_elev z)) (setq sl (strcat p_lay "_SYMBOL") ll (strcat p_lay "_LABEL")) (foreach l (list sl ll) (if (not (tblsearch "LAYER" l)) (entmakex (list '(0 . "LAYER") '(100 . "AcDbSymbolTableRecord") '(100 . "AcDbLayerTableRecord") (cons 2 l) (cons 62 1) '(70 . 0))))) (if (= _SEP_MODE "M") (sep_make_mleader (list (car p) (cadr p) 0.0) txt th ll style rgb) (progn (entmakex (append (list '(0 . "INSERT") (cons 8 sl) (cons 2 c_block) (cons 10 (list (car p) (cadr p) 0.0)) '(41 . 1.0) '(42 . 1.0) '(43 . 1.0)) (if rgb (list (cons 420 rgb)) (list (cons 62 256))))) (entmakex (append (list '(0 . "MTEXT") '(100 . "AcDbEntity") (cons 8 ll) '(100 . "AcDbMText") (cons 10 (list (car p) (+ (cadr p) arm_h (* th 0.3)) 0.0)) (cons 40 th) (cons 7 style) (cons 71 8) (cons 1 txt)) (if rgb (list (cons 420 rgb)) (list (cons 62 256)))))))) (setvar "OSMODE" old_os) (setvar "CMDECHO" old_echo) (princ))

(defun sep_import_dxf_loop (/ d_file old_echo) (setq d_file (getfiled "Select DXF" (sep_fix_path _SEP_LAST_DIR) "dxf" 0)) (if (not d_file) (exit)) (setq _SEP_LAST_DIR (vl-filename-directory d_file) old_echo (getvar "CMDECHO")) (setvar "CMDECHO" 0) (command "_.INSERT" d_file '(0 0 0) 1 1 0) (command "_.EXPLODE" (entlast)) (setvar "CMDECHO" old_echo) (princ))

(defun sep_import_image (/ f_path f_name ins_pt sc_fac old_echo) (setq f_path (getfiled "Select Image" (sep_fix_path _SEP_LAST_DIR) "jpg;png;tif;bmp" 0)) (if (not f_path) (exit)) (setq _SEP_LAST_DIR (vl-filename-directory f_path)) (setq ins_pt (getpoint "\nInsertion Point <0,0>: ")) (if (not ins_pt) (setq ins_pt '(0 0 0))) (setq sc_fac (getreal "\nScale <1.0>: ")) (if (not sc_fac) (setq sc_fac 1.0)) (setq old_echo (getvar "CMDECHO")) (setvar "CMDECHO" 0) (if (not (tblsearch "LAYER" "SURV_REF_IMAGE")) (entmakex (list '(0 . "LAYER") '(100 . "AcDbSymbolTableRecord") '(100 . "AcDbLayerTableRecord") (cons 2 "SURV_REF_IMAGE") (cons 62 8) '(70 . 0)))) (command "._-IMAGE" "_Attach" f_path ins_pt sc_fac "0") (command "._CHANGE" (entlast) "" "_P" "_LA" "SURV_REF_IMAGE" "") (command "._DRAWORDER" (entlast) "" "_Back") (command "._-IMAGEADJUST" (entlast) "" "_Fade" "50") (setvar "CMDECHO" old_echo) (princ))

(defun sep_align_image (/ ent p1 p2 d1 d2 old_echo) (princ "\nSelect Image: ") (setq ent (ssget "_+.:E:S" '((0 . "IMAGE")))) (if ent (progn (setq ent (ssname ent 0) p1 (getpoint "\nPt 1 ON IMAGE: ") d1 (getpoint p1 "\nPt 1 CAD: ") p2 (getpoint "\nPoint 2 ON IMAGE: ") d2 (getpoint p2 "\nPoint 2 CAD: ")) (setq old_echo (getvar "CMDECHO")) (setvar "CMDECHO" 1) (command "_.ALIGN" ent "" p1 d1 p2 d2 "" "_Y") (setvar "CMDECHO" old_echo))) (princ))

;; --------------------------------------------------------------------
;;  5. MANAGEMENT COMMANDS
;; --------------------------------------------------------------------

(defun c:SURVEY_SYNC (/ ss i pt z txt lab_ss en ed search_dist) (setq search_dist 6.0) (setq ss (ssget "X" '((0 . "POINT")))) (if ss (progn (setq i 0) (while (< i (sslength ss)) (setq pt (cdr (assoc 10 (entget (ssname ss i)))) z (caddr pt) txt (sep_format_elev z) lab_ss (ssget "C" (list (- (car pt) search_dist) (- (cadr pt) search_dist)) (list (+ (car pt) search_dist) (+ (cadr pt) search_dist)) (list '(0 . "MULTILEADER,MTEXT") (cons 8 (strcat _SEP_ELEV_LAYER "*"))))) (if lab_ss (progn (setq en (ssname lab_ss 0) ed (entget en)) (if (= (cdr (assoc 0 ed)) "MULTILEADER") (entmod (subst (cons 304 (strcat "\\H6.0;" txt)) (assoc 304 ed) ed))) (if (= (cdr (assoc 0 ed)) "MTEXT") (entmod (subst (cons 1 txt) (assoc 1 ed) ed))))) (setq i (1+ i))) (princ (strcat "\nSynced.")))) (princ))

(defun c:SURVEY_CONSOLIDATE (/ ss base master_bname) (setq base _SEP_ELEV_LAYER master_bname (strcat base "_MASTER")) (setq ss (ssget "X" (list '(0 . "MULTILEADER,INSERT,MTEXT") (cons 8 (strcat base "*"))))) (if (not ss) (progn (alert "No labels found.") (exit))) (if (not (tblsearch "LAYER" master_bname)) (entmakex (list '(0 . "LAYER") '(100 . "AcDbSymbolTableRecord") '(100 . "AcDbLayerTableRecord") (cons 2 master_bname) (cons 62 7) '(70 . 0)))) (if (tblsearch "BLOCK" master_bname) (command "_.BLOCK" master_bname "_Y" '(0 0 0) ss "") (command "_.BLOCK" master_bname '(0 0 0) ss "")) (command "_.INSERT" master_bname '(0 0 0) 1 1 0) (entmod (subst (cons 8 master_bname) (assoc 8 (entget (entlast))) (entget (entlast)))) (princ "\nConsolidated.") (princ))

(defun c:SURVEY_ZSHIFT (/ ss i en ed pt shift) (setq shift (getreal "\nEnter elevation shift: ")) (if (and shift (setq ss (ssget "X" '((0 . "POINT"))))) (progn (setq i 0) (while (< i (sslength ss)) (setq en (ssname ss i) ed (entget en) pt (cdr (assoc 10 ed))) (entmod (subst (cons 10 (list (car pt) (cadr pt) (+ (caddr pt) shift))) (assoc 10 ed) ed)) (setq i (1+ i))) (alert "Shifted. Run PROCESS to update labels."))) (princ))

(defun c:SURVEY_UNDO () (setq ss (ssget "X" (list '(0 . "MULTILEADER,MTEXT,INSERT") (cons 8 (strcat _SEP_ELEV_LAYER "*"))))) (if ss (progn (setq i 0) (while (< i (sslength ss)) (entdel (ssname ss i)) (setq i (1+ i))) (princ "\nRemoved."))) (princ))

(defun sep_undo_selective (filter_str / ss i) (setq filter_str (if (or (not filter_str) (= filter_str "")) "*" filter_str)) (setq ss (ssget "X" (list '(0 . "MULTILEADER,MTEXT,INSERT") (cons 8 (strcat _SEP_ELEV_LAYER filter_str "*")) '(-4 . "<NOT") (cons 8 (strcat _SEP_ELEV_LAYER "_MASTER")) '(-4 . "NOT>")))) (if ss (progn (setq i 0) (while (< i (sslength ss)) (entdel (ssname ss i)) (setq i (1+ i))) (princ "\nCleared."))))

;; --------------------------------------------------------------------
;;  6. DIALOG SECTION
;; --------------------------------------------------------------------

(defun sep_write_dcl (/ f p q) 
  (setq p (strcat (getenv "TEMP") "\\survey_v26.dcl") q (chr 34)) 
  (setq f (open p "w")) 
  (write-line (strcat "survey_main : dialog { label = " q "Survey Suite v26.0" q ";") f) 
  (write-line " : row { : boxed_radio_column { label = \"Units\"; : radio_button { label = \"Inches\"; key = \"rb_in\"; } : radio_button { label = \"Feet\"; key = \"rb_ft\"; } }" f) 
  (write-line " : boxed_radio_column { label = \"Format\"; : radio_button { label = \"Architectural\"; key = \"rb_arch\"; } : radio_button { label = \"Decimal\"; key = \"rb_decft\"; } } }" f) 
  (write-line " : row { : boxed_column { label = \"Label Settings\"; : boxed_radio_row { label = \"Style\"; : radio_button { label = \"Caret\"; key = \"rb_caret\"; } : radio_button { label = \"Leader\"; key = \"rb_ml\"; } } : row { : text { label = \"Height:\"; } : edit_box { key = \"eb_th\"; width = 6; } : text { label = \"Prec:\"; } : edit_box { key = \"eb_prec\"; width = 4; } } }" f) 
  (write-line " : boxed_column { label = \"Text Customization\"; : row { : text { label = \"Prefix:\"; } : edit_box { key = \"eb_pre\"; } } : row { : text { label = \"Suffix:\"; } : edit_box { key = \"eb_suf\"; } } } }" f) 
  (write-line " : boxed_column { label = \"Filtering\"; : row { : text { label = \"Layer Suffix:\"; } : edit_box { key = \"eb_lay\"; } } : row { : text { label = \"Min Z:\"; } : edit_box { key = \"eb_zmin\"; } } }" f) 
  (write-line " : list_box { label = \"Text Style\"; key = \"lb_style\"; width = 25; height = 3; }" f) 
  (write-line " : toggle { label = \"Enable True Color Heatmap (Points only)\"; key = \"tg_heat\"; }" f) 
  (write-line " : spacer { height = 1; } : button { key = \"btn_run\"; label = \"PROCESS POINT LABELS\"; is_default = true; }" f) 
  (write-line " : row { : button { key = \"btn_import\"; label = \"Import DXF Points\"; } : button { key = \"btn_cont\"; label = \"Import DXF Contours\"; } }" f) 
  (write-line " : row { : button { key = \"btn_img\"; label = \"Attach Image\"; } : button { key = \"btn_align\"; label = \"Align Image\"; } }" f) 
  (write-line " : row { : button { key = \"btn_slope\"; label = \"SLOPE BLOCK TOOL\"; } }" f) 
  (write-line " : row { : button { key = \"btn_sync\"; label = \"Sync Elevs\"; } : button { key = \"btn_cons\"; label = \"Master Block\"; } : button { key = \"btn_undo\"; label = \"Remove Labels\"; } }" f) 
  (write-line " : button { key = \"btn_close\"; label = \"Close\"; is_cancel = true; } }" f) 
  (close f) p)

(defun sep_apply_dialog_settings (/ slist idx cur)
  (setq _SEP_UNITS_FEET (= (get_tile "rb_ft") "1") _SEP_FMT (if (= (get_tile "rb_decft") "1") "F" "A") 
        _SEP_MODE (if (= (get_tile "rb_ml") "1") "M" "C") _SEP_TH (distof (get_tile "eb_th") 2) 
        _SEP_PREC (atoi (get_tile "eb_prec")) _SEP_PRE (get_tile "eb_pre") _SEP_SUF (get_tile "eb_suf") 
        _SEP_FILTER_LAYER (get_tile "eb_lay") _SEP_ZMIN (distof (get_tile "eb_zmin") 2) 
        _SEP_HEATMAP (= (get_tile "tg_heat") "1")
  )
  (setq slist (sep_style_list))
  (setq _SEP_STYLE (nth (atoi (get_tile "lb_style")) slist))
)

(defun c:SURVEY (/ action slist idx cur dcl_id filter_str ss_prev ans dcl_path) (sep_init_globals) (setq dcl_path (sep_write_dcl)) (setq dcl_id (load_dialog dcl_path)) (if (not (new_dialog "survey_main" dcl_id)) (exit)) (if _SEP_UNITS_FEET (set_tile "rb_ft" "1") (set_tile "rb_in" "1")) (if (= _SEP_FMT "F") (set_tile "rb_decft" "1") (set_tile "rb_arch" "1")) (if (= _SEP_MODE "M") (set_tile "rb_ml" "1") (set_tile "rb_caret" "1")) (set_tile "eb_th" (rtos _SEP_TH 2 2)) (set_tile "eb_prec" (itoa _SEP_PREC)) (set_tile "eb_pre" _SEP_PRE) (set_tile "eb_suf" _SEP_SUF) (set_tile "eb_lay" _SEP_FILTER_LAYER) (set_tile "tg_heat" (if _SEP_HEATMAP "1" "0")) (setq slist (sep_style_list) idx 0 cur 0) (start_list "lb_style") (foreach s slist (add_list s) (if (= (strcase s) (strcase _SEP_STYLE)) (setq cur idx)) (setq idx (1+ idx))) (end_list) (set_tile "lb_style" (itoa cur))
  (action_tile "btn_run" "(progn (sep_apply_dialog_settings) (done_dialog) (setq action \"Run\"))")
  (action_tile "btn_import" "(progn (done_dialog) (setq action \"Import\"))") (action_tile "btn_cont" "(progn (done_dialog) (setq action \"Contours\"))") (action_tile "btn_img" "(progn (done_dialog) (setq action \"Image\"))") (action_tile "btn_align" "(progn (done_dialog) (setq action \"Align\"))") (action_tile "btn_slope" "(progn (done_dialog) (setq action \"Slope\"))") (action_tile "btn_sync" "(progn (done_dialog) (setq action \"Sync\"))") (action_tile "btn_cons" "(progn (done_dialog) (setq action \"Cons\"))") (action_tile "btn_undo" "(progn (done_dialog) (setq action \"Undo\"))")
  (start_dialog) (unload_dialog dcl_id)
  (cond 
    ((= action "Run") (setq filter_str (if (or (not _SEP_FILTER_LAYER) (= _SEP_FILTER_LAYER "")) "*" _SEP_FILTER_LAYER)) (setq ss_prev (ssget "X" (list '(0 . "MULTILEADER,MTEXT,INSERT") (cons 8 (strcat _SEP_ELEV_LAYER filter_str "*")) '(-4 . "<NOT") (cons 8 (strcat _SEP_ELEV_LAYER "_MASTER")) '(-4 . "NOT>")))) (if ss_prev (progn (initget "Replace Append Cancel") (setq ans (getkword "\nExisting labels found. [R]eplace, [A]ppend, or [C]ancel? <Replace>: ")) (cond ((or (not ans) (= ans "Replace")) (sep_undo_selective _SEP_FILTER_LAYER) (sep_run_label)) ((= ans "Append") (sep_run_label)) (T (princ "\nCancelled.")))) (sep_run_label)))
    ((= action "Image") (sep_import_image)) ((= action "Align") (sep_align_image)) ((= action "Import") (sep_import_dxf_loop)) ((= action "Contours") (sep_import_contours)) ((= action "Slope") (sep_slope_tool)) ((= action "Sync") (c:SURVEY_SYNC)) ((= action "Cons") (c:SURVEY_CONSOLIDATE)) ((= action "Undo") (c:SURVEY_UNDO))) (princ))

(princ "\nSurvey Suite v26.0 Loaded. Type SURVEY to start.") (princ)