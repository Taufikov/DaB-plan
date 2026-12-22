;;; ==========================================================================
;;; BVR.LSP  v1.3 - проектирование сетки скважин БВР по ЦММ
;;;   BVR    - расстановка скважин в контуре блока, расчёт глубин по ЦММ
;;;   BVRUPD - пересчёт выбранных скважин после переноса/удаления
;;;   BVRADD - добавить скважины вручную с перенумерацией блока
;;;   BVRNUM - перенумеровать блок по рядам
;;;   BVRTAB - ведомость (таблица в чертеже, CSV, файл разбивки)
;;; Единицы чертежа - метры. Скважины вертикальные.
;;; Глубина = Z устья (по ЦММ) - горизонт + перебур
;;; Файл в кодировке Windows-1251.
;;; ==========================================================================
(vl-load-com)

;;; ---------- Настройки -----------------------------------------------------
(setq *bvr:def*
  '(("a" . "3") ("b" . "3.5") ("stag" . "0") ("sub" . "1") ("hor" . "")
    ("dia" . "115") ("ins" . "0") ("mind" . "1") ("pre" . "") ("num" . "1")
    ("txt" . "0.5") ("snake" . "0") ("rep" . "1") ("corner" . "0")))

(defun bvr:load-set ()
  (mapcar '(lambda (d / v)
             (setq v (getenv (strcat "BVR_" (car d))))
             (cons (car d) (if v v (cdr d))))
          *bvr:def*))

(defun bvr:save-set (s)
  (foreach d s (setenv (strcat "BVR_" (car d)) (cdr d))))

;; строка -> число (понимает запятую), nil если не число
(defun bvr:num (s)
  (distof (vl-string-translate "," "." (vl-string-trim " " s)) 2))

(defun bvr:get (k s) (cdr (assoc k s)))
(defun bvr:getn (k s) (bvr:num (bvr:get k s)))
(defun bvr:r (x n) (rtos x 2 n))
;; глубина округляется до 0.1 м, чтобы сумма по ведомости сходилась с итогом
(defun bvr:r1 (x) (/ (fix (+ (* x 10.0) 0.5)) 10.0))

(defun bvr:yes (msg / k)
  (initget "Да Нет _Yes No")
  (setq k (getkword (strcat "\n" msg " [Да/Нет] <Да>: ")))
  (/= k "No"))

;;; ---------- Служебное: ошибки, отмена -------------------------------------
(defun bvr:begin ()
  (setq *bvr:dz* (getvar "DIMZIN"))
  (setvar "DIMZIN" 0)
  (vla-startundomark (vla-get-activedocument (vlax-get-acad-object))))

(defun bvr:end ()
  (if *bvr:dz* (setvar "DIMZIN" *bvr:dz*))
  (setq *bvr:dz* nil)
  (vla-endundomark (vla-get-activedocument (vlax-get-acad-object)))
  (princ))

(defun bvr:err (msg)
  (if (not (wcmatch (strcase msg) "*CANCEL*,*QUIT*,*EXIT*,*ПРЕРВ*,*ОТМЕН*"))
    (princ (strcat "\nОшибка BVR: " msg)))
  (bvr:end))

;;; ---------- Контур блока --------------------------------------------------
;; вершины полилинии: список (x y z bulge) в МСК
(defun bvr:verts (en / d v r z sgn p e f)
  (setq d (entget en)
        sgn (if (and (assoc 210 d) (< (nth 3 (assoc 210 d)) 0)) -1.0 1.0))
  (if (= (cdr (assoc 0 d)) "LWPOLYLINE")
    (progn
      (setq z (if (assoc 38 d) (cdr (assoc 38 d)) 0.0))
      (foreach g d
        (cond
          ((= (car g) 10)
           (setq p (trans (list (cadr g) (caddr g) z) en 0)
                 r (cons (list (car p) (cadr p) (caddr p) 0.0) r)))
          ((and (= (car g) 42) r)
           (setq v (car r)
                 r (cons (list (car v) (cadr v) (caddr v) (* sgn (cdr g))) (cdr r)))))))
    (progn
      (setq e (entnext en))
      (while (and e (= (cdr (assoc 0 (setq d (entget e)))) "VERTEX"))
        (setq f (if (assoc 70 d) (cdr (assoc 70 d)) 0))
        ;; пропуск управляющих точек сплайна и описаний граней
        (if (and (= (logand f 16) 0) (/= (logand f 192) 128))
          (progn
            (setq p (cdr (assoc 10 d)))
            (if (= (logand f 224) 0) (setq p (trans p en 0)))
            (setq r (cons (list (car p) (cadr p) (caddr p)
                                (if (assoc 42 d) (* sgn (cdr (assoc 42 d))) 0.0))
                          r))))
        (setq e (entnext e)))))
  (reverse r))

;; дуговой сегмент -> промежуточные точки
(defun bvr:arc (p q b / th n dx dy k cx cy r a0 i res)
  (setq th (* 4.0 (atan b))
        n  (1+ (fix (/ (abs th) 0.1)))
        dx (- (car q) (car p)) dy (- (cadr q) (cadr p))
        k  (/ (- 1.0 (* b b)) (* 4.0 b))
        cx (- (/ (+ (car p) (car q)) 2.0) (* dy k))
        cy (+ (/ (+ (cadr p) (cadr q)) 2.0) (* dx k))
        r  (distance (list cx cy) (list (car p) (cadr p)))
        a0 (atan (- (cadr p) cy) (- (car p) cx))
        i  1)
  (while (< i n)
    (setq res (cons (list (+ cx (* r (cos (+ a0 (/ (* th i) n)))))
                          (+ cy (* r (sin (+ a0 (/ (* th i) n))))))
                    res)
          i (1+ i)))
  (reverse res))

(defun bvr:area (pl / s p)
  (setq s 0.0 p (last pl))
  (foreach q pl
    (setq s (+ s (- (* (- (car p) (caar pl)) (- (cadr q) (cadar pl)))
                    (* (- (car q) (caar pl)) (- (cadr p) (cadar pl)))))
          p q))
  (/ s 2.0))

;; контур: список (x y), обход против часовой стрелки
(defun bvr:poly (en / vs r i n p q)
  (setq vs (bvr:verts en) n (length vs) i 0)
  (foreach p vs
    (setq q (nth (rem (1+ i) n) vs))
    (if (> (distance (list (car p) (cadr p)) (list (car q) (cadr q))) 1e-6)
      (progn
        (setq r (cons (list (car p) (cadr p)) r))
        (if (> (abs (cadddr p)) 1e-9)
          (foreach m (bvr:arc p q (cadddr p)) (setq r (cons m r))))))
    (setq i (1+ i)))
  (setq r (reverse r))
  (if (and (> (length r) 2) (< (bvr:area r) 0)) (reverse r) r))

(defun bvr:pick-poly (msg / s en pl)
  (while (and (null pl) (progn (setvar "ERRNO" 0) (setq s (entsel msg)) (or s (= (getvar "ERRNO") 7))))
    (if s
      (progn
        (setq en (car s))
        (if (member (cdr (assoc 0 (entget en))) '("LWPOLYLINE" "POLYLINE"))
          (progn
            (setq pl (bvr:poly en))
            (if (or (< (length pl) 3) (< (abs (bvr:area pl)) 0.01))
              (progn (setq pl nil) (princ "\nКонтур вырожден (меньше трёх вершин или нулевая площадь)."))
              (if (= (logand 1 (cdr (assoc 70 (entget en)))) 0)
                (princ "\nПолилиния не замкнута - замыкаю условно по последней стороне."))))
          (princ "\nНужна полилиния.")))
      (princ "\nНичего не выбрано, повторите.")))
  (if pl (cons en pl)))

;; точка в контуре с отступом ins от границы
(defun bvr:in (x y pl ins / p in dmin d dx dy l2 u ex ey)
  (setq p (last pl) dmin 1e99)
  (foreach q pl
    (if (/= (> (cadr p) y) (> (cadr q) y))
      (if (< x (+ (car p) (/ (* (- y (cadr p)) (- (car q) (car p))) (- (cadr q) (cadr p)))))
        (setq in (not in))))
    (setq dx (- (car q) (car p)) dy (- (cadr q) (cadr p))
          l2 (+ (* dx dx) (* dy dy))
          u  (/ (+ (* (- x (car p)) dx) (* (- y (cadr p)) dy)) l2)
          u  (max 0.0 (min 1.0 u))
          ex (- x (+ (car p) (* u dx)))
          ey (- y (+ (cadr p) (* u dy)))
          d  (+ (* ex ex) (* ey ey))
          p  q)
    (if (< d dmin) (setq dmin d)))
  (setq dmin (sqrt dmin))
  (cond ((< dmin (- ins 1e-4)) nil)
        ((< dmin 1e-4) T)
        (T in)))

(defun bvr:bbox (pl / x1 x2 y1 y2)
  (setq x1 (apply 'min (mapcar 'car pl)) x2 (apply 'max (mapcar 'car pl))
        y1 (apply 'min (mapcar 'cadr pl)) y2 (apply 'max (mapcar 'cadr pl)))
  (list x1 y1 x2 y2))

;;; ---------- ЦММ: триангуляция Делоне --------------------------------------
;; треугольник: (p1 p2 p3 cx cy r2), точка: (x y z idx)
(defun bvr:circ (a b c / bx by cx cy d b2 c2 ux uy)
  (setq bx (- (car b) (car a)) by (- (cadr b) (cadr a))
        cx (- (car c) (car a)) cy (- (cadr c) (cadr a))
        d  (* 2.0 (- (* bx cy) (* by cx))))
  (if (equal d 0.0 1e-14)
    (list a b c (car a) (cadr a) 1e60)
    (progn
      (setq b2 (+ (* bx bx) (* by by)) c2 (+ (* cx cx) (* cy cy))
            ux (/ (- (* cy b2) (* by c2)) d)
            uy (/ (- (* bx c2) (* cx b2)) d))
      (list a b c (+ (car a) ux) (+ (cadr a) uy) (+ (* ux ux) (* uy uy))))))

(defun bvr:real-tri (tr)
  (and (>= (cadddr (car tr)) 0) (>= (cadddr (cadr tr)) 0) (>= (cadddr (caddr tr)) 0)))

(defun bvr:delaunay (pts / i srt m opn new done eds x y dx dy r2 k old cnt)
  ;; микросдвиг (до 0.1 мм) - устойчивость на регулярных сетках
  (setq i 0 m 1.0)
  (foreach p pts
    (setq srt (cons (list (+ (car p)  (* 1e-8 (rem (* (rem i 9973) 7919) 10007)))
                          (+ (cadr p) (* 1e-8 (rem (* (rem i 9949) 6101) 10009)))
                          (caddr p) i)
                    srt)
          m (max m (abs (car p)) (abs (cadr p)))
          i (1+ i)))
  (setq srt (vl-sort srt '(lambda (a b) (< (car a) (car b))))
        m   (* m 1000.0)
        opn (list (bvr:circ (list (- (* 3.0 m)) (- m) 0.0 -1)
                            (list (* 3.0 m) (- m) 0.0 -2)
                            (list 0.0 (* 3.0 m) 0.0 -3)))
        cnt 0)
  (foreach p srt
    (setq x (car p) y (cadr p) eds nil new nil cnt (1+ cnt))
    (if (= (rem cnt 1000) 0) (princ (strcat "\rТриангуляция: " (itoa cnt) " точек...")))
    (foreach tr opn
      (setq dx (- x (nth 3 tr)) dy (- y (nth 4 tr)) r2 (nth 5 tr))
      (cond
        ((and (> dx 0) (> (* dx dx) r2))
         (if (bvr:real-tri tr) (setq done (cons tr done))))
        ((> (+ (* dx dx) (* dy dy)) r2) (setq new (cons tr new)))
        (T
         (foreach e (list (list (car tr) (cadr tr)) (list (cadr tr) (caddr tr)) (list (caddr tr) (car tr)))
           (setq k (list (min (cadddr (car e)) (cadddr (cadr e)))
                         (max (cadddr (car e)) (cadddr (cadr e)))))
           (if (setq old (assoc k eds))
             (setq eds (vl-remove old eds))
             (setq eds (cons (cons k e) eds)))))))
    (foreach e eds (setq new (cons (bvr:circ (cadr e) (caddr e) p) new)))
    (setq opn new))
  (foreach tr opn (if (bvr:real-tri tr) (setq done (cons tr done))))
  done)

;; удаление точек, совпадающих в плане (ближе 1 мм)
(defun bvr:dedupe (pts / res near dup)
  (foreach p (vl-sort pts '(lambda (a b) (< (car a) (car b))))
    (setq near (vl-remove-if '(lambda (q) (> (- (car p) (car q)) 0.001)) near)
          dup  (vl-some '(lambda (q) (< (abs (- (cadr p) (cadr q))) 0.001)) near))
    (if (not dup) (setq near (cons p near) res (cons p res))))
  res)

;; грань для поиска: (xmin xmax ymin ymax p1 p2 p3), nil - вне окна bb или вертикальная
(defun bvr:face (a b c bb / x1 x2 y1 y2)
  (setq x1 (min (car a) (car b) (car c)) x2 (max (car a) (car b) (car c))
        y1 (min (cadr a) (cadr b) (cadr c)) y2 (max (cadr a) (cadr b) (cadr c)))
  (if (and (<= x1 (caddr bb)) (>= x2 (car bb)) (<= y1 (cadddr bb)) (>= y2 (cadr bb))
           (> (abs (- (* (- (car b) (car a)) (- (cadr c) (cadr a)))
                      (* (- (cadr b) (cadr a)) (- (car c) (car a))))) 1e-9))
    (list x1 x2 y1 y2 a b c)))

;; чтение выбора. Результат: (тип данные ox oy zmin zmax)
(defun bvr:dtm (ss skip pl / bb lb mrg ox oy i en d ty surf pts faces f n0 skp p4 z1 z2 w add loc)
  (setq bb (bvr:bbox pl) ox (car bb) oy (cadr bb)
        lb (list 0.0 0.0 (- (caddr bb) ox) (- (cadddr bb) oy))
        mrg (max 50.0 (+ (caddr lb) (cadddr lb)))
        i 0 n0 0 skp 0)
  (defun loc (p) (list (- (car p) ox) (- (cadr p) oy) (caddr p)))
  (defun add (p)
    (setq p (loc p))
    (if (and (> (car p) (- mrg)) (> (cadr p) (- mrg))
             (< (car p) (+ (caddr lb) mrg)) (< (cadr p) (+ (cadddr lb) mrg)))
      (progn (if (equal (caddr p) 0.0 1e-9) (setq n0 (1+ n0)))
             (setq pts (cons p pts)))))
  (while (< i (sslength ss))
    (setq en (ssname ss i) d (entget en) ty (cdr (assoc 0 d)) i (1+ i))
    (cond
      ((or (equal en skip) (wcmatch (strcase (cdr (assoc 8 d))) "BVR_*")) nil)
      ((member ty '("AECC_TIN_SURFACE" "AECC_GRID_SURFACE")) (setq surf en))
      ((= ty "3DFACE")
       (setq p4 (mapcar '(lambda (g) (loc (cdr (assoc g d)))) '(10 11 12 13)))
       (if (setq f (bvr:face (car p4) (cadr p4) (caddr p4) lb)) (setq faces (cons f faces)))
       (if (and (not (equal (caddr p4) (cadddr p4) 1e-6))
                (setq f (bvr:face (car p4) (caddr p4) (cadddr p4) lb)))
         (setq faces (cons f faces))))
      ((= ty "POINT") (add (cdr (assoc 10 d))))
      ((= ty "INSERT") (add (trans (cdr (assoc 10 d)) en 0)))
      ((= ty "LINE") (add (cdr (assoc 10 d))) (add (cdr (assoc 11 d))))
      ((member ty '("LWPOLYLINE" "POLYLINE")) (foreach v (bvr:verts en) (add v)))
      (T (setq skp (1+ skp)))))
  (if (> skp 0) (princ (strcat "\nПропущено объектов неподдерживаемых типов: " (itoa skp))))
  (cond
    (surf
     (princ "\nИсточник ЦММ: поверхность Civil 3D.")
     (list 'CIV (vlax-ename->vla-object surf) 0.0 0.0 nil nil))
    (T
     (if faces
       (princ (strcat "\nИсточник ЦММ: 3D-грани, в зоне блока " (itoa (length faces)) "."))
       (progn
         (if (and (> n0 0) (< n0 (length pts))
                  (bvr:yes (strcat "Точек с отметкой ровно 0: " (itoa n0) ". Исключить их из ЦММ?")))
           (setq pts (vl-remove-if '(lambda (p) (equal (caddr p) 0.0 1e-9)) pts)))
         (setq pts (bvr:dedupe pts))
         (if (> (length pts) 2)
           (progn
             (princ (strcat "\nИсточник ЦММ: точки/линии, " (itoa (length pts)) " точек. Строю триангуляцию..."))
             (foreach tr (bvr:delaunay pts)
               (if (setq f (bvr:face (car tr) (cadr tr) (caddr tr) lb)) (setq faces (cons f faces))))))))
     (if faces
       (progn
         (setq z1 1e99 z2 -1e99)
         (foreach f faces
           (foreach p (cddddr f) (setq z1 (min z1 (caddr p)) z2 (max z2 (caddr p)))))
         (list 'TIN faces ox oy z1 z2))))))

;; отметка ЦММ в точке, nil вне модели
(defun bvr:z (x y dtm / r fs f a b c d u v z)
  (if (= (car dtm) 'CIV)
    (progn
      (setq r (vl-catch-all-apply 'vlax-invoke-method (list (cadr dtm) 'FindElevationAtXY x y)))
      (cond ((vl-catch-all-error-p r) nil)
            ((= (type r) 'VARIANT) (vlax-variant-value r))
            (T r)))
    (progn
      (setq x (- x (caddr dtm)) y (- y (cadddr dtm)) fs (cadr dtm))
      (while (and fs (null z))
        (setq f (car fs) fs (cdr fs))
        (if (and (>= x (- (car f) 0.001)) (<= x (+ (cadr f) 0.001))
                 (>= y (- (caddr f) 0.001)) (<= y (+ (cadddr f) 0.001)))
          (progn
            (setq a (nth 4 f) b (nth 5 f) c (nth 6 f)
                  d (- (* (- (car b) (car a)) (- (cadr c) (cadr a)))
                       (* (- (car c) (car a)) (- (cadr b) (cadr a))))
                  u (/ (- (* (- x (car a)) (- (cadr c) (cadr a)))
                          (* (- (car c) (car a)) (- y (cadr a)))) d)
                  v (/ (- (* (- (car b) (car a)) (- y (cadr a)))
                          (* (- x (car a)) (- (cadr b) (cadr a)))) d))
            (if (and (> u -1e-4) (> v -1e-4) (< (+ u v) 1.0001))
              (setq z (+ (caddr a) (* u (- (caddr b) (caddr a))) (* v (- (caddr c) (caddr a)))))))))
      z)))

(defun bvr:pick-dtm (skip pl / ss r)
  (princ (strcat "\nВыберите ЦММ (поверхность Civil 3D, 3D-грани, точки, блоки пикетов, горизонтали): "))
  (if (setq ss (ssget))
    (if (setq r (bvr:dtm ss skip pl))
      r
      (progn (princ "\nВ зоне контура нет данных ЦММ.") nil))
    (progn (princ "\nЦММ не выбрана.") nil)))

;;; ---------- Сетка ---------------------------------------------------------
;; автопривязка: самая длинная сторона -> (базовая точка, угол ряда)
(defun bvr:auto-base (pl ins / p l best a)
  (setq p (last pl) best -1.0)
  (foreach q pl
    (if (> (setq l (distance p q)) best) (setq best l a (list p (angle p q))))
    (setq p q))
  (list (polar (polar (car a) (cadr a) ins) (+ (cadr a) (/ pi 2)) ins) (cadr a)))

(defun bvr:floor (x / i) (setq i (fix x)) (if (< x i) (1- i) i))

;; точки сетки: список рядов, ряд - список (x y)
(defun bvr:grid (pl base ang a b stag ins snake corner / cs sn uv u1 u2 v1 v2 j j2 i i2 off x y row rows u v)
  (setq cs (cos ang) sn (sin ang)
        uv (mapcar '(lambda (p / dx dy)
                      (setq dx (- (car p) (car base)) dy (- (cadr p) (cadr base)))
                      (list (+ (* dx cs) (* dy sn)) (- (* dy cs) (* dx sn)))) pl)
        u1 (apply 'min (mapcar 'car uv)) u2 (apply 'max (mapcar 'car uv))
        v1 (apply 'min (mapcar 'cadr uv)) v2 (apply 'max (mapcar 'cadr uv))
        j  (bvr:floor (/ v1 b)) j2 (1+ (bvr:floor (/ v2 b))))
  (while (<= j j2)
    (setq off (if (and stag (= (abs (rem j 2)) 1)) (/ a 2.0) 0.0)
          i   (1- (bvr:floor (/ u1 a))) i2 (1+ (bvr:floor (/ u2 a)))
          v   (* j b) row nil)
    (while (<= i i2)
      (setq u (+ (* i a) off)
            x (+ (car base) (- (* u cs) (* v sn)))
            y (+ (cadr base) (+ (* u sn) (* v cs)))
            i (1+ i))
      (if (bvr:in x y pl ins) (setq row (cons (list x y) row))))
    (if row (setq rows (cons (reverse row) rows)))
    (setq j (1+ j)))
  (bvr:order (reverse rows) cs sn corner snake))

;; порядок нумерации от угла чертежа: 0 верх-лево, 1 верх-право, 2 низ-лево, 3 низ-право
;; на входе ряды по возрастанию v, точки в ряду - по возрастанию u
(defun bvr:order (rows cs sn corner snake / dx dy ku kv n res)
  (setq dx (if (member corner '(0 2)) -1.0 1.0)
        dy (if (member corner '(0 1)) 1.0 -1.0))
  ;; ряд ближе к горизонтали - по нему решает лево/право, иначе верх/низ
  (if (>= (abs cs) (abs sn))
    (setq ku (* cs dx) kv (* cs dy))
    (setq ku (* sn dy) kv (- (* sn dx))))
  (if (> kv 0) (setq rows (reverse rows)))
  (setq n 0)
  (foreach r rows
    (if (> ku 0) (setq r (reverse r)))
    (if (and snake (= (rem n 2) 1)) (setq r (reverse r)))
    (setq res (cons r res) n (1+ n)))
  (reverse res))

;;; ---------- Черчение ------------------------------------------------------
(defun bvr:layer (n col)
  (if (not (tblsearch "LAYER" n))
    (entmake (list '(0 . "LAYER") '(100 . "AcDbSymbolTableRecord") '(100 . "AcDbLayerTableRecord")
                   (cons 2 n) '(70 . 0) (cons 62 col) '(6 . "Continuous")))))

(defun bvr:prep ()
  (bvr:layer "BVR_HOLE" 1) (bvr:layer "BVR_NUM" 7) (bvr:layer "BVR_DEPTH" 5)
  (bvr:layer "BVR_NOZ" 6) (bvr:layer "BVR_TABLE" 7)
  (regapp "BVR")
  (if (not (tblsearch "STYLE" "BVR"))
    (entmake '((0 . "STYLE") (100 . "AcDbSymbolTableRecord") (100 . "AcDbTextStyleTableRecord")
               (2 . "BVR") (70 . 0) (40 . 0.0) (41 . 1.0) (50 . 0.0) (71 . 0) (42 . 2.5)
               (3 . "arial.ttf") (4 . "")))))

;; блок скважины: ось длиной 1 вниз (масштаб Z = глубина), круг диаметра, условный знак
(defun bvr:block (dia h / n)
  (setq n (strcat "BVR_D" (itoa (fix (+ 0.5 dia))) "_S" (itoa (fix (+ 0.5 (* 1000 h))))))
  (if (not (tblsearch "BLOCK" n))
    (progn
      (entmake (list '(0 . "BLOCK") (cons 2 n) '(70 . 2) '(10 0.0 0.0 0.0)))
      (entmake (list '(0 . "CIRCLE") '(8 . "0") '(10 0.0 0.0 0.0) (cons 40 (/ dia 2000.0))))
      (entmake (list '(0 . "CIRCLE") '(8 . "0") '(10 0.0 0.0 0.0) (cons 40 (* 0.5 h))))
      (entmake (list '(0 . "LINE") '(8 . "0") '(10 0.0 0.0 0.0) '(11 0.0 0.0 -1.0)))
      (foreach a '(("NUM" "Номер" 0 0.4) ("DEPTH" "Глубина, м" 0 -1.4) ("Z_TOP" "Отметка устья" 1 0)
                   ("Z_BOT" "Отметка забоя" 1 0) ("HOR" "Горизонт" 1 0) ("SUB" "Перебур, м" 1 0)
                   ("DIA" "Диаметр, мм" 1 0))
        (entmake (list '(0 . "ATTDEF") '(8 . "0") (list 10 (* 0.8 h) (* h (nth 3 a)) 0.0)
                       (cons 40 h) '(1 . "") '(7 . "BVR")
                       (cons 3 (cadr a)) (cons 2 (car a)) (cons 70 (caddr a)))))
      (entmake '((0 . "ENDBLK")))))
  n)

(defun bvr:attr (x y z h tag val lay flag)
  (entmake (list '(0 . "ATTRIB") (cons 8 lay) (list 10 x y z) (cons 40 h)
                 (cons 1 val) '(7 . "BVR") (cons 2 tag) (cons 70 flag))))

;; запись скважины h: (номер x y z горизонт перебур диаметр глубина)
(defun bvr:draw-hole (blk r h xd / x y z)
  (setq x (cadr r) y (caddr r) z (nth 3 r))
  (entmake (list '(0 . "INSERT") '(8 . "BVR_HOLE") '(66 . 1) (cons 2 blk) (list 10 x y z)
                 '(41 . 1.0) '(42 . 1.0) (cons 43 (nth 7 r)) '(50 . 0.0) (bvr:xdg xd)))
  (bvr:attr (+ x (* 0.8 h)) (+ y (* 0.4 h)) z h "NUM" (car r) "BVR_NUM" 0)
  (bvr:attr (+ x (* 0.8 h)) (- y (* 1.4 h)) z h "DEPTH" (bvr:r (nth 7 r) 1) "BVR_DEPTH" 0)
  (foreach a (list (cons "Z_TOP" (bvr:r z 3))
                   (cons "Z_BOT" (bvr:r (- (nth 4 r) (nth 5 r)) 3))
                   (cons "HOR" (bvr:r (nth 4 r) 3)) (cons "SUB" (bvr:r (nth 5 r) 3))
                   (cons "DIA" (bvr:r (nth 6 r) 1)))
    (bvr:attr x y z h (car a) (cdr a) "BVR_HOLE" 1))
  (entmake '((0 . "SEQEND") (8 . "BVR_HOLE"))))

;;; ---------- Чтение скважин из чертежа -------------------------------------
(defun bvr:atts (en / e d r)
  (setq e (entnext en))
  (while (and e (= (cdr (assoc 0 (setq d (entget e)))) "ATTRIB"))
    (setq r (cons (list (cdr (assoc 2 d)) (cdr (assoc 1 d)) e) r) e (entnext e)))
  r)

;; число в конце номера: "Б2-15" -> 15
(defun bvr:tail (s / i c)
  (setq i (strlen s))
  (while (and (> i 0) (setq c (ascii (substr s i 1))) (>= c 48) (<= c 57)) (setq i (1- i)))
  (atoi (substr s (1+ i))))

(defun bvr:read-hole (en / at p g)
  (setq at (bvr:atts en) p (cdr (assoc 10 (entget en))))
  (defun g (k / v) (if (setq v (assoc k at)) (bvr:num (cadr v))))
  (if (and (assoc "NUM" at) (g "HOR") (g "SUB") (g "DIA"))
    (list (cadr (assoc "NUM" at)) (car p) (cadr p) (caddr p) (g "HOR") (g "SUB") (g "DIA")
          (bvr:r1 (+ (- (caddr p) (g "HOR")) (g "SUB"))) en)))

;; все скважины BVR в пространстве модели
(defun bvr:all-holes (/ ss i h r)
  (setq ss (ssget "_X" '((0 . "INSERT") (2 . "BVR_D*") (410 . "Model"))) i 0)
  (if ss
    (while (< i (sslength ss))
      (if (setq h (bvr:read-hole (ssname ss i))) (setq r (cons h r)))
      (setq i (1+ i))))
  r)

(defun bvr:pre (s) (substr s 1 (strlen (vl-string-right-trim "0123456789" s))))

;; скважины блока = скважины с тем же префиксом номера
(defun bvr:group (pre)
  (vl-remove-if-not '(lambda (h) (= (bvr:pre (car h)) pre)) (bvr:all-holes)))

;; параметры сетки из XDATA: (угол шаг_рядов угол_нумерации змейка)
(defun bvr:xd (en / x)
  (if (setq x (cdr (assoc -3 (entget en '("BVR")))))
    (mapcar 'cdr (cdar x))))

(defun bvr:xdg (v)
  (list -3 (list "BVR" (cons 1040 (car v)) (cons 1040 (cadr v))
                 (cons 1070 (caddr v)) (cons 1070 (cadddr v)))))

(defun bvr:median (l / n)
  (setq l (vl-sort l '<) n (length l))
  (if (> n 0) (nth (/ n 2) l)))

;; для скважин без XDATA (построенных до v1.3): угол ряда по ближайшим соседям
(defun bvr:guess (hs / d dd a k bins e kr sum cnt ang cs sn vs pv gaps b st)
  (foreach h hs
    (setq d 1e99 a nil)
    (foreach q hs
      (if (and (not (eq h q))
               (< (setq dd (distance (list (cadr h) (caddr h)) (list (cadr q) (caddr q)))) d)
               (> dd 0.01))
        (setq d dd a (angle (list (cadr h) (caddr h)) (list (cadr q) (caddr q))))))
    (if a
      (progn
        (if (>= a pi) (setq a (- a pi)))
        (setq k (rem (fix (+ (* a (/ 180.0 pi)) 0.5)) 180))
        (if (setq e (assoc k bins))
          (setq bins (subst (cons k (cons a (cdr e))) e bins))
          (setq bins (cons (list k a) bins))))))
  (setq e (car (vl-sort bins '(lambda (x y) (> (length x) (length y))))))
  (if e
    (progn
      (setq kr (* (car e) (/ pi 180.0)) sum 0.0 cnt 0)
      (foreach a (cdr e)
        (setq dd (- a kr))
        (if (> dd (/ pi 2)) (setq dd (- dd pi)))
        (if (< dd (/ pi -2)) (setq dd (+ dd pi)))
        (setq sum (+ sum dd) cnt (1+ cnt)))
      (setq ang (+ kr (/ sum cnt))))
    (setq ang 0.0))
  (setq cs (cos ang) sn (sin ang)
        vs (vl-sort (mapcar '(lambda (h) (- (* (caddr h) cs) (* (cadr h) sn))) hs) '<))
  (foreach v vs (if (and pv (> (- v pv) 0.3)) (setq gaps (cons (- v pv) gaps))) (setq pv v))
  (setq b (if gaps (bvr:median gaps) 1000.0) st (bvr:load-set))
  (list ang b (atoi (bvr:get "corner" st)) (atoi (bvr:get "snake" st))))

;; перенумерация блока по рядам сетки; новые скважины встают на своё место в ряду
(defun bvr:renum (hs xd pre n / ang b cs sn l rows row pv en at)
  (setq ang (car xd) b (cadr xd) cs (cos ang) sn (sin ang)
        l (vl-sort (mapcar '(lambda (h)
                              (list (- (* (caddr h) cs) (* (cadr h) sn))
                                    (+ (* (cadr h) cs) (* (caddr h) sn)) h)) hs)
                   '(lambda (x y) (< (car x) (car y)))))
  (foreach e l
    (if (and row (> (- (car e) pv) (/ b 2.0))) (setq rows (cons row rows) row nil))
    (setq row (cons e row) pv (car e)))
  (if row (setq rows (cons row rows)))
  (setq rows (mapcar '(lambda (rw) (mapcar 'caddr (vl-sort rw '(lambda (x y) (< (cadr x) (cadr y))))))
                     (reverse rows)))
  (foreach rw (bvr:order rows cs sn (caddr xd) (= (cadddr xd) 1))
    (foreach h rw
      (setq en (nth 8 h) at (bvr:atts en))
      (bvr:setatt at "NUM" (strcat pre (itoa n)) (nth 3 h))
      (if (not (assoc -3 (entget en '("BVR")))) (entmod (append (entget en) (list (bvr:xdg xd)))))
      (entupd en)
      (setq n (1+ n))))
  n)

;; выбор образца: скважина BVR
(defun bvr:pick-sample (/ s h)
  (while (and (null h) (setq s (entsel "\nУкажите любую скважину блока: ")))
    (if (and (= (cdr (assoc 0 (entget (car s)))) "INSERT")
             (wcmatch (cdr (assoc 2 (entget (car s)))) "BVR_D*"))
      (setq h (bvr:read-hole (car s)))
      (princ "\nЭто не скважина BVR.")))
  h)

(defun bvr:quad (hs / bx)
  (setq bx (bvr:bbox (mapcar 'cdr hs)))
  (list (list (car bx) (cadr bx)) (list (caddr bx) (cadr bx))
        (list (caddr bx) (cadddr bx)) (list (car bx) (cadddr bx))))

(defun bvr:first (hs) (apply 'min (mapcar '(lambda (h) (bvr:tail (car h))) hs)))

(defun bvr:pick-holes (/ ss i h r)
  (princ "\nВыберите скважины (Enter - все в чертеже): ")
  (setq ss (ssget '((0 . "INSERT") (2 . "BVR_D*"))) i 0)
  (if (null ss) (setq ss (ssget "_X" '((0 . "INSERT") (2 . "BVR_D*") (410 . "Model")))))
  (if ss
    (while (< i (sslength ss))
      (if (setq h (bvr:read-hole (ssname ss i))) (setq r (cons h r)))
      (setq i (1+ i))))
  (if (null r) (princ "\nСкважины BVR не найдены."))
  (vl-sort r '(lambda (a b / x y)
                (setq x (bvr:tail (car a)) y (bvr:tail (car b)))
                (if (= x y) (< (car a) (car b)) (< x y)))))

;;; ---------- Ведомость -----------------------------------------------------
(defun bvr:sum (l) (apply '+ (cons 0.0 l)))

(defun bvr:totals (hs pl / n len vol dp ar)
  (setq n (length hs) dp (mapcar '(lambda (h) (nth 7 h)) hs) len (bvr:sum dp))
  (append
    (list (list "Количество скважин, шт" (itoa n))
          (list "Объём бурения, п.м" (bvr:r len 1))
          (list "Средняя глубина, м" (bvr:r (/ len n) 1))
          (list "Глубина мин / макс, м"
                (strcat (bvr:r (apply 'min dp) 1) " / " (bvr:r (apply 'max dp) 1))))
    (if pl
      (progn
        (setq ar  (abs (bvr:area pl))
              vol (* ar (/ (bvr:sum (mapcar '(lambda (h) (- (nth 3 h) (nth 4 h))) hs)) n)))
        (list (list "Площадь блока, м2" (bvr:r ar 1))
              (list "Объём блока (прибл.), м3" (bvr:r vol 0))
              (list "Выход с 1 п.м (прибл.), м3" (bvr:r (/ vol len) 2)))))))

(defun bvr:line (x1 y1 x2 y2)
  (entmake (list '(0 . "LINE") '(8 . "BVR_TABLE") (list 10 x1 y1 0.0) (list 11 x2 y2 0.0))))

(defun bvr:text (x y h s)
  (entmake (list '(0 . "TEXT") '(8 . "BVR_TABLE") (list 10 x y 0.0) (cons 40 h) (cons 1 s) '(7 . "BVR"))))

;; таблица: x y - левый верхний угол, ws - ширины колонок, rows - строки
(defun bvr:grid-table (x y h ws rows / rh w yy xx)
  (setq rh (* 2.0 h) w (bvr:sum ws) yy y)
  (bvr:line x y (+ x w) y)
  (foreach r rows
    (setq xx x)
    (mapcar '(lambda (s cw) (bvr:text (+ xx (* 0.5 h)) (- yy (* 1.5 h)) h s) (setq xx (+ xx cw))) r ws)
    (setq yy (- yy rh))
    (bvr:line x yy (+ x w) yy))
  (setq xx x)
  (bvr:line xx y xx yy)
  (foreach cw ws (setq xx (+ xx cw)) (bvr:line xx y xx yy))
  yy)

(defun bvr:table (hs pl pt h / x y part ws head tot)
  (setq ws   (mapcar '(lambda (k) (* k h)) '(7.0 12.0 12.0 9.0 9.0 9.0))
        head '("№" "Восток" "Север" "Z устья" "Z забоя" "Глубина")
        tot  (bvr:totals hs pl) x (car pt) y (cadr pt))
  (bvr:text x (+ y h) (* 1.4 h) "Ведомость скважин")
  (setq y (- (bvr:grid-table x y h (list (* 24 h) (* 16 h)) tot) (* 2 h)))
  (while hs
    (setq part nil)
    (while (and hs (< (length part) 50))
      (setq part (cons (list (car (car hs)) (bvr:r (cadr (car hs)) 3) (bvr:r (caddr (car hs)) 3)
                             (bvr:r (nth 3 (car hs)) 2)
                             (bvr:r (- (nth 4 (car hs)) (nth 5 (car hs))) 2)
                             (bvr:r (nth 7 (car hs)) 1))
                       part)
            hs (cdr hs)))
    (bvr:grid-table x y h ws (cons head (reverse part)))
    (setq x (+ x (bvr:sum ws) (* 2 h)))))

(defun bvr:csv (hs pl fn / f f2 fn2 c)
  (defun c (s) (vl-string-translate "." "," s))
  (if (setq f (open fn "w"))
    (progn
      (write-line "№;Восток (X чертежа);Север (Y чертежа);Z устья;Горизонт;Перебур;Z забоя;Глубина;Диаметр, мм" f)
      (foreach h hs
        (write-line
          (strcat (car h) ";" (c (bvr:r (cadr h) 3)) ";" (c (bvr:r (caddr h) 3)) ";"
                  (c (bvr:r (nth 3 h) 3)) ";" (c (bvr:r (nth 4 h) 3)) ";" (c (bvr:r (nth 5 h) 3)) ";"
                  (c (bvr:r (- (nth 4 h) (nth 5 h)) 3)) ";" (c (bvr:r (nth 7 h) 1)) ";"
                  (c (bvr:r (nth 6 h) 1)))
          f))
      (write-line "" f)
      (foreach r (bvr:totals hs pl) (write-line (strcat (car r) ";" (c (cadr r))) f))
      (close f)
      (princ (strcat "\nВедомость: " fn)))
    (princ (strcat "\nНе удалось записать " fn " - возможно, файл открыт в Excel.")))
  (setq fn2 (strcat (vl-filename-directory fn) "\\" (vl-filename-base fn) "_razbivka.txt"))
  (if (setq f2 (open fn2 "w"))
    (progn
      (foreach h hs
        (write-line (strcat (car h) "," (bvr:r (cadr h) 3) "," (bvr:r (caddr h) 3) "," (bvr:r (nth 3 h) 3)) f2))
      (close f2)
      (princ (strcat "\nФайл разбивки (номер,восток,север,Z): " fn2)))
    (princ (strcat "\nНе удалось записать " fn2))))

(defun bvr:report (hs pl h / pt fn)
  (foreach r (bvr:totals hs pl) (princ (strcat "\n  " (car r) ": " (cadr r))))
  (if (setq pt (getpoint "\nТочка вставки ведомости (Enter - без таблицы): "))
    (bvr:table hs pl (trans pt 1 0) h))
  (if (setq fn (getfiled "Сохранить ведомость CSV (Отмена - не сохранять)"
                         (strcat (getvar "DWGPREFIX") "Ведомость_скважин") "csv" 1))
    (bvr:csv hs pl fn)))

;;; ---------- Диалог --------------------------------------------------------
(defun bvr:dcl (/ fn f)
  (setq fn (vl-filename-mktemp "bvr" nil ".dcl") f (open fn "w"))
  (foreach s
    '("bvr_e : edit_box { edit_width = 10; fixed_width = false; }"
      "bvr : dialog { label = \"БВР: сетка скважин\";"
      " : text { key = \"info\"; width = 62; }"
      " : row {"
      "  : boxed_column { label = \"Сетка\";"
      "   : bvr_e { key = \"a\"; label = \"Между скважинами в ряду, м\"; }"
      "   : bvr_e { key = \"b\"; label = \"Между рядами, м\"; }"
      "   : bvr_e { key = \"ins\"; label = \"Отступ от контура, м\"; }"
      "   : toggle { key = \"stag\"; label = \"Шахматная сетка\"; }"
      "  }"
      "  : boxed_column { label = \"Скважина\";"
      "   : bvr_e { key = \"hor\"; label = \"Горизонт (отметка), м\"; }"
      "   : bvr_e { key = \"sub\"; label = \"Перебур, м\"; }"
      "   : bvr_e { key = \"mind\"; label = \"Мин. глубина, м\"; }"
      "   : bvr_e { key = \"dia\"; label = \"Диаметр, мм\"; }"
      "  }"
      " }"
      " : boxed_row { label = \"Оформление\";"
      "  : column {"
      "   : bvr_e { key = \"pre\"; label = \"Префикс номера\"; }"
      "   : bvr_e { key = \"num\"; label = \"Первый номер\"; }"
      "   : bvr_e { key = \"txt\"; label = \"Высота текста, м\"; }"
      "  }"
      "  : column {"
      "   : popup_list { key = \"corner\"; label = \"Начало нумерации\"; width = 34; }"
      "   : toggle { key = \"snake\"; label = \"Нумерация змейкой\"; }"
      "   : toggle { key = \"rep\"; label = \"Составить ведомость\"; }"
      "  }"
      " }"
      " : text { key = \"err\"; width = 62; }"
      " ok_cancel;"
      "}")
    (write-line s f))
  (close f)
  fn)

;; проверка настроек: текст ошибки или nil
(defun bvr:check (s / bad)
  (foreach c '(("a" "расстояние в ряду" 0.1) ("b" "расстояние между рядами" 0.1)
               ("ins" "отступ" 0.0) ("hor" "горизонт" nil) ("sub" "перебур" 0.0)
               ("mind" "мин. глубина" 0.0) ("dia" "диаметр" 1.0) ("num" "первый номер" 0.0)
               ("txt" "высота текста" 0.01))
    (if (and (null bad)
             (or (null (bvr:getn (car c) s))
                 (and (caddr c) (< (bvr:getn (car c) s) (caddr c)))))
      (setq bad (strcat "Проверьте поле: " (cadr c)))))
  bad)

(defun bvr:dialog (info / s fn id res ok)
  (setq s (bvr:load-set) fn (bvr:dcl) id (load_dialog fn))
  (defun ok (/ e)
    (setq s (mapcar '(lambda (d) (cons (car d) (get_tile (car d)))) s))
    (if (setq e (bvr:check s)) (set_tile "err" e) (done_dialog 1)))
  (if (and (> id 0) (new_dialog "bvr" id))
    (progn
      (start_list "corner")
      (mapcar 'add_list '("Сверху слева" "Сверху справа" "Снизу слева" "Снизу справа"))
      (end_list)
      (foreach d s (set_tile (car d) (cdr d)))
      (set_tile "info" info)
      (mode_tile "hor" 2)
      (action_tile "accept" "(ok)")
      (setq res (start_dialog))
      (unload_dialog id)))
  (vl-file-delete fn)
  (if (= res 1) (progn (bvr:save-set s) s)))

;;; ---------- Расчёт --------------------------------------------------------
;; результат: (скважины, точки вне ЦММ, число пропущенных мелких)
(defun bvr:calc (rows dtm s / z hor sub mind dia n pre hs noz low dep)
  (setq hor (bvr:getn "hor" s) sub (bvr:getn "sub" s) mind (bvr:getn "mind" s)
        dia (bvr:getn "dia" s) n (fix (bvr:getn "num" s)) pre (bvr:get "pre" s) low 0)
  (foreach row rows
    (foreach p row
      (setq z (bvr:z (car p) (cadr p) dtm))
      (cond
        ((null z) (setq noz (cons p noz)))
        ((or (<= z hor) (< (setq dep (+ (- z hor) sub)) mind)) (setq low (1+ low)))
        (T (setq hs (cons (list (strcat pre (itoa n)) (car p) (cadr p) z hor sub dia (bvr:r1 dep)) hs)
                 n  (1+ n))))))
  (list (reverse hs) noz low))

;;; ---------- Команды -------------------------------------------------------
(defun c:BVR (/ *error* ct pl dtm s a b ins base ang p q rows res hs blk h xd)
  (setq *error* bvr:err)
  (bvr:begin)
  (if (and (setq ct (bvr:pick-poly "\nУкажите контур блока (полилиния): "))
           (setq pl (cdr ct))
           (setq dtm (bvr:pick-dtm (car ct) pl))
           (setq s (bvr:dialog
                     (strcat "Площадь блока: " (bvr:r (bvr:area pl) 1) " м2."
                             (if (nth 4 dtm)
                               (strcat "  ЦММ в зоне блока: Z от " (bvr:r (nth 4 dtm) 2)
                                       " до " (bvr:r (nth 5 dtm) 2)) "")))))
    (progn
      (setq a (bvr:getn "a" s) b (bvr:getn "b" s) ins (bvr:getn "ins" s) h (bvr:getn "txt" s)
            base (bvr:auto-base pl ins) ang (cadr base) base (car base))
      (if (setq p (getpoint "\nТочка привязки сетки - место любой скважины (Enter - вдоль самой длинной стороны): "))
        (progn
          (setq base (trans p 1 0))
          (if (setq q (getpoint p "\nНаправление ряда (Enter - вдоль самой длинной стороны): "))
            (setq q (trans q 1 0) ang (angle (list (car base) (cadr base)) (list (car q) (cadr q)))))))
      (if (or (< (/ (bvr:area pl) (* a b)) 3000.0)
              (bvr:yes (strcat "Ожидается около " (itoa (fix (/ (bvr:area pl) (* a b)))) " скважин. Продолжить?")))
        (progn
          (setq rows (bvr:grid pl base ang a b (= (bvr:get "stag" s) "1") ins (= (bvr:get "snake" s) "1") (atoi (bvr:get "corner" s)))
                res  (bvr:calc rows dtm s) hs (car res)
                xd   (list ang b (atoi (bvr:get "corner" s)) (atoi (bvr:get "snake" s))))
          (bvr:prep)
          (if hs
            (progn
              (setq blk (bvr:block (bvr:getn "dia" s) h))
              (foreach r hs (bvr:draw-hole blk r h xd))))
          (foreach p (cadr res)
            (entmake (list '(0 . "CIRCLE") '(8 . "BVR_NOZ") (list 10 (car p) (cadr p) 0.0) (cons 40 h))))
          (princ (strcat "\nПостроено скважин: " (itoa (length hs))))
          (if (cadr res)
            (princ (strcat "\nВНИМАНИЕ: вне ЦММ " (itoa (length (cadr res)))
                           " точек сетки, скважины не построены (слой BVR_NOZ).")))
          (if (> (caddr res) 0)
            (princ (strcat "\nПропущено " (itoa (caddr res))
                           " точек: поверхность не выше горизонта или глубина меньше минимальной.")))
          (if (and hs (= (bvr:get "rep" s) "1")) (bvr:report hs pl h))))))
  (bvr:end))

(defun bvr:setatt (at k v z / e d p)
  (if (setq e (assoc k at))
    (progn
      (setq d (entget (caddr e)))
      (if v (setq d (subst (cons 1 v) (assoc 1 d) d)))
      (foreach g '(10 11)
        (if (setq p (assoc g d)) (setq d (subst (list g (cadr p) (caddr p) z) p d))))
      (entmod d))))

(defun c:BVRADD (/ *error* h0 en pre grp xd n0 dtm h blk hor sub dia mind p z dep cnt)
  (setq *error* bvr:err)
  (bvr:begin)
  (if (and (setq h0 (bvr:pick-sample))
           (setq en (nth 8 h0) pre (bvr:pre (car h0)) grp (bvr:group pre)
                 xd (if (bvr:xd en) (bvr:xd en) (bvr:guess grp)) n0 (bvr:first grp))
           (setq dtm (bvr:pick-dtm nil (bvr:quad grp))))
    (progn
      (bvr:prep)
      (setq h (cdr (assoc 40 (entget (caddr (assoc "NUM" (bvr:atts en))))))
            blk (cdr (assoc 2 (entget en)))
            hor (nth 4 h0) sub (nth 5 h0) dia (nth 6 h0)
            mind (bvr:getn "mind" (bvr:load-set)) cnt 0)
      (if (null mind) (setq mind 0.0))
      (princ (strcat "\nГоризонт " (bvr:r hor 2) ", перебур " (bvr:r sub 2) " - как у скважины " (car h0) "."))
      (while (setq p (getpoint "\nМесто новой скважины (Enter - закончить): "))
        (setq p (trans p 1 0) z (bvr:z (car p) (cadr p) dtm))
        (cond
          ((null z) (princ "\nТочка вне ЦММ - скважина не добавлена."))
          ((or (<= z hor) (< (setq dep (bvr:r1 (+ (- z hor) sub))) mind))
           (princ "\nПоверхность не выше горизонта или глубина меньше минимальной - не добавлена."))
          (T
           (bvr:draw-hole blk (list (strcat pre "0") (car p) (cadr p) z hor sub dia dep) h xd)
           (setq cnt (1+ cnt))
           (princ (strcat "\nZ устья " (bvr:r z 2) ", глубина " (bvr:r dep 1) " м.")))))
      (if (> cnt 0)
        (progn
          (bvr:renum (bvr:group pre) xd pre n0)
          (princ (strcat "\nДобавлено скважин: " (itoa cnt) ". Блок перенумерован с " pre (itoa n0)
                         ". Ведомость обновите командой BVRTAB."))))))
  (bvr:end))

(defun c:BVRNUM (/ *error* h0 en pre grp xd n)
  (setq *error* bvr:err)
  (bvr:begin)
  (if (setq h0 (bvr:pick-sample))
    (progn
      (setq en (nth 8 h0) pre (bvr:pre (car h0)) grp (bvr:group pre)
            xd (if (bvr:xd en) (bvr:xd en) (bvr:guess grp)))
      (setq n (getint (strcat "\nПервый номер <" (itoa (bvr:first grp)) ">: ")))
      (regapp "BVR")
      (bvr:renum grp xd pre (if n n (bvr:first grp)))
      (princ (strcat "\nПеренумеровано скважин: " (itoa (length grp)) "."))))
  (bvr:end))

(defun c:BVRUPD (/ *error* hs box dtm n z dep en d at noz ren pre cnt s low p)
  (setq *error* bvr:err)
  (bvr:begin)
  (if (and (setq hs (bvr:pick-holes))
           (setq box (bvr:bbox (mapcar 'cdr hs))
                 box (list (list (car box) (cadr box)) (list (caddr box) (cadr box))
                           (list (caddr box) (cadddr box)) (list (car box) (cadddr box))))
           (setq dtm (bvr:pick-dtm nil box)))
    (progn
      (setq ren (bvr:yes "Перенумеровать подряд, без пропусков?") noz 0 low 0 cnt 0)
      (if ren
        (setq s   (car (car hs))
              n   (bvr:tail s)
              pre (substr s 1 (strlen (vl-string-right-trim "0123456789" s)))))
      (foreach h hs
        (setq en (nth 8 h) at (bvr:atts en) d (entget en)
              z (bvr:z (cadr h) (caddr h) dtm))
        (cond
          ((null z) (setq noz (1+ noz)) (princ (strcat "\nСкважина " (car h) " вне ЦММ - глубина не изменена.")))
          ((<= z (nth 4 h)) (setq low (1+ low))
           (princ (strcat "\nСкважина " (car h) ": поверхность не выше горизонта - глубина не изменена.")))
          (T
           (setq dep (bvr:r1 (+ (- z (nth 4 h)) (nth 5 h))) p (assoc 10 d)
                 d (subst (list 10 (cadr p) (caddr p) z) p d)
                 d (subst (cons 43 dep) (assoc 43 d) d)
                 cnt (1+ cnt))
           (entmod d)
           (foreach k '("HOR" "SUB" "DIA" "Z_BOT" "NUM") (bvr:setatt at k nil z))
           (bvr:setatt at "Z_TOP" (bvr:r z 3) z)
           (bvr:setatt at "DEPTH" (bvr:r dep 1) z)))
        (if ren
          (progn
            (setq p (entget (caddr (assoc "NUM" at))))
            (entmod (subst (cons 1 (strcat pre (itoa n))) (assoc 1 p) p))
            (setq n (1+ n))))
        (entupd en))
      (princ (strcat "\nПересчитано: " (itoa cnt) ", без изменений: " (itoa (+ noz low))
                     ". Ведомость обновите командой BVRTAB."))))
  (bvr:end))

(defun c:BVRTAB (/ *error* hs ct h)
  (setq *error* bvr:err)
  (bvr:begin)
  (if (setq hs (bvr:pick-holes))
    (progn
      (bvr:prep)
      (setq ct (bvr:pick-poly "\nКонтур блока для расчёта объёма (Enter - пропустить): ")
            h  (bvr:getn "txt" (bvr:load-set)))
      (bvr:report hs (cdr ct) (if h h 0.5))))
  (bvr:end))

(princ "\nБВР v1.3 загружен. Команды: BVR - сетка, BVRADD - добавить скважину, BVRNUM - перенумеровать, BVRUPD - пересчёт, BVRTAB - ведомость.")
(princ)
