;;; ============================================================
;;; DelInRect.lsp  (相容版:不使用 vla/vlax,可用於 AutoCAD LT / Mac)
;;; 指令:DER
;;; 功能:選取矩形框,把線條落在矩形內的部分修剪掉
;;; 作用範圍:
;;;   - 矩形+線條一起選:只處理有選到的線條,沒選到的一律不動
;;;     (穿過矩形的長線要由右往左框選才會選到)
;;;   - 只選矩形:處理該矩形內的全部線條
;;;   - 沒選東西或沒選到矩形:直接結束,不修改圖面
;;;   - 完全在矩形內的物件直接刪除
;;;   - 穿過矩形邊框的物件只剪掉矩形內那一段
;;;   - 可修剪:直線、聚合線(含弧段)、弧、圓、橢圓
;;;   - 雲形線只在完全位於矩形內時刪除(不做修剪)
;;;   - 矩形框本身保留,鎖定圖層略過,可用 U 一次復原
;;; ============================================================

(setq dir:tol 1e-4)
(setq dir:eps 1e-9)
(setq dir:types "LINE,LWPOLYLINE,ARC,CIRCLE,ELLIPSE,SPLINE")

;; ---------- 基本運算 ----------
(defun dir:v   (a b) (list (- (car b) (car a)) (- (cadr b) (cadr a))))
(defun dir:dot (u v) (+ (* (car u) (car v)) (* (cadr u) (cadr v))))
(defun dir:crs (u v) (- (* (car u) (cadr v)) (* (cadr u) (car v))))
(defun dir:len (v)   (sqrt (dir:dot v v)))
(defun dir:sc  (k v) (list (* k (car v)) (* k (cadr v))))
(defun dir:tan (x)   (/ (sin x) (cos x)))
(defun dir:acos (x)  (atan (sqrt (max 0.0 (- 1.0 (* x x)))) x))
(defun dir:lerp (p q u) (mapcar '(lambda (a b) (+ a (* u (- b a)))) p q))

(defun dir:m2 (x / tp)
  (setq tp (* 2.0 pi) x (- x (* tp (fix (/ x tp)))))
  (if (< x 0.0) (+ x tp) x)
)

(defun dir:opt (code ed) (if (assoc code ed) (list (assoc code ed))))

(defun dir:ax (en) (trans '(1.0 0.0 0.0) en 0 t))
(defun dir:ay (en) (trans '(0.0 1.0 0.0) en 0 t))

;; ---------- 聚合線資料 ----------
(defun dir:lwraw (ed / lst)
  (foreach x ed
    (cond
      ((= (car x) 10) (setq lst (cons (list (cdr x) 0.0) lst)))
      ((and (= (car x) 42) lst)
       (setq lst (cons (list (car (car lst)) (cdr x)) (cdr lst))))
    )
  )
  (reverse lst)
)

(defun dir:elev (ed) (cond ((cdr (assoc 38 ed))) (0.0)))
(defun dir:towcs (p en z) (trans (list (car p) (cadr p) z) en 0))

(defun dir:lwpts (ed / en z res)
  (setq en (cdr (assoc -1 ed)) z (dir:elev ed))
  (foreach x (dir:lwraw ed) (setq res (cons (dir:towcs (car x) en z) res)))
  (reverse res)
)

(defun dir:bulgep (ed / f)
  (foreach x ed
    (if (and (= (car x) 42) (not (equal (cdr x) 0.0 1e-9))) (setq f t))
  )
  f
)

;; ---------- 矩形 ----------
(defun dir:rect (ed / raw pts ok i a b c v1 v2)
  (setq raw (dir:lwpts ed) pts raw)
  (if (and (= (length pts) 5) (equal (car pts) (last pts) 1e-8))
    (setq pts (reverse (cdr (reverse pts))))
  )
  (if (and (= (length pts) 4)
           (not (dir:bulgep ed))
           (or (= 1 (logand 1 (cdr (assoc 70 ed)))) (= (length raw) 5)))
    (progn
      (setq ok t i 0)
      (while (and ok (< i 4))
        (setq a  (nth i pts)
              b  (nth (rem (+ i 1) 4) pts)
              c  (nth (rem (+ i 2) 4) pts)
              v1 (dir:v a b)
              v2 (dir:v b c))
        (if (or (< (dir:len v1) 1e-8)
                (< (dir:len v2) 1e-8)
                (> (abs (/ (dir:dot v1 v2) (* (dir:len v1) (dir:len v2)))) 1e-3))
          (setq ok nil)
        )
        (setq i (1+ i))
      )
      (if ok pts)
    )
  )
)

;; 四邊 -> ((邊起點 內向單位法向量) ...)
(defun dir:edges (pts / s o i a e l res)
  (setq s 0.0 i 0)
  (repeat 4
    (setq s (+ s (dir:crs (nth i pts) (nth (rem (1+ i) 4) pts))) i (1+ i))
  )
  (setq o (if (> s 0.0) 1.0 -1.0) i 0)
  (repeat 4
    (setq a (nth i pts)
          e (dir:v a (nth (rem (1+ i) 4) pts))
          l (dir:len e)
          res (cons (list a (list (/ (* o (- (cadr e))) l) (/ (* o (car e)) l))) res)
          i (1+ i))
  )
  res
)

(defun dir:box (pts)
  (list (apply 'min (mapcar 'car pts)) (apply 'min (mapcar 'cadr pts))
        (apply 'max (mapcar 'car pts)) (apply 'max (mapcar 'cadr pts)))
)

(defun dir:boxhit (b1 b2)
  (not (or (> (car b1)  (+ (caddr b2)  dir:tol))
           (> (car b2)  (+ (caddr b1)  dir:tol))
           (> (cadr b1) (+ (cadddr b2) dir:tol))
           (> (cadr b2) (+ (cadddr b1) dir:tol))))
)

;; 點是否嚴格在矩形內(剛好在邊框上不算)
(defun dir:inside (p edges / ok)
  (setq ok t)
  (foreach e edges
    (if (and ok (<= (dir:dot (cadr e) (dir:v (car e) p)) dir:tol)) (setq ok nil))
  )
  ok
)

;; ---------- 線段化 ----------
;; 直線段: ("L" 起點WCS 終點WCS 起點原座標 終點原座標)
;; 曲線段: ("C" 中心WCS 向量a 向量b 起始角 掃掠角 中心OCS 半徑)
;;         點(u) = 中心 + a*cos(起始角+u*掃掠角) + b*sin(...) , u = 0~1
(defun dir:segs (ed / en typ r ax ay av bv k nz s0 s1 sw full lst n i z closed p1 p2 bu ch l mid co res)
  (setq en (cdr (assoc -1 ed)) typ (cdr (assoc 0 ed)))
  (cond
    ((= typ "LINE")
     (setq p1 (cdr (assoc 10 ed)) p2 (cdr (assoc 11 ed)))
     (list (list "L" p1 p2 p1 p2)))
    ((or (= typ "ARC") (= typ "CIRCLE"))
     (setq r  (cdr (assoc 40 ed))
           ax (dir:ax en)
           ay (dir:ay en))
     (if (= typ "ARC")
       (setq s0 (cdr (assoc 50 ed))
             sw (dir:m2 (- (cdr (assoc 51 ed)) s0))
             sw (if (< sw dir:eps) (* 2.0 pi) sw))
       (setq s0 0.0 sw (* 2.0 pi))
     )
     (list (list "C" (trans (cdr (assoc 10 ed)) en 0) (dir:sc r ax) (dir:sc r ay) s0 sw nil r)))
    ((= typ "ELLIPSE")
     (setq av (cdr (assoc 11 ed))
           k  (cdr (assoc 40 ed))
           nz (if (assoc 210 ed) (caddr (cdr (assoc 210 ed))) 1.0)
           nz (if (< nz 0.0) -1.0 1.0)
           bv (list (* k (- nz) (cadr av)) (* k nz (car av)))
           s0 (cdr (assoc 41 ed))
           s1 (cdr (assoc 42 ed))
           full (or (< (abs (- s1 s0)) 1e-9) (< (abs (- (- s1 s0) (* 2.0 pi))) 1e-9))
           sw (if full (* 2.0 pi) (dir:m2 (- s1 s0))))
     (list (list "C" (cdr (assoc 10 ed)) av bv s0 sw nil nil)))
    ((= typ "LWPOLYLINE")
     (setq lst    (dir:lwraw ed)
           n      (length lst)
           z      (dir:elev ed)
           ax     (dir:ax en)
           ay     (dir:ay en)
           closed (= 1 (logand 1 (cdr (assoc 70 ed))))
           i      0)
     (repeat (if closed n (max 0 (1- n)))
       (setq p1 (car  (nth i lst))
             bu (cadr (nth i lst))
             p2 (car  (nth (rem (1+ i) n) lst)))
       (cond
         ((equal p1 p2 1e-9) nil)
         ((equal bu 0.0 1e-9)
          (setq res (cons (list "L" (dir:towcs p1 en z) (dir:towcs p2 en z) p1 p2) res)))
         (t
          (setq ch  (dir:v p1 p2)
                l   (dir:len ch)
                mid (list (/ (+ (car p1) (car p2)) 2.0) (/ (+ (cadr p1) (cadr p2)) 2.0))
                k   (/ (* l (- 1.0 (* bu bu))) (* 4.0 bu))
                co  (list (+ (car mid)  (* k (/ (- (cadr ch)) l)))
                          (+ (cadr mid) (* k (/ (car ch) l))))
                r   (distance co p1))
          (setq res (cons (list "C" (dir:towcs co en z) (dir:sc r ax) (dir:sc r ay)
                                (angle co p1) (* 4.0 (atan bu)) co r) res)))
       )
       (setq i (1+ i))
     )
     (reverse res))
  )
)

;; 線段上 u 位置的 WCS 點
(defun dir:evalw (sg u / th c av bv)
  (if (= (car sg) "L")
    (dir:lerp (nth 1 sg) (nth 2 sg) u)
    (progn
      (setq th (+ (nth 4 sg) (* u (nth 5 sg)))
            c  (nth 1 sg) av (nth 2 sg) bv (nth 3 sg))
      (list (+ (car c)  (* (car av)  (cos th)) (* (car bv)  (sin th)))
            (+ (cadr c) (* (cadr av) (cos th)) (* (cadr bv) (sin th))))
    )
  )
)

;; 線段上 u 位置的原座標(聚合線用 OCS)
(defun dir:evalo (sg u / th co r)
  (if (= (car sg) "L")
    (dir:lerp (nth 3 sg) (nth 4 sg) u)
    (progn
      (setq th (+ (nth 4 sg) (* u (nth 5 sg))) co (nth 6 sg) r (nth 7 sg))
      (list (+ (car co) (* r (cos th))) (+ (cadr co) (* r (sin th))))
    )
  )
)

(defun dir:segbox (sg / c rr)
  (if (= (car sg) "L")
    (dir:box (list (nth 1 sg) (nth 2 sg)))
    (progn
      (setq c (nth 1 sg) rr (+ (dir:len (nth 2 sg)) (dir:len (nth 3 sg))))
      (list (- (car c) rr) (- (cadr c) rr) (+ (car c) rr) (+ (cadr c) rr))
    )
  )
)

;; 線段與矩形四邊的交點參數
(defun dir:breaks (sg edges / res a n f0 dn u d0 ka kb rr x ph al th1 sw)
  (foreach e edges
    (setq a (car e) n (cadr e))
    (if (= (car sg) "L")
      (progn
        (setq f0 (dir:dot n (dir:v a (nth 1 sg)))
              dn (dir:dot n (dir:v (nth 1 sg) (nth 2 sg))))
        (if (> (abs dn) 1e-12)
          (progn
            (setq u (/ (- f0) dn))
            (if (and (> u 0.0) (< u 1.0)) (setq res (cons u res)))
          )
        )
      )
      (progn
        (setq d0  (dir:dot n (dir:v a (nth 1 sg)))
              ka  (dir:dot n (nth 2 sg))
              kb  (dir:dot n (nth 3 sg))
              rr  (sqrt (+ (* ka ka) (* kb kb)))
              th1 (nth 4 sg)
              sw  (nth 5 sg))
        (if (> rr 1e-12)
          (progn
            (setq x (/ (- d0) rr))
            (if (<= (abs x) 1.0)
              (progn
                (setq ph (atan kb ka) al (dir:acos x))
                (foreach th (list (+ ph al) (- ph al))
                  (setq u (if (> sw 0.0)
                            (/ (dir:m2 (- th th1)) sw)
                            (/ (dir:m2 (- th1 th)) (- sw))))
                  (if (and (> u 0.0) (< u 1.0)) (setq res (cons u res)))
                )
              )
            )
          )
        )
      )
    )
  )
  res
)

;; 線段扣掉矩形內部後保留的區間 ((u0 u1) ...)
(defun dir:kept (sg rs / bx hit us u0 m in res)
  (setq bx (dir:segbox sg))
  (foreach r rs (if (dir:boxhit bx (nth 3 r)) (setq hit (cons r hit))))
  (if (not hit)
    (list (list 0.0 1.0))
    (progn
      (setq us (list 0.0 1.0))
      (foreach r hit (setq us (append (dir:breaks sg (nth 2 r)) us)))
      (setq us (vl-sort us '<)
            u0 (car us))
      (foreach u1 (cdr us)
        (if (> (- u1 u0) dir:eps)
          (progn
            (setq m  (dir:evalw sg (/ (+ u0 u1) 2.0))
                  in nil)
            (foreach r hit (if (and (not in) (dir:inside m (nth 2 r))) (setq in t)))
            (if (not in)
              (if (and res (equal (cadr (car res)) u0 dir:eps))
                (setq res (cons (list (car (car res)) u1) (cdr res)))
                (setq res (cons (list u0 u1) res))
              )
            )
            (setq u0 u1)
          )
        )
      )
      (reverse res)
    )
  )
)

(defun dir:fullp (kept)
  (and (= (length kept) 1)
       (< (car (car kept)) dir:eps)
       (> (cadr (car kept)) (- 1.0 dir:eps)))
)

;; 整圈物件(圓、完整橢圓)頭尾區間接起來
(defun dir:wrap (kept)
  (if (and (> (length kept) 1)
           (< (car (car kept)) dir:eps)
           (> (cadr (last kept)) (- 1.0 dir:eps)))
    (cons (list (car (last kept)) (+ 1.0 (cadr (car kept))))
          (reverse (cdr (reverse (cdr kept)))))
    kept
  )
)

;; ---------- 重建物件 ----------
(defun dir:props (ed / res)
  (foreach x ed
    (if (member (car x) '(67 410 8 6 62 48 60 370 420 430 440 284))
      (setq res (cons x res))
    )
  )
  (reverse res)
)

(defun dir:mk (lst)
  (if (entmake lst)
    (setq dir:made (cons (entlast) dir:made))
    (setq dir:bad t)
  )
)

;; 聚合線保留區間 -> 頂點串列 (((點 凸度) ...) ...)
(defun dir:lwpieces (segs keptl closed / chains cur cont lastseg firstok i nseg s e b)
  (setq i 0 nseg (length segs))
  (foreach sg segs
    (foreach iv (nth i keptl)
      (setq s (dir:evalo sg (car iv))
            e (dir:evalo sg (cadr iv))
            b (if (= (car sg) "L")
                0.0
                (dir:tan (/ (* (- (cadr iv) (car iv)) (nth 5 sg)) 4.0))))
      (if (and (not cur) (= i 0) (< (car iv) dir:eps)) (setq firstok t))
      (if (and cur cont (= lastseg (1- i)) (< (car iv) dir:eps))
        (setq cur (cons (list e 0.0) (cons (list (car (car cur)) b) (cdr cur))))
        (progn
          (if cur (setq chains (cons (reverse cur) chains)))
          (setq cur (list (list e 0.0) (list s b)))
        )
      )
      (setq cont    (> (cadr iv) (- 1.0 dir:eps))
            lastseg i)
    )
    (setq i (1+ i))
  )
  (if cur (setq chains (cons (reverse cur) chains)))
  (setq chains (reverse chains))
  (if (and closed firstok cont (= lastseg (1- nseg)) (> (length chains) 1))
    (setq chains
      (cons (append (reverse (cdr (reverse (last chains)))) (car chains))
            (reverse (cdr (reverse (cdr chains))))))
  )
  chains
)

(defun dir:rebuild (ed segs keptl / typ props sg kept p1 p2 th1 sw)
  (setq typ   (cdr (assoc 0 ed))
        props (dir:props ed)
        sg    (car segs)
        kept  (car keptl))
  (cond
    ((= typ "LINE")
     (setq p1 (cdr (assoc 10 ed)) p2 (cdr (assoc 11 ed)))
     (foreach iv kept
       (dir:mk (append (list '(0 . "LINE")) props
                       (list (cons 10 (dir:lerp p1 p2 (car iv)))
                             (cons 11 (dir:lerp p1 p2 (cadr iv))))
                       (dir:opt 39 ed) (dir:opt 210 ed)))
     ))
    ((or (= typ "ARC") (= typ "CIRCLE"))
     (setq th1 (nth 4 sg) sw (nth 5 sg))
     (if (= typ "CIRCLE") (setq kept (dir:wrap kept)))
     (foreach iv kept
       (dir:mk (append (list '(0 . "ARC")) props
                       (list (assoc 10 ed) (assoc 40 ed)
                             (cons 50 (dir:m2 (+ th1 (* sw (car iv)))))
                             (cons 51 (dir:m2 (+ th1 (* sw (cadr iv))))))
                       (dir:opt 39 ed) (dir:opt 210 ed)))
     ))
    ((= typ "ELLIPSE")
     (setq th1 (nth 4 sg) sw (nth 5 sg))
     (if (> sw (- (* 2.0 pi) 1e-9)) (setq kept (dir:wrap kept)))
     (foreach iv kept
       (dir:mk (append (list '(0 . "ELLIPSE") '(100 . "AcDbEntity")) props
                       (list '(100 . "AcDbEllipse") (assoc 10 ed) (assoc 11 ed))
                       (dir:opt 210 ed)
                       (list (assoc 40 ed)
                             (cons 41 (dir:m2 (+ th1 (* sw (car iv)))))
                             (cons 42 (dir:m2 (+ th1 (* sw (cadr iv))))))))
     ))
    ((= typ "LWPOLYLINE")
     (foreach ch (dir:lwpieces segs keptl (= 1 (logand 1 (cdr (assoc 70 ed)))))
       (if (>= (length ch) 2)
         (dir:mk (append (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity")) props
                         (list '(100 . "AcDbPolyline")
                               (cons 90 (length ch))
                               (cons 70 (logand 128 (cdr (assoc 70 ed)))))
                         (dir:opt 43 ed)
                         (list (cons 38 (dir:elev ed)))
                         (dir:opt 39 ed)
                         (apply 'append
                           (mapcar '(lambda (v) (list (cons 10 (car v)) (cons 42 (cadr v)))) ch))
                         (dir:opt 210 ed)))
       )
     ))
  )
)

(defun dir:locked (ed / lay)
  (setq lay (tblsearch "LAYER" (cdr (assoc 8 ed))))
  (and lay (= 4 (logand 4 (cdr (assoc 70 lay)))))
)

;; ---------- 主指令 ----------
(defun c:DER (/ *error* oldecho undo ss cand i en ed typ sp pts rs in ok
                      rects rectEns segs keptl changed empty ndel ntrim lock nfail)

  (setq oldecho (getvar "CMDECHO"))

  (defun *error* (msg)
    (if undo (command-s "_.UNDO" "_END"))
    (if oldecho (setvar "CMDECHO" oldecho))
    (if (not (wcmatch (strcase msg) "*CANCEL*,*QUIT*,*BREAK*"))
      (princ (strcat "\n錯誤: " msg))
    )
    (princ)
  )

  (setvar "CMDECHO" 0)

  (princ "\n選取要處理的範圍(矩形+線條,由右往左框),或只點選矩形: ")
  (setq ss (ssget (list (cons 0 dir:types))))

  ;; rects: ((圖元 空間 四邊 外框) ...)
  (if ss
    (repeat (setq i (sslength ss))
      (setq en (ssname ss (setq i (1- i))) ed (entget en))
      (if (setq pts (dir:rect ed))
        (setq rects (cons (list en (strcase (cdr (assoc 410 ed))) (dir:edges pts) (dir:box pts))
                          rects))
      )
    )
  )

  (if (not rects)
    (princ "\n選取範圍內沒有矩形,未修改任何物件。")
    (progn
      (command "_.UNDO" "_BEGIN")
      (setq undo    t
            rectEns (mapcar 'car rects)
            ndel 0 ntrim 0 lock 0 nfail 0
            ;; 有選到線條就只處理選到的;只選矩形才抓矩形內全部線條
            cand    (if (> (sslength ss) (length rects))
                      ss
                      (ssget "_X" (list (cons 0 dir:types)))))
      (if cand
        (repeat (setq i (sslength cand))
          (setq en (ssname cand (setq i (1- i))))
          (if (not (member en rectEns))
            (progn
              (setq ed  (entget en)
                    typ (cdr (assoc 0 ed))
                    sp  (strcase (cdr (assoc 410 ed)))
                    rs  nil)
              (foreach r rects (if (= sp (cadr r)) (setq rs (cons r rs))))
              (cond
                ((not rs) nil)
                ;; 雲形線:控制點全在某矩形內才刪除
                ((= typ "SPLINE")
                 (setq pts (dir:lwraw ed) in nil)
                 (setq pts (mapcar 'car pts))
                 (foreach r rs
                   (if (and (not in) pts)
                     (progn
                       (setq ok t)
                       (foreach p pts (if (not (dir:inside p (nth 2 r))) (setq ok nil)))
                       (if ok (setq in t))
                     )
                   )
                 )
                 (if in
                   (if (dir:locked ed)
                     (setq lock (1+ lock))
                     (progn (entdel en) (setq ndel (1+ ndel)))
                   )
                 ))
                (t
                 (setq segs    (dir:segs ed)
                       keptl   (mapcar '(lambda (sg) (dir:kept sg rs)) segs)
                       changed nil
                       empty   t)
                 (foreach k keptl
                   (if (not (dir:fullp k)) (setq changed t))
                   (if k (setq empty nil))
                 )
                 (if (and segs changed)
                   (cond
                     ((dir:locked ed) (setq lock (1+ lock)))
                     (empty (entdel en) (setq ndel (1+ ndel)))
                     (t
                      (setq dir:made nil dir:bad nil)
                      (dir:rebuild ed segs keptl)
                      (if dir:bad
                        (progn
                          (foreach x dir:made (entdel x))
                          (setq nfail (1+ nfail)))
                        (progn
                          (entdel en)
                          (setq ntrim (1+ ntrim)))
                      ))
                   )
                 ))
              )
            )
          )
        )
      )
      (command "_.UNDO" "_END")
      (setq undo nil)
      (princ (strcat "\n矩形數量: " (itoa (length rects))
                     " ,整條刪除: " (itoa ndel)
                     " ,修剪: " (itoa ntrim)
                     (if (> lock 0) (strcat " ,鎖定圖層略過: " (itoa lock)) "")
                     (if (> nfail 0) (strcat " ,修剪失敗: " (itoa nfail)) "")))
    )
  )
  (setvar "CMDECHO" oldecho)
  (princ)
)

(princ "\nDelInRect 已載入,輸入 DER 執行。")
(princ)
