(defun _avg (lst / s n)
  (setq s 0.0
        n 0)
  (foreach x lst
    (setq s (+ s x)
          n (1+ n)))
  (if (> n 0) (/ s n) 0.0)
)
(defun _centroid (pts / xs ys)
  (setq xs (mapcar 'car pts))
  (setq ys (mapcar 'cadr pts))
  (list (_avg xs) (_avg ys) 0.0)
)
(defun _angle-about (c p)
  (angle c p)
)
(defun _sort-clockwise (pts / c sorted)
  (setq c (_centroid pts))
  ;; Sắp xếp theo góc giảm dần => chiều kim đồng hồ
  (setq sorted
    (vl-sort pts
      (function
        (lambda (a b)
          (> (_angle-about c a) (_angle-about c b))
        )
      )
    )
  )
  sorted
)
(defun _split-at (lst idx / left right i)
  (setq left '()
        right lst
        i 0)
  (while (and right (< i idx))
    (setq left (append left (list (car right))))
    (setq right (cdr right))
    (setq i (1+ i))
  )
  (list left right)
)
(defun _rotate-left (lst idx / parts)
  (setq parts (_split-at lst idx))
  (append (cadr parts) (car parts))
)
(defun _find-top-index (pts / idx i p best)
  (setq idx 0
        i 0
        best (car pts))
  (foreach p pts
    (if (or (> (cadr p) (cadr best))
            (and (= (cadr p) (cadr best))
                 (< (car p) (car best))))
      (progn
        (setq best p
              idx i)
      )
    )
    (setq i (1+ i))
  )
  idx
)
(defun _find-nearest-index (pts refPt / idx i p bestDist d)
  (setq idx 0
        i 0
        bestDist nil)
  (foreach p pts
    (setq d (distance p refPt))
    (if (or (null bestDist) (< d bestDist))
      (progn
        (setq bestDist d)
        (setq idx i)
      )
    )
    (setq i (1+ i))
  )
  idx
)
(defun _remove-nth (lst idx / out i)
  (setq out '()
        i 0)
  (foreach x lst
    (if (/= i idx)
      (setq out (append out (list x)))
    )
    (setq i (1+ i))
  )
  out
)
(defun _build-open-chain (pts startPt endPt / remain chain cur nextIdx nextPt)
  ;; Tao chuoi diem mo tu startPt den endPt bang quy tac gan nhat.
  ;; Phu hop khi cac diem nam lien tiep tren 1 duong gap khuc khong nhanh re.
  (setq remain pts)
  (setq chain (list startPt))
  (setq cur startPt)
  ;; Duyet het cac diem trung gian, neu khong se bi sot 1 diem gan cuoi.
  (while (> (length remain) 0)
    (setq nextIdx (_find-nearest-index remain cur))
    (setq nextPt (nth nextIdx remain))
    (setq chain (append chain (list nextPt)))
    (setq cur nextPt)
    (setq remain (_remove-nth remain nextIdx))
  )
  (append chain (list endPt))
)
(defun _bsh-point-name (idx n /)
  ;; idx bat dau tu 1
  (cond
    ((= idx 1) "A")
    ((= idx 2) "B")
    ((= idx (1- n)) "C")
    ((= idx n) "D")
    (T (itoa (1- idx)))
  )
)
(defun _point-in-list (pt pts / found p)
  (setq found nil)
  (foreach p pts
    (if (equal pt p 1e-8)
      (setq found T)
    )
  )
  found
)
(defun _collect-points-by-pick (/ pts pt)
  (setq pts '())
  (prompt "\nChon cac diem (Enter de ket thuc):")
  (while (setq pt (getpoint "\nChon diem: "))
    (setq pts (append pts (list (list (car pt) (cadr pt) 0.0))))
  )
  pts
)
(defun _collect-points-by-select (/ ss i e ed p pts)
  (setq pts '())
  (prompt "\nQuet chon cac doi tuong POINT...")
  (setq ss (ssget '((0 . "POINT"))))
  (if ss
    (progn
      (setq i 0)
      (while (< i (sslength ss))
        (setq e (ssname ss i))
        (setq ed (entget e))
        (setq p (cdr (assoc 10 ed)))
        (if p
          (setq pts (append pts (list (list (car p) (cadr p) 0.0))))
        )
        (setq i (1+ i))
      )
    )
  )
  pts
)
(defun _ensure-layer (layName colorIdx)
  (if (not (tblsearch "LAYER" layName))
    (entmakex
      (list
        (cons 0 "LAYER")
        (cons 100 "AcDbSymbolTableRecord")
        (cons 100 "AcDbLayerTableRecord")
        (cons 2 layName)
        (cons 70 0)
        (cons 62 colorIdx)
        (cons 6 "Continuous")
      )
    )
  )
  layName
)
(defun _label-point (pt txt hgt layName)
  (entmakex
    (list
      (cons 0 "TEXT")
      (cons 8 layName)
      (cons 10 pt)
      (cons 40 hgt)
      (cons 1 txt)
      (cons 7 (getvar "TEXTSTYLE"))
      (cons 62 3)
      (cons 72 1)
      (cons 73 2)
      (cons 11 pt)
    )
  )
)
(defun _draw-segment (p1 p2 layName)
  (entmakex
    (list
      (cons 0 "LINE")
      (cons 8 layName)
      (cons 10 p1)
      (cons 11 p2)
      (cons 62 3)
    )
  )
)
(defun _mid-point (p1 p2)
  (list (/ (+ (car p1) (car p2)) 2.0)
        (/ (+ (cadr p1) (cadr p2)) 2.0)
        0.0)
)
(defun _label-segment (p1 p2 txt hgt layName / mid ang)
  (setq mid (_mid-point p1 p2))
  (setq ang (angle p1 p2))
  (entmakex
    (list
      (cons 0 "TEXT")
      (cons 8 layName)
      (cons 10 mid)
      (cons 40 hgt)
      (cons 1 txt)
      (cons 7 (getvar "TEXTSTYLE"))
      (cons 50 ang)
      (cons 62 3)
      (cons 72 1)
      (cons 73 2)
      (cons 11 mid)
    )
  )
)
(defun _beta-angle-deg (pPrev pCur pNext / aIn aOut d)
  ;; Goc trong tai dinh theo thu tu diem chieu kim dong ho.
  ;; Co the > 180 do neu dinh lom.
  (setq aIn (angle pCur pPrev))
  (setq aOut (angle pCur pNext))
  (setq d (+ (- aOut aIn) (* 2.0 pi)))
  (while (>= d (* 2.0 pi))
    (setq d (- d (* 2.0 pi)))
  )
  (* 180.0 (/ d pi))
)
(defun _norm-ang (a / r)
  (setq r a)
  (while (< r 0.0)
    (setq r (+ r (* 2.0 pi)))
  )
  (while (>= r (* 2.0 pi))
    (setq r (- r (* 2.0 pi)))
  )
  r
)
(defun _is-angle-on-ccw-arc (aStart aEnd aTest / dArc dTest)
  ;; Kiem tra goc aTest co nam tren cung CCW tu aStart den aEnd hay khong.
  (setq dArc (_norm-ang (- aEnd aStart)))
  (setq dTest (_norm-ang (- aTest aStart)))
  (<= dTest dArc)
)
(defun _external-angle-upY-deg (pPrev pCur pNext / a1 a2 aUp ccwDeg)
  ;; Chon goc ngoai theo huong len (+Y). Neu cung CCW tu a1->a2 di qua +Y
  ;; thi lay cung CCW, nguoc lai lay cung CW.
  (setq a1 (angle pCur pPrev))
  (setq a2 (angle pCur pNext))
  (setq aUp (/ pi 2.0)) ;; huong +Y
  (setq ccwDeg (* 180.0 (/ (_norm-ang (- a2 a1)) pi)))
  (if (_is-angle-on-ccw-arc (_norm-ang a1) (_norm-ang a2) aUp)
    ccwDeg
    (- 360.0 ccwDeg)
  )
)
(defun _clockwise-sweep-angle-deg (pPrev pCur pNext / aIn aOut)
  ;; Goc quet theo chieu kim dong ho tai dinh pCur:
  ;; tu huong (pCur -> pPrev) den huong (pCur -> pNext).
  (setq aIn (angle pCur pPrev))
  (setq aOut (angle pCur pNext))
  (* 180.0 (/ (_norm-ang (- aIn aOut)) pi))
)
(defun _alpha-azimuth-deg (p1 p2 / a d)
  ;; Goc phuong vi: tu truc Bac (thang dung), quay theo chieu kim dong ho den S12.
  (setq a (angle p1 p2))
  (setq d (+ (- (/ pi 2.0) a) (* 2.0 pi)))
  (while (>= d (* 2.0 pi))
    (setq d (- d (* 2.0 pi)))
  )
  (* 180.0 (/ d pi))
)
(defun _deg-to-dms-text (degVal / d m s rem)
  (setq d (fix degVal))
  (setq rem (* (- degVal d) 60.0))
  (setq m (fix rem))
  (setq s (fix (+ (* (- rem m) 60.0) 0.5)))
  (if (>= s 60)
    (progn
      (setq s 0)
      (setq m (1+ m))
    )
  )
  (if (>= m 60)
    (progn
      (setq m 0)
      (setq d (1+ d))
    )
  )
  (strcat
    (itoa d) " "
    (if (< m 10) (strcat "0" (itoa m)) (itoa m)) " "
    (if (< s 10) (strcat "0" (itoa s)) (itoa s))
  )
)
(defun _num-to-csv-text (numVal / txt)
  (setq txt (rtos numVal 2 3))
  (vl-string-subst "," "." txt)
)
(defun C:BSK (/ pts sorted n i p1 p2 dist fpath f row textH basePt startIdx labelLayer segName segText pPrev pCur pNext betaDeg betaName alphaDeg alphaText xMText yMText)
  (vl-load-com)
  (setq pts (_collect-points-by-select))
  (if (< (length pts) 3)
    (progn
      (prompt "\nCan it nhat 3 diem hop le de tao duong bao khep kin.")
      (princ)
    )
    (progn
      ;; 1) Sap xep theo chieu kim dong ho
      (setq sorted (_sort-clockwise pts))
      ;; 2) Chon diem goc de bat dau danh so
      (setq basePt (getpoint "\nChon diem goc de danh so (gan diem nao thi bat dau tu diem do): "))
      (if basePt
        (setq startIdx (_find-nearest-index sorted basePt))
        (progn
          (setq startIdx (_find-top-index sorted))
          (setq basePt (nth startIdx sorted))
        )
      )
      (setq sorted (_rotate-left sorted startIdx))
      (setq n (length sorted))
      (setq alphaDeg (_alpha-azimuth-deg (nth 0 sorted) (nth 1 sorted)))
      (setq alphaText (_deg-to-dms-text alphaDeg))
      (setq xMText (_num-to-csv-text (cadr basePt)))
      (setq yMText (_num-to-csv-text (car basePt)))
      ;; 3) Hien thi ten diem tren ban ve
      (setq textH (getvar "TEXTSIZE"))
      (if (<= textH 0.0) (setq textH 2.5))
      (setq labelLayer (_ensure-layer "BS_SoVaDoanS" 3))
      (setq i 1)
      (foreach pt sorted
        (_label-point pt (itoa i) textH labelLayer)
        (setq i (1+ i))
      )
      ;; 4) Cho nguoi dung chon noi luu, ten mac dinh BinhSai_BSK.csv
      (setq fpath (getfiled "Chon noi luu file CSV" "BinhSai_BSK.csv" "csv" 1))
      (if (not fpath)
        (prompt "\nDa huy xuat file CSV.")
        (progn
          (setq f (open fpath "w"))
          (write-line "Diem_dau;Khoang_Cach;Goc_Beta;Goc_Phuong_Vi_Alpha;X_m;Y_m" f)
          (setq i 1)
          (while (<= i n)
            (setq p1 (nth (1- i) sorted))
            (if (= i n)
              (setq p2 (nth 0 sorted))
              (setq p2 (nth i sorted))
            )
            (setq dist (distance p1 p2))
            (setq segName (strcat "S" (itoa i) (itoa (if (= i n) 1 (1+ i)))))
            (setq pCur p1)
            (if (= i 1)
              (setq pPrev (nth (1- n) sorted))
              (setq pPrev (nth (- i 2) sorted))
            )
            (setq pNext p2)
            (setq betaDeg (_beta-angle-deg pPrev pCur pNext))
            (setq betaName (strcat "B" (itoa i)))
            (setq row
              (strcat
                (itoa i) ";"
                "" ";"
                (_deg-to-dms-text betaDeg) ";"
                "" ";"
                (if (= i 1) xMText "") ";"
                (if (= i 1) yMText "")
              )
            )
            (write-line row f)
            (write-line
              (strcat
                ";"
                (_num-to-csv-text dist)
                ";;"
                (if (= i 1) alphaText "")
                ";;"
              )
              f
            )
            (setq i (1+ i))
          )
          ;; Dong cuoi: lap lai Diem_dau dau tien, cac cot khac de trong
          (write-line "1;;;;;" f)
          (close f)
          (prompt (strcat "\nDa xuat CSV: " fpath))
          (prompt "\nDa danh so diem 1..n tren ban ve.")
        )
      )
    )
  )
  (princ)
)
(defun C:BSH (/ pts chain n i p1 p2 dist distText gocBangText pPrev pCur pNext betaDeg fpath f row textH labelLayer startSel endSel startE endE startEd endEd startIdx endIdx startPt endPt name1 name2 xMText yMText)
  (vl-load-com)
  (setq pts (_collect-points-by-select))
  (if (< (length pts) 4)
    (progn
      (prompt "\nCan it nhat 4 diem POINT de tao duong gap khuc ho cho BSH.")
      (princ)
    )
    (progn
      (prompt "\nChon CHINH XAC doi tuong POINT dau duong (A)...")
      (setq startSel (entsel "\nChon POINT dau (A): "))
      (prompt "\nChon CHINH XAC doi tuong POINT cuoi duong (D)...")
      (setq endSel (entsel "\nChon POINT cuoi (D): "))
      (if (or (null startSel) (null endSel))
        (progn
          (prompt "\nDa huy lenh BSH.")
          (princ)
        )
        (progn
          (setq startE (car startSel))
          (setq endE (car endSel))
          (if (or (/= "POINT" (cdr (assoc 0 (entget startE))))
                  (/= "POINT" (cdr (assoc 0 (entget endE)))))
            (progn
              (prompt "\nBan phai chon doi tuong POINT cho ca diem dau va cuoi.")
              (princ)
            )
            (progn
              (setq startEd (entget startE))
              (setq endEd (entget endE))
              (setq startPt (cdr (assoc 10 startEd)))
              (setq endPt (cdr (assoc 10 endEd)))
              (setq startPt (list (car startPt) (cadr startPt) 0.0))
              (setq endPt (list (car endPt) (cadr endPt) 0.0))
              (if (not (and (_point-in-list startPt pts) (_point-in-list endPt pts)))
                (progn
                  (prompt "\nDiem dau/cuoi phai nam trong tap POINT da quet chon ban dau.")
                  (princ)
                )
                (progn
                  (setq startIdx (_find-nearest-index pts startPt))
                  (setq endIdx (_find-nearest-index pts endPt))
                  (if (= startIdx endIdx)
                    (progn
                      (prompt "\nDiem dau va diem cuoi khong duoc trung nhau.")
                      (princ)
                    )
                    (progn
                      (if (> startIdx endIdx)
                        (progn
                          (setq pts (_remove-nth pts startIdx))
                          (setq pts (_remove-nth pts endIdx))
                        )
                        (progn
                          (setq pts (_remove-nth pts endIdx))
                          (setq pts (_remove-nth pts startIdx))
                        )
                      )
                      (setq chain (_build-open-chain pts startPt endPt))
                      (setq n (length chain))
                      (setq textH (getvar "TEXTSIZE"))
                      (if (<= textH 0.0) (setq textH 2.5))
                      (setq labelLayer (_ensure-layer "BSH_SoVaDoanS" 3))
                      (setq i 1)
                      (while (<= i n)
                        (_label-point (nth (1- i) chain) (_bsh-point-name i n) textH labelLayer)
                        (setq i (1+ i))
                      )
                      (setq fpath (getfiled "Chon noi luu file CSV cho BSH" "BinhSai_BSH.csv" "csv" 1))
                      (if (not fpath)
                        (prompt "\nDa huy xuat CSV cho BSH.")
                        (progn
                          (setq f (open fpath "w"))
                          (write-line "Diem_dau;Khoang_Cach;Goc_Bang;Goc_dinh_huong_alpha;X_m;Y_m" f)
                          (setq i 1)
                          (while (< i n)
                            (setq p1 (nth (1- i) chain))
                            (setq p2 (nth i chain))
                            (setq dist (distance p1 p2))
                            (setq name1 (_bsh-point-name i n))
                            (setq name2 (_bsh-point-name (1+ i) n))
                            (if (or (and (= name1 "A") (= name2 "B"))
                                    (and (= name1 "C") (= name2 "D")))
                              (setq distText "")
                              (setq distText (_num-to-csv-text dist))
                            )
                            (if (and (> i 1) (< i n))
                              (progn
                                ;; Goc bang tai dinh cua Diem_dau hien tai (B..C)
                                (setq pPrev (nth (- i 2) chain))
                                (setq pCur  (nth (1- i) chain))
                                (setq pNext (nth i chain))
                                (setq betaDeg (_clockwise-sweep-angle-deg pPrev pCur pNext))
                                (setq gocBangText (_deg-to-dms-text betaDeg))
                              )
                              (setq gocBangText "")
                            )
                            (if (or (= name1 "A") (= name1 "B") (= name1 "C") (= name1 "D"))
                              (progn
                                ;; Theo yeu cau: X_m lay toa do Y, Y_m lay toa do X
                                (setq xMText (_num-to-csv-text (cadr p1)))
                                (setq yMText (_num-to-csv-text (car p1)))
                              )
                              (progn
                                (setq xMText "")
                                (setq yMText "")
                              )
                            )
                            (setq row
                              (strcat
                                name1 ";"
                                "" ";"
                                gocBangText ";"
                                "" ";"
                                xMText ";"
                                yMText
                              )
                            )
                            (write-line row f)
                            (write-line (strcat ";" distText ";;;;") f)
                            (setq i (1+ i))
                          )
                          ;; Dong cuoi bo sung toa do diem D
                          (setq p1 (nth (1- n) chain))
                          (write-line
                            (strcat
                              "D;;;;"
                              (_num-to-csv-text (cadr p1)) ";"
                              (_num-to-csv-text (car p1))
                            )
                            f
                          )
                          (write-line ";;;;;" f)
                          (close f)
                          (prompt (strcat "\nDa xuat CSV BSH: " fpath))
                          (prompt "\nDa gan ten diem A, B, 2..n, C, D va ve duong gap khuc ho.")
                        )
                      )
                    )
                  )
                )
              )
            )
          )
        )
      )
    )
  )
  (princ)
)

;; Thong bao khi load LISP thanh cong
(alert "Phan mem duoc phat trien boi LEDAT")
(princ)