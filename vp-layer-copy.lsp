;;; ==========================================================================
;;;  视口图层设置 复制 / 粘贴        vp-layer-copy  v1.0     2026-12-11
;;;
;;;  命令：
;;;    VPC  复制：选一个源视口，把它「视口冻结」的图层设置记下来
;;;    VPP  粘贴：选一个或多个目标视口，把刚才记下的设置贴进去
;;;    VPL  一步到位：先选源视口，再选目标视口（内部就是 VPC + VPP）
;;;    VPI  查看：选视口，报告它冻结了哪些图层
;;;
;;;  原理：
;;;    某个图层在某个浮动视口里被「视口冻结」，这个信息存在该视口实体
;;;    自己的 XDATA（注册应用名 ACAD）里，每个冻结图层一条组码 1003。
;;;    读 = 直接读 XDATA；写 = 走 VPLAYER（官方通道，跨版本稳）。
;;;    所以只动视口，不改图层本身的开/关、颜色、线型、打印样式。
;;;
;;;  范围：
;;;    只对【布局（图纸空间）里的浮动视口】有效。模型空间、图纸背景视口不管。
;;;    粘贴是「完全覆盖」：目标视口原有冻结先全部解冻，再按源视口重新冻结。
;;; ==========================================================================

(vl-load-com)

(defun vpl:msg (s) (princ (strcat "\n[视口图层] " s)) (princ))

;; ------------------------------------------------------------------ 读
;; 返回视口里被冻结的图层名列表，如 ("L1" "L3")；无冻结返回 nil
(defun vpl:get (vp / xd)
  (setq xd (cdr (assoc -3 (entget vp (list "ACAD")))))
  (if xd
    (mapcar 'cdr
            (vl-remove-if-not
              '(lambda (p) (= 1003 (car p)))
              (apply 'append (mapcar 'cdr xd))))))

;; 视口编号（组码 69）；1 是图纸背景视口
(defun vpl:id (vp) (cdr (assoc 69 (entget vp))))

;; ------------------------------------------------------------------ 工具
;; 列表 -> 逗号串（VPLAYER 认的写法）
(defun vpl:join (lst / s)
  (setq s "")
  (foreach x lst (setq s (strcat s x ",")))
  (if (> (strlen s) 0) (substr s 1 (1- (strlen s))) s))

;; 找一个「不在冻结表里」的图层，用来临时顶替当前层
(defun vpl:spare (lst / out lay n frozen)
  (setq frozen (mapcar 'strcase lst) out nil)
  (if (not (member "0" frozen)) (setq out "0"))
  (if (not out)
    (progn
      (setq lay (tblnext "LAYER" T))
      (while (and lay (not out))
        (setq n (cdr (assoc 2 lay)))
        (if (not (member (strcase n) frozen)) (setq out n))
        (setq lay (tblnext "LAYER")))))
  out)

;; ------------------------------------------------------------------ 写
;; 把图层列表 lst 作为「视口冻结」应用到目标视口 tgt（先解冻全部，再按表冻结）
(defun vpl:set (tgt lst / doc cl spare ok)
  (if (not (member (vpl:id tgt) '(1)))
    (progn
      (setq doc (vla-get-activedocument (vlax-get-acad-object)))
      ;; 进浮动视口：必须先 mspace，再把它设为活动视口
      (vl-catch-all-apply 'vla-put-mspace (list doc :vlax-true))
      (setq ok (vl-catch-all-apply 'vla-put-activepviewport
                                   (list doc (vlax-ename->vla-object tgt))))
      (if (vl-catch-all-error-p ok)
        (vpl:msg "该视口无法激活（可能已关闭），已跳过。")
        (progn
          ;; 当前图层不能被视口冻结，临时换一个不在表里的层
          (setq cl (getvar "CLAYER") spare (vpl:spare lst))
          (if (and spare (member (strcase cl) (mapcar 'strcase lst)))
            (setvar "CLAYER" spare))
          ;; 1) 目标视口先全部解冻
          (command "_.VPLAYER" "_T" "*" "" "")
          ;; 2) 再按源视口逐层冻结
          (if lst (command "_.VPLAYER" "_F" (vpl:join lst) "" ""))
          ;; 3) 当前层能还原就还原
          (if (and spare (/= (strcase cl) (strcase spare))) (setvar "CLAYER" cl))
          (vl-catch-all-apply 'vla-put-mspace (list doc :vlax-false))
          T)))))

;; 复制：源 -> 目标
(defun vpl:copy (src tgt) (vpl:set tgt (vpl:get src)))

;; ------------------------------------------------------------------ 选择
(defun vpl:pick-one (prompt / ss)
  (princ prompt)
  (setq ss (ssget ":S" '((0 . "VIEWPORT"))))
  (if ss (ssname ss 0)))

(defun vpl:pick-many (/ ss lst i)
  (setq ss (ssget '((0 . "VIEWPORT"))))
  (if ss
    (progn
      (setq i 0)
      (while (< i (sslength ss))
        (setq lst (cons (ssname ss i) lst))
        (setq i (1+ i)))
      (reverse lst))))

(defun vpl:in-layout ()
  (if (= 1 (getvar "TILEMODE"))
    (progn (vpl:msg "请先切到【布局】里（双击布局标签），模型空间没有浮动视口。") nil)
    T))

;; ------------------------------------------------------------------ 命令
;; VPC 复制
(defun c:VPC (/ vp)
  (if (vpl:in-layout)
    (if (setq vp (vpl:pick-one "\n选择【源】视口（点边框或视口内部）: "))
      (progn
        (setq *vpl-saved* (vpl:get vp) *vpl-has* T)
        (vpl:msg (strcat "已复制：视口 " (itoa (vpl:id vp)) "，冻结 "
                         (itoa (length *vpl-saved*)) " 个图层"
                         (if *vpl-saved* (strcat "（" (vpl:join *vpl-saved*) "）")
                           "（该视口没有冻结图层，粘贴后目标视口将全部解冻）")))
        (vpl:msg "接着用 VPP 选目标视口（可在别的布局里，切换布局即可），或用 VPL 一步走。"))
      (vpl:msg "没选到视口。点视口的边框或内部；若光标已进入浮动视口（双击进去了），先双击视口外面回到图纸空间。")))
  (princ))

;; VPP 粘贴
(defun c:VPP (/ sels n)
  (if (vpl:in-layout)
    (cond
      ((not *vpl-has*) (vpl:msg "还没复制过。先执行 VPC 选源视口。"))
      (T
       (princ (strcat "\n要粘贴的是 " (itoa (length *vpl-saved*)) " 个冻结图层"
                      (if *vpl-saved* (strcat "（" (vpl:join *vpl-saved*) "）") "（空表＝全部解冻）")))
       (princ "\n选择【目标】视口（可多选，回车结束）: ")
       (setq sels (vpl:pick-many))
       (if sels
         (progn
           (setq n 0)
           (foreach v sels (if (vpl:set v *vpl-saved*) (setq n (1+ n))))
           (vpl:msg (strcat "已粘贴到 " (itoa n) " 个视口。")))
         (vpl:msg "没选目标视口。")))))
  (princ))

;; VPL 一步
(defun c:VPL (/ src sels n)
  (if (vpl:in-layout)
    (if (setq src (vpl:pick-one "\n选择【源】视口: "))
      (progn
        (setq *vpl-saved* (vpl:get src) *vpl-has* T)
        (vpl:msg (strcat "源视口 " (itoa (vpl:id src)) " 冻结 "
                         (itoa (length *vpl-saved*)) " 个图层。"))
        (princ "\n选择【目标】视口（可多选，回车结束）: ")
        (if (setq sels (vpl:pick-many))
          (progn
            (setq n 0)
            (foreach v sels (if (and (/= v src) (vpl:set v *vpl-saved*)) (setq n (1+ n))))
            (vpl:msg (strcat "已贴到 " (itoa n) " 个视口（源视口本身不动）。")))
          (vpl:msg "没选目标视口。")))))
  (princ))

;; VPI 查看
(defun c:VPI (/ vp lst)
  (if (vpl:in-layout)
    (if (setq vp (vpl:pick-one "\n选择要查看的视口: "))
      (progn
        (setq lst (vpl:get vp))
        (if lst
          (progn (vpl:msg (strcat "视口 " (itoa (vpl:id vp)) " 冻结了 " (itoa (length lst)) " 个图层："))
                 (foreach x lst (princ (strcat "\n    " x))))
          (vpl:msg (strcat "视口 " (itoa (vpl:id vp)) " 没有冻结任何图层。"))))))
  (princ))

(princ "\n视口图层设置插件已加载： VPC 复制 | VPP 粘贴 | VPL 一步复制粘贴 | VPI 查看")
(princ)
