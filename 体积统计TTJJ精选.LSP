(defun c:ttjj (/ *error* olderr oldnomutt lay newlst ss vlst vnewlst vol)
    (vl-load-com)
    
    ;; 保存原始设置和错误处理函数
    (setq olderr *error*)
    (setq oldnomutt (getvar 'nomutt))

    ;; 错误处理函数
    (defun *error* (msg)
        (if oldnomutt (setvar 'nomutt oldnomutt))
        (if (not (member msg '("函数已取消" "退出 / 中止退出" "quit / exit abort")))
            (princ (strcat "\n错误: " msg))
            (princ "\n*** 程序已被用户中断 ***")
        )
        (if olderr (setq *error* olderr))
        (princ)
    )

    ;; 内部函数定义：安全选择集获取
    (defun LM:ssget (msg params / sel)
        (princ msg)
        (setvar 'nomutt 1)
        (setq sel (vl-catch-all-apply 'ssget params))
        (setvar 'nomutt 0)
        (if (not (vl-catch-all-error-p sel)) sel)
    )

    ;; 内部函数定义：选择集转图元名列表
    (defun ss->lst (ss / retu)
        (if (and ss (> (sslength ss) 0))
            (progn
                (setq retu (apply 'append (ssnamex ss)))
                (vl-remove-if-not '(lambda (x) (= (type x) 'ENAME)) retu)
            )
        )
    )

    ;; 内部函数定义：根据指定索引对表进行归类
    (defun 表归类01 (lst num fuzz / k l ll)
        (defun zz-del-member (id lst / i lst1)
            (cond
                ((and (>= id 0) (<= id (1- (length lst))))
                    (setq i -1 lst1 '())
                    (foreach me lst 
                        (setq i (1+ i) 
                              lst1 (if (/= i id) (cons me lst1) lst1)
                        )
                    )
                    (setq lst1 (reverse lst1))
                )
                (T (setq lst1 lst))
            )
            lst1
        )
        (while lst
            (setq k (nth num (nth 0 lst)))
            (setq l (vl-remove-if-not
                        '(lambda (x) (equal (nth num x) k fuzz))
                        lst
                    )
            )
            (setq l (mapcar '(lambda (a) (zz-del-member num a)) l))
            (setq l (list (cons k l)))
            (setq ll (append l ll))
            (setq lst (vl-remove-if
                        '(lambda (x) (equal (nth num x) k fuzz))
                        lst
                    )
            )
        )
        (reverse ll)
    )

    ;; 内部函数定义：创建并填充表格
    (defun ztt (lst / basept c colwidth numcolumns numrows r rowheight table)
        (vl-load-com)
        (setq basept (getpoint "\n插入基点:"))
        (if (null basept)
            (progn (princ "\n*** 用户取消选择插入点 ***") nil)
            (progn
                (setq table
                    (vla-AddTable
                        (vla-get-ModelSpace
                            (vla-get-ActiveDocument (vlax-get-acad-object))
                        )
                        (vlax-3d-point (trans basept 1 0))
                        (setq NumRows (1+ (length lst)))
                        (setq NumColumns 3)
                        (setq RowHeight 500)
                        (setq ColWidth 2000)
                    )
                )
                (vla-settextheight table acTitleRow (* RowHeight 0.9))
                (vla-settextheight table acHeaderRow (* RowHeight 0.7))
                (vla-settextheight table acDataRow (* RowHeight 0.5))
                (vla-put-HeaderSuppressed table :vlax-true)
                (vla-put-TitleSuppressed table :vlax-true)
                (vla-put-regeneratetablesuppressed table :vlax-true)
                
                (vla-settext table 0 0 "丽瑞建模算量")
                
                (setq r 1 c -1)
                (repeat (1- NumRows)
                    (setq c -1)
                    (repeat NumColumns
                        (setq c (1+ c))
                        (vla-settext table r c (nth c (nth (- r 1) lst)))
                    )
                    (setq r (1+ r))
                )
                
                (vla-put-HeaderSuppressed table :vlax-false)
                (vla-put-TitleSuppressed table :vlax-false)
                (vla-put-regeneratetablesuppressed table :vlax-false)
                
                (vla-SetColumnWidth table 0 1500)
                (vla-SetColumnWidth table 1 3000)
                (vla-SetColumnWidth table 2 2800)
                (vla-setalignment table acDataRow acMiddleCenter)
                t
            )
        )
    )

    ;; 内部函数定义：实数到字符串的格式化转换
    (defun HH:rtosr1 (RealNum n / DIMZIN1 SHORTREAL1)
        (setq DimZin1 (getvar "DIMZIN"))
        (setvar "DIMZIN" 0)
        (setq ShortReal1 (rtos RealNum 2 n))
        (setvar "DIMZIN" DimZin1)
        ShortReal1
    )

    ;; 主程序逻辑开始
    (princ "\n*** 三维实体体积统计程序已启动 ***")
    (setq ss (LM:ssget "\n请选择三维实体: " (list (list (cons 0 "3DSOLID")))))
    
    (if (null ss)
        (progn
            (princ "\n*** 未选择任何实体，程序退出 ***")
            (setvar 'nomutt oldnomutt)
            (setq *error* olderr)
            (princ)
        )
        (progn
            (setq VLST '())
            (foreach x (ss->lst ss)
                (setq vol (/ (Vlax-Get (Vlax-Ename->Vla-Object x) 'Volume) 1000000000.0))
                (setq lay (Vlax-Get (Vlax-Ename->Vla-Object x) 'Layer))
                (setq vlst (append vlst (list (list lay vol))))
            )
            
            (if (null vlst)
                (princ "\n*** 未找到有效的三维实体 ***")
                (progn
                    (setq vnewlst (表归类01 vlst 0 0))
                    (setq newlst (mapcar '(lambda (x) (list "部位" (car x) (HH:rtosr1 (apply '+ (mapcar 'car (cdr x))) 3))) vnewlst))
                    
                    (if newlst
                        (setq newlst (append (list (list "类型" "内容" "体积(m3)")) 
                                            newlst 
                                            (list (list "总计" "" (HH:rtosr1 (apply '+ (mapcar 'distof (mapcar 'caddr newlst))) 3)))))
                    )
                    (ztt newlst)
                    (princ "\n*** 程序执行完成 ***")
                )
            )
            ;; 恢复原始设置
            (setvar 'nomutt oldnomutt)
            (setq *error* olderr)
        )
    )
    (princ)
)