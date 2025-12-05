;; 選択したテキストの詳細情報を表示
(defun C:GETTXT (/ ent entdata textstr pt layer-name text-height enttype)
  (princ "\n=== テキスト情報取得 ===")
  (princ "\nテキストを選択してください...")
  
  (setq ent (car (entsel)))
  
  (if ent
    (progn
      (setq entdata (entget ent))
      (setq enttype (cdr (assoc 0 entdata)))
      (setq textstr (cdr (assoc 1 entdata)))
      (setq layer-name (cdr (assoc 8 entdata)))
      (setq text-height (cdr (assoc 40 entdata)))
      (setq pt (cdr (assoc 10 entdata)))
      
      (princ "\n---------------------------")
      (princ (strcat "\n種類: " enttype))
      (princ (strcat "\n内容: [" (if textstr textstr "なし") "]"))
      (princ (strcat "\n文字長さ: " (if textstr (itoa (strlen textstr)) "0")))
      (princ (strcat "\nレイヤー: " layer-name))
      (princ (strcat "\n高さ: " (rtos text-height 2 2)))
      (princ (strcat "\nX座標: " (rtos (car pt) 2 3)))
      (princ (strcat "\nY座標: " (rtos (cadr pt) 2 3)))
      (princ (strcat "\nZ座標: " (rtos (caddr pt) 2 3)))
      
      ;; 文字コードを表示（デバッグ用）
      (if textstr
        (progn
          (princ "\n\n各文字のASCIIコード:")
          (setq i 1)
          (while (<= i (strlen textstr))
            (setq char (substr textstr i 1))
            (princ (strcat "\n  " (itoa i) ": [" char "]"))
            (setq i (+ i 1))
          )
        )
      )
      
      ;; 「US」または「US付WC」かチェック
      (princ "\n\n判定結果:")
      (if (= textstr "US")
        (princ "\n  → 「US」と完全一致 ✓")
        (princ "\n  → 「US」ではない")
      )
      (if (= textstr "US付WC")
        (princ "\n  → 「US付WC」と完全一致 ✓")
        (princ "\n  → 「US付WC」ではない")
      )
      (princ "\n---------------------------")
    )
    (princ "\nテキストが選択されませんでした")
  )
  (princ)
)

;; すべての「US」を座標付きでリスト表示
(defun C:LISTUS (/ ss i ent entdata textstr pt layer-name text-height enttype count)
  (princ "\n=== US検索 ===")
  (setq count 0)
  
  ;; TEXT1とTEXT2レイヤーのテキストを取得
  (setq ss (ssget "_X" '((0 . "TEXT,MTEXT") (8 . "TEXT1,TEXT2"))))
  
  (if ss
    (progn
      (princ (strcat "\n全テキスト数: " (itoa (sslength ss))))
      (princ "\n\n「US」のみをリスト表示:\n")
      
      (setq i 0)
      (repeat (sslength ss)
        (setq ent (ssname ss i))
        (setq entdata (entget ent))
        (setq enttype (cdr (assoc 0 entdata)))
        (setq textstr (cdr (assoc 1 entdata)))
        (setq layer-name (cdr (assoc 8 entdata)))
        (setq text-height (cdr (assoc 40 entdata)))
        (setq pt (cdr (assoc 10 entdata)))
        
        ;; トリム処理
        (if textstr
          (progn
            (while (and (> (strlen textstr) 0)
                       (member (substr textstr 1 1) '(" " "\t" "\n")))
              (setq textstr (substr textstr 2))
            )
            (while (and (> (strlen textstr) 0)
                       (member (substr textstr (strlen textstr) 1) '(" " "\t" "\n")))
              (setq textstr (substr textstr 1 (- (strlen textstr) 1)))
            )
          )
        )
        
        ;; 「US」完全一致のみ
        (if (= textstr "US")
          (progn
            (setq count (+ count 1))
            (princ (strcat (itoa count) ": "
                          "X=" (rtos (car pt) 2 1) " "
                          "Y=" (rtos (cadr pt) 2 1) " "
                          "レイヤー=" layer-name " "
                          "高さ=" (rtos text-height 2 0) "\n"))
          )
        )
        
        (setq i (+ i 1))
      )
      (princ (strcat "\n「US」の検出数: " (itoa count) "個"))
    )
    (princ "\nテキストが見つかりませんでした")
  )
  (princ)
)

(princ "\nテキスト情報取得コマンドをロードしました")
(princ "\n使用方法:")
(princ "\n  GETTXT - 選択したテキストの詳細情報を表示")
(princ "\n  LISTUS - すべての「US」をリスト表示")
(princ)

