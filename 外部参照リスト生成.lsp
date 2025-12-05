(defun C:XREFLIST (/ blk-dict blk-name blk-obj xref-list csv-path csvfile count)
  
  (princ "\n外部参照を検索中...")
  (setq xref-list '())
  (setq count 0)
  
  ;; ブロックテーブルを走査
  (setq blk-dict (namedobjdict))
  
  ;; Visual LISPを使用して外部参照を取得
  (if (and (setq *acad* (vlax-get-acad-object))
           (setq *doc* (vla-get-ActiveDocument *acad*))
           (setq *blocks* (vla-get-Blocks *doc*)))
    (progn
      (vlax-for blk *blocks*
        (if (= (vla-get-IsXRef blk) :vlax-true)
          (progn
            (setq count (+ count 1))
            (setq blk-name (vla-get-Name blk))
            (setq blk-path (vla-get-Path blk))
            (setq blk-type (if (= (vla-get-IsLayout blk) :vlax-true) "レイアウト" "外部参照"))
            
            ;; リストに追加
            (setq xref-list (cons 
              (list count blk-name blk-path blk-type)
              xref-list
            ))
            
            (princ (strcat "\n" (itoa count) ": " blk-name " -> " blk-path))
          )
        )
      )
      
      ;; CSVファイルに出力
      (if (> count 0)
        (progn
          (setq csv-path (strcat (getvar "DWGPREFIX") "外部参照リスト.csv"))
          (princ (strcat "\n\nCSVファイルパス: " csv-path))
          (setq csvfile (open csv-path "w"))
          
          (if csvfile
            (progn
              ;; ヘッダー
              (write-line "番号,ブロック名,ファイルパス,種類" csvfile)
              
              ;; データ（逆順にして正しい順序に）
              (foreach item (reverse xref-list)
                (write-line 
                  (strcat 
                    (itoa (car item)) ","
                    (cadr item) ","
                    (caddr item) ","
                    (cadddr item)
                  )
                  csvfile
                )
              )
              (close csvfile)
              (princ (strcat "\n\n成功: CSVファイルを出力しました"))
              (princ (strcat "\n保存先: " csv-path))
              (princ (strcat "\n検出した外部参照: " (itoa count) "個"))
            )
            (princ "\n\nエラー: CSVファイルを開けませんでした")
          )
        )
        (princ "\n\n外部参照が見つかりませんでした。")
      )
    )
    (princ "\nエラー: AutoCADオブジェクトにアクセスできませんでした")
  )
  
  (princ)
)

;; ネストされたブロックも含めて全ブロック情報を取得
(defun C:ALLBLOCKS (/ blk-obj xref-yn layout-yn csv-path csvfile count all-blocks)
  
  (princ "\n全ブロック定義を検索中...")
  (setq all-blocks '())
  (setq count 0)
  
  ;; Visual LISPを使用して全ブロックを取得
  (if (and (setq *acad* (vlax-get-acad-object))
           (setq *doc* (vla-get-ActiveDocument *acad*))
           (setq *blocks* (vla-get-Blocks *doc*)))
    (progn
      (vlax-for blk *blocks*
        (setq count (+ count 1))
        (setq blk-name (vla-get-Name blk))
        
        ;; XREFかどうか
        (setq xref-yn (if (= (vla-get-IsXRef blk) :vlax-true) "はい" "いいえ"))
        
        ;; レイアウトかどうか
        (setq layout-yn (if (= (vla-get-IsLayout blk) :vlax-true) "はい" "いいえ"))
        
        ;; パスを取得（XREFの場合のみ）
        (setq blk-path 
          (if (= xref-yn "はい")
            (vla-get-Path blk)
            "-"
          )
        )
        
        ;; リストに追加
        (setq all-blocks (cons 
          (list count blk-name xref-yn layout-yn blk-path)
          all-blocks
        ))
        
        (if (= (rem count 50) 0)
          (princ (strcat "\n処理中: " (itoa count) "個"))
        )
      )
      
      ;; CSVファイルに出力
      (setq csv-path (strcat (getvar "DWGPREFIX") "全ブロックリスト.csv"))
      (princ (strcat "\n\nCSVファイルパス: " csv-path))
      (setq csvfile (open csv-path "w"))
      
      (if csvfile
        (progn
          ;; ヘッダー
          (write-line "番号,ブロック名,外部参照,レイアウト,ファイルパス" csvfile)
          
          ;; データ（逆順にして正しい順序に）
          (foreach item (reverse all-blocks)
            (write-line 
              (strcat 
                (itoa (car item)) ","
                (cadr item) ","
                (caddr item) ","
                (cadddr item) ","
                (car (cddddr item))
              )
              csvfile
            )
          )
          (close csvfile)
          (princ (strcat "\n\n成功: CSVファイルを出力しました"))
          (princ (strcat "\n保存先: " csv-path))
          (princ (strcat "\n検出したブロック: " (itoa count) "個"))
        )
        (princ "\n\nエラー: CSVファイルを開けませんでした")
      )
    )
    (princ "\nエラー: AutoCADオブジェクトにアクセスできませんでした")
  )
  
  (princ)
)

(princ "\n外部参照リスト生成コマンドをロードしました。")
(princ "\n使用方法:")
(princ "\n  XREFLIST  - 外部参照のみをリスト化")
(princ "\n  ALLBLOCKS - 全ブロック定義をリスト化（ネストブロック含む）")
(princ)

