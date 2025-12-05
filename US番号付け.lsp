(defun C:USNUM (/ ss i ent entdata enttype textstr textlist pt sortedlist counter 
                      csvlist layer-exists oldlayer x y radius block-list csvfile
                      layer-name text-height temp-coords is-duplicate circle-center csv-path usnum-ss)
  
  ;; レイヤー「USnum」を作成または設定
  (setq oldlayer (getvar "CLAYER"))
  (setq layer-exists nil)
  (if (tblsearch "LAYER" "USnum")
    (setq layer-exists T)
    (command "._LAYER" "_M" "USnum" "_C" "1" "USnum" "")
  )
  (setvar "CLAYER" "USnum")
  
  ;; 文字列を全て取得（TEXT2レイヤーのみ、高さ420）
  (setq ss (ssget "_X" '((0 . "TEXT,MTEXT") (8 . "TEXT2") (40 . 420))))
  (setq textlist '())
  (setq temp-coords '())
  
  (princ (strcat "\nTEXT2レイヤー（高さ420）のテキスト数: " (if ss (itoa (sslength ss)) "0")))
  
  (if ss
    (progn
      (setq i 0)
      (repeat (sslength ss)
        (setq ent (ssname ss i))
        (setq entdata (entget ent))
        (setq enttype (cdr (assoc 0 entdata)))
        (setq textstr (cdr (assoc 1 entdata)))
        (setq layer-name (cdr (assoc 8 entdata)))
        (setq text-height (cdr (assoc 40 entdata)))
        
        ;; テキストの前後の空白を削除
        (if textstr
          (progn
            ;; 空白や改行をトリム（簡易版）
            (while (and (> (strlen textstr) 0)
                       (or (= (substr textstr 1 1) " ")
                           (= (substr textstr 1 1) "\t")
                           (= (substr textstr 1 1) "\n")))
              (setq textstr (substr textstr 2))
            )
            (while (and (> (strlen textstr) 0)
                       (or (= (substr textstr (strlen textstr) 1) " ")
                           (= (substr textstr (strlen textstr) 1) "\t")
                           (= (substr textstr (strlen textstr) 1) "\n")))
              (setq textstr (substr textstr 1 (- (strlen textstr) 1)))
            )
          )
        )
        
        ;; 「UB」「US」「US付」「US付WC」を検出（完全一致のみ）
        (if (and textstr
                 (or (= textstr "UB") (= textstr "US") (= textstr "US付") (= textstr "US付WC")))
          (progn
            (setq pt (cdr (assoc 10 entdata)))
            
            ;; 重複チェック: 同じ座標（200単位以内）にすでに登録されているか
            (setq is-duplicate nil)
            (foreach temp-pt temp-coords
              (if (< (distance pt temp-pt) 200.0)
                (setq is-duplicate T)
              )
            )
            
            (if (not is-duplicate)
              (progn
                ;; デバッグ: 検出したテキストを表示
                (princ (strcat "\n検出: [" textstr "] "
                              "座標: " (rtos (car pt) 2 1) "," (rtos (cadr pt) 2 1) " "
                              "レイヤー: " layer-name " "
                              "高さ: " (rtos text-height 2 1) " "
                              "種類: " enttype))
                ;; テキスト位置にあるブロックを検索
                (setq block-list (get-blocks-at-point pt))
                (setq textlist (cons (list pt textstr block-list) textlist))
                (setq temp-coords (cons pt temp-coords))
              )
              (princ (strcat "\n重複スキップ: [" textstr "] " 
                            "座標: " (rtos (car pt) 2 1) "," (rtos (cadr pt) 2 1)))
            )
          )
        )
        (setq i (+ i 1))
      )
      
      ;; 座標でソート（X座標昇順優先、次にY座標降順）
      (setq sortedlist (vl-sort textlist 
        '(lambda (a b)
          (if (equal (car (car a)) (car (car b)) 100.0)
            (> (cadr (car a)) (cadr (car b)))
            (< (car (car a)) (car (car b)))
          )
        )
      ))
      
      ;; 通し番号を付けて丸と番号を描画
      (setq counter 1)
      (setq csvlist '())
      
      (foreach item sortedlist
        (setq pt (car item))
        (setq textstr (cadr item))
        (setq block-list (caddr item))
        (setq x (car pt))
        (setq y (cadr pt))
        
        ;; 丸の中心位置（文字の左上）
        (setq circle-center (list (- x 300) (+ y 300) 0))
        (setq radius 250)
        
        ;; 赤色の丸を描画（実線）
        (command "._CIRCLE" circle-center radius)
        (command "._CHPROP" "_L" "" "_C" "1" "_LT" "Continuous" "")
        
        ;; 赤文字で通し番号を描画（フォント高さ420、実線）
        (command "._TEXT" "_J" "_MC" circle-center "420" "0" (itoa counter))
        (command "._CHPROP" "_L" "" "_C" "1" "_LT" "Continuous" "")
        
        ;; CSVリストに追加
        (setq block-names (if block-list 
                            (apply 'strcat (mapcar '(lambda (b) (strcat b ";")) block-list))
                            "なし"))
        (setq csvlist (cons 
          (list counter textstr x y block-names)
          csvlist
        ))
        
        (setq counter (+ counter 1))
      )
      
      ;; CSVファイルに出力
      (setq csv-path (strcat (getvar "DWGPREFIX") "US番号リスト.csv"))
      (princ (strcat "\nCSVファイルパス: " csv-path))
      (setq csvfile (open csv-path "w"))
      (if csvfile
        (progn
          ;; ヘッダー（BOM付きUTF-8対応）
          (write-line "番号,テキスト,X座標,Y座標,ブロック名" csvfile)
          
          ;; データ（逆順にして正しい順序に）
          (foreach item (reverse csvlist)
            (write-line 
              (strcat 
                (itoa (car item)) ","
                (cadr item) ","
                (rtos (caddr item) 2 3) ","
                (rtos (cadddr item) 2 3) ","
                (car (cddddr item))
              )
              csvfile
            )
          )
          (close csvfile)
          (princ (strcat "\n成功: CSVファイルを出力しました"))
          (princ (strcat "\n保存先: " csv-path))
        )
        (progn
          (princ "\nエラー: CSVファイルを開けませんでした")
          (princ (strcat "\n試行したパス: " csv-path))
        )
      )
      
      (princ (strcat "\n" (itoa (- counter 1)) "個のUS番号を処理しました。"))
      
      ;; USnumレイヤーのオブジェクトを最前面に
      (princ "\nUSnumレイヤーを最前面に移動中...")
      (setq usnum-ss (ssget "_X" '((8 . "USnum"))))
      (if usnum-ss
        (progn
          (command "._DRAWORDER" usnum-ss "" "_F")
          (princ "\n最前面に移動完了")
        )
      )
    )
    (princ "\n文字列が見つかりませんでした。")
  )
  
  ;; 元のレイヤーに戻す
  (setvar "CLAYER" oldlayer)
  (princ)
)

;; 指定座標がブロックの範囲内にあるかチェックする関数
(defun point-in-block-p (pt block-obj / minpt maxpt x y minx miny maxx maxy result minpt-list maxpt-list)
  (setq result nil)
  (if (and block-obj
           (not (vlax-erased-p block-obj)))
    (progn
      ;; バウンディングボックスを取得
      (vl-catch-all-apply 'vla-getBoundingBox (list block-obj 'minpt 'maxpt))
      
      (if (and (boundp 'minpt) (boundp 'maxpt) minpt maxpt)
        (progn
          ;; safearrayをリストに変換
          (setq minpt-list (vlax-safearray->list minpt))
          (setq maxpt-list (vlax-safearray->list maxpt))
          
          (if (and minpt-list maxpt-list)
            (progn
              (setq minx (car minpt-list))
              (setq miny (cadr minpt-list))
              (setq maxx (car maxpt-list))
              (setq maxy (cadr maxpt-list))
              (setq x (car pt))
              (setq y (cadr pt))
              
              ;; 点がバウンディングボックス内にあるかチェック
              (if (and (>= x minx) (<= x maxx)
                       (>= y miny) (<= y maxy))
                (setq result T)
              )
            )
          )
        )
      )
    )
  )
  result
)

;; 指定座標付近のブロックを取得する関数（改良版）
(defun get-blocks-at-point (pt / ss-blocks i ent entdata block-obj block-name result tolerance block-pt dist block-pt-list)
  (setq result '())
  (setq tolerance 2000.0)  ;; 挿入点からの検索範囲（予備）
  
  ;; 全てのブロック参照を取得
  (setq ss-blocks (ssget "_X" '((0 . "INSERT"))))
  
  (if ss-blocks
    (progn
      (setq i 0)
      (repeat (sslength ss-blocks)
        (setq ent (ssname ss-blocks i))
        (setq entdata (entget ent))
        (setq block-obj (vlax-ename->vla-object ent))
        (setq block-name (vla-get-Name block-obj))
        
        ;; 方法1: バウンディングボックスでチェック（正確）
        (if (point-in-block-p pt block-obj)
          (setq result (cons (strcat block-name "(内部)") result))
          ;; 方法2: 挿入点からの距離でチェック（近接）
          (progn
            ;; entgetから直接挿入点を取得（より安全）
            (setq block-pt (cdr (assoc 10 entdata)))
            (if block-pt
              (progn
                (setq dist (distance pt block-pt))
                (if (< dist tolerance)
                  (setq result (cons (strcat block-name "(近接:" (rtos dist 2 0) ")") result))
                )
              )
            )
          )
        )
        
        (setq i (+ i 1))
      )
    )
  )
  result
)

;; デバッグ用: すべての「UB/US/WC」を含むテキストを表示
(defun C:USDEBUG (/ ss i ent entdata textstr pt layer-name text-height enttype all-count us-count)
  (setq all-count 0)
  (setq us-count 0)
  
  (princ "\n=== UB/US/WCテキスト検索デバッグ ===")
  (setq ss (ssget "_X" '((0 . "TEXT,MTEXT") (8 . "TEXT2"))))
  
  (if ss
    (progn
      (setq all-count (sslength ss))
      (princ (strcat "\n全テキスト数: " (itoa all-count)))
      (princ "\n")
      
      (setq i 0)
      (repeat all-count
        (setq ent (ssname ss i))
        (setq entdata (entget ent))
        (setq enttype (cdr (assoc 0 entdata)))
        (setq textstr (cdr (assoc 1 entdata)))
        (setq layer-name (cdr (assoc 8 entdata)))
        (setq text-height (cdr (assoc 40 entdata)))
        (setq pt (cdr (assoc 10 entdata)))
        
        ;; 「UB/US/WC」を含むテキストをすべて表示
        (if (and textstr 
                 (or (wcmatch (strcase textstr) "*UB*")
                     (wcmatch (strcase textstr) "*US*")
                     (wcmatch (strcase textstr) "*WC*")))
          (progn
            (setq us-count (+ us-count 1))
            (princ (strcat "\n" (itoa us-count) ": [" textstr "] "
                          "X:" (rtos (car pt) 2 1) " "
                          "Y:" (rtos (cadr pt) 2 1) " "
                          "レイヤー:" layer-name " "
                          "高さ:" (rtos text-height 2 1) " "
                          "種類:" enttype))
          )
        )
        (setq i (+ i 1))
      )
      (princ (strcat "\n\nUB/US/WC関連テキスト: " (itoa us-count) "個"))
    )
    (princ "\nテキストが見つかりませんでした")
  )
  (princ)
)

(princ "\nUS番号付けコマンドをロードしました。")
(princ "\n対象: UB、US、US付、US付WC（TEXT2レイヤー、高さ420）")
(princ "\n使用方法:")
(princ "\n  USNUM   - 番号を付与")
(princ "\n  USDEBUG - UB/US/WCテキストをすべて表示（デバッグ用）")
(princ)

