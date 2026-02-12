;;; live-comments.el --- AI-powered pseudo live streaming comments  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Wasu
;; Author: Wasu
;; Version: 0.1.0
;; Package-Requires: ((emacs "27.1") (request "0.3.0"))
;; Keywords: convenience, tools

;;; Commentary:
;; AI が生成するコメントで擬似ライブ配信気分を味わえるパッケージ

;;; Code:

(require 'request)
(require 'json)

;;; カスタマイズ変数

(defgroup live-comments nil
  "AI-powered pseudo live streaming comments."
  :group 'convenience
  :prefix "live-comments-")

(defcustom live-comments-gemini-api-key nil
  "Gemini API キー"
  :type 'string
  :group 'live-comments)

(defcustom live-comments-gemini-model "gemini-2.5-flash-lite"
  "使用する Gemini モデル"
  :type 'string
  :group 'live-comments)

(defcustom live-comments-buffer-name "*Live Comments*"
  "コメントバッファ名"
  :type 'string
  :group 'live-comments)

(defcustom live-comments-max-display 50
  "バッファに表示する最大コメント数"
  :type 'integer
  :group 'live-comments)

(defcustom live-comments-max-queue-size 30
  "キューの最大サイズ"
  :type 'integer
  :group 'live-comments)

(defcustom live-comments-base-viewer-count 100
  "基準となる視聴者数"
  :type 'integer
  :group 'live-comments)

(defcustom live-comments-base-batch-size 30
  "基準視聴者数のときの生成数"
  :type 'integer
  :group 'live-comments)

(defcustom live-comments-base-interval 15.0
  "基準視聴者数のときの平均表示間隔（秒）"
  :type 'float
  :group 'live-comments)

(defcustom live-comments-max-file-size (* 100 1024)
  "この容量を超えるファイルは除外（バイト）"
  :type 'integer
  :group 'live-comments)

(defcustom live-comments-max-lines 500
  "この行数を超えるファイルは除外"
  :type 'integer
  :group 'live-comments)

(defcustom live-comments-exclude-patterns
  '("node_modules/" ".git/" "dist/" "build/" "target/"
    "__pycache__/" ".next/" ".nuxt/"
    "package-lock.json" "yarn.lock" "Cargo.lock" "go.sum" "poetry.lock"
    "*.elc" "*.pyc" "*.o" "*.min.js" "*.min.css" "*~" ".DS_Store")
  "除外パターンのリスト"
  :type '(repeat string)
  :group 'live-comments)

;;; 内部変数

(defvar live-comments--queue '())
(defvar live-comments--viewer-count 150)
(defvar live-comments--last-activity-time (current-time))
(defvar live-comments--generation-timer nil)
(defvar live-comments--display-timer nil)
(defvar live-comments--viewer-timer nil)
(defvar live-comments--active nil)

;;; フェイス定義

(defface live-comments-header-face
  '((t :foreground "cyan" :weight bold))
  "ヘッダー用フェイス"
  :group 'live-comments)

(defface live-comments-superchat-face
  '((t :foreground "gold" :weight bold))
  "スパチャ用フェイス"
  :group 'live-comments)

;;; 視聴者数管理

(defun live-comments--viewer-ratio ()
  (/ (float live-comments--viewer-count) live-comments-base-viewer-count))

(defun live-comments--current-batch-size ()
  (max 10 (min 50 (round (* live-comments-base-batch-size (live-comments--viewer-ratio))))))

(defun live-comments--current-interval ()
  (max 3.0 (min 40.0 (/ live-comments-base-interval (live-comments--viewer-ratio)))))

(defun live-comments--generation-interval ()
  "視聴者数に応じた生成頻度（API節約版）"
  (max 60.0
       (min 180.0
            (/ 120.0 (live-comments--viewer-ratio)))))

(defun live-comments--update-viewer-count ()
  (let ((idle-seconds (time-to-seconds (time-since live-comments--last-activity-time))))
    (cond
     ((> idle-seconds 30)
      (setq live-comments--viewer-count (max 10 (- live-comments--viewer-count (random 5)))))
     ((< idle-seconds 10)
      (setq live-comments--viewer-count (min 500 (+ live-comments--viewer-count (random 3))))))))

;;; キュー管理

(defun live-comments--add-to-queue (comments)
  "キューに追加"
  (when (listp comments)
    (setq live-comments--queue (append live-comments--queue comments))
    (when (> (length live-comments--queue) live-comments-max-queue-size)
      (setq live-comments--queue (last live-comments--queue live-comments-max-queue-size)))))

;;; Gemini API

(defun live-comments--build-prompt (batch-size context streamer-msg)
  (let ((reply-instruction 
         (if streamer-msg
             (format "\n【重要：配信者への返信】
配信者が「%s」と言いました。
生成する%d個のうち、最初の3〜5個は必ずこの発言への直接的なレスポンス（共感、ツッコミ、質問への回答）にしてください。残りを通通常のコメントにしてください。" 
                     streamer-msg batch-size)
           "")))
    (format "あなたはライブ配信の視聴者です。
現在配信者は以下のコードを編集しています：

%s
%s

視聴者として自然なコメントを%d個、JSON配列形式で生成してください。

要件：
- 返信が必要な場合は、最初の数件を割り当てる。
- 各コメントは {\"user\": \"ユーザー名\", \"text\": \"内容\", \"type\": \"normal\"} 形式。
- 返信であっても「normal」または「superchat」タイプを使用。
- 返信以外のコメントはコードの内容（関数名や処理）に具体的に触れること。
- JSON配列のみを返し、余計な説明は一切不要。" 
            context reply-instruction batch-size)))

(defun live-comments--parse-response (data)
  (condition-case err
      (let* ((candidates (alist-get 'candidates data))
             (content (aref candidates 0))
             (parts (alist-get 'parts (alist-get 'content content)))
             (text (alist-get 'text (aref parts 0)))
             (json-text
              (cond
               ((string-match "```json\\s-*\\(\\[\\(?:.\\|\n\\)*?\\]\\)\\s-*```" text)
                (match-string 1 text))
               ((string-match "```\\s-*\\(\\[\\(?:.\\|\n\\)*?\\]\\)\\s-*```" text)
                (match-string 1 text))
               ((string-match "\\(\\[\\(?:.\\|\n\\)*\\]\\)" text)
                (match-string 1 text))
               (t text))))
        (json-read-from-string json-text))
    (error
     (message "コメントパースエラー: %S" err)
     nil)))

(defun live-comments--call-gemini (batch-size context &optional streamer-msg)
  (unless live-comments-gemini-api-key
    (error "live-comments-gemini-api-key が設定されていません"))
  
  (let* ((url (format "https://generativelanguage.googleapis.com/v1beta/models/%s:generateContent?key=%s"
                      live-comments-gemini-model
                      live-comments-gemini-api-key))
         (prompt (live-comments--build-prompt batch-size context streamer-msg)))
    
    (request url
      :type "POST"
      :headers '(("Content-Type" . "application/json"))
      :data (json-encode `((contents . [((parts . [((text . ,prompt))]))])))
      :parser 'json-read
      :sync nil
      :success (cl-function
                (lambda (&key data &allow-other-keys)
                  (when data
                    (let ((comments (live-comments--parse-response data)))
                      (when comments
                        (let ((comment-list (if (vectorp comments) (append comments nil) comments)))
                          (live-comments--add-to-queue comment-list)
                          (message "✓ Generated %d comments, queue: %d"
                                   (length comment-list) (length live-comments--queue))))))))
      :error (cl-function (lambda (&key error-thrown &allow-other-keys)
                            (message "✗ Gemini API エラー: %S" error-thrown))))))

;;; コンテキスト収集（簡略版）

;; (defun live-comments--gather-context ()
;;   (let ((active-content (with-current-buffer (current-buffer)
;;                           (buffer-substring-no-properties (point-min) (point-max)))))
;;     (format "=== %s ===\n%s\n\n" (buffer-name) active-content)))

(defun live-comments--gather-context ()
  (let ((active-content (with-current-buffer (current-buffer)
                          (buffer-substring-no-properties (window-start) (window-end))))
        ;; 最近の「叫び」を反映させる例
        (shout (get 'live-comments 'last-shout)))
    (format "=== 配信者の状況 ===\n%s\n\n=== 編集中のコード ===\n%s"
            (if shout (format "配信者が叫んでいます: 「%s」" shout) "黙々と作業中...")
            active-content)))

;;; バッファ表示

(defun live-comments--format-comment (comment)
  (let ((timestamp (format-time-string "%H:%M:%S"))
        (user (alist-get 'user comment))
        (text (alist-get 'text comment))
        (type (alist-get 'type comment))
        (amount (alist-get 'amount comment)))
    (cond
     ((string= type "superchat")
      (propertize (format "%s  💰 %s  ¥%s\n  └ %s\n\n" timestamp user amount text)
                  'face 'live-comments-superchat-face))
     (t (format "%s  %s\n  └ %s\n\n" timestamp user text)))))

(defun live-comments--show (comment)
  (with-current-buffer (get-buffer-create live-comments-buffer-name)
    (let ((inhibit-read-only t))
      (goto-char (point-max))
      (insert (live-comments--format-comment comment))
      
      ;; 古いコメント削除（行数制限）
      (goto-char (point-min))
      (let ((lines (count-lines (point-min) (point-max))))
        (when (> lines (* live-comments-max-display 4))
          (forward-line (* (- lines (* live-comments-max-display 4))))
          (delete-region (point-min) (point))))
      
      ;; 自動スクロール
      (goto-char (point-max))
      (dolist (win (get-buffer-window-list (current-buffer) nil t))
        (set-window-point win (point-max))))))

(defun live-comments--update-header ()
  "header-line 更新（自動更新されるので force-mode-line-update のみ）"
  (force-mode-line-update t))

(defun live-comments--setup-buffer ()
  "コメントバッファ初期化（header-line 使用）"
  (with-current-buffer (get-buffer-create live-comments-buffer-name)
    (setq buffer-read-only t)
    (visual-line-mode 1)
    ;; header-line に視聴者数と待機数を表示
    (setq header-line-format
          '(:eval (propertize
                   (format " 👁 視聴者: %d人  💬 待機: %d件  %s"
                           live-comments--viewer-count
                           (length live-comments--queue)
                           (make-string 40 ?─))
                   'face 'live-comments-header-face)))))

(defun live-comments--split-window ()
  (unless (get-buffer-window live-comments-buffer-name)
    (let ((win (split-window-below -15)))
      (set-window-buffer win live-comments-buffer-name)
      (set-window-dedicated-p win t))))

;;; メイン制御

(defun live-comments--display-loop ()
  (when live-comments--active
    (live-comments--update-viewer-count)
    (if live-comments--queue
        (let ((comment (pop live-comments--queue))
              (interval (live-comments--current-interval)))
          (live-comments--show comment)
          (setq live-comments--display-timer
                (run-at-time interval nil #'live-comments--display-loop)))
      (setq live-comments--display-timer
            (run-at-time 5 nil #'live-comments--display-loop)))))

(defun live-comments--generate-and-queue ()
  "キュー上限チェック付き生成"
  (when live-comments--active
    (if (< (length live-comments--queue) 20)
        (let* ((batch-size (live-comments--current-batch-size))
               (context (live-comments--gather-context)))
          (message "[generate] Requesting %d comments..." batch-size)
          (live-comments--call-gemini batch-size context))
      (message "[generate] Queue has %d items, skipping" 
               (length live-comments--queue)))))

(defun live-comments--schedule-next-generation ()
  (when live-comments--active
    (live-comments--generate-and-queue)
    (setq live-comments--generation-timer
          (run-at-time (live-comments--generation-interval) nil #'live-comments--schedule-next-generation))))

(defun live-comments-send-comment (text)
  "視聴者へコメントを送信し、AIの反応を即座に促す。"
  (interactive "sコメントを入力: ")
  (unless (string-empty-p text)
    (let ((comment `((user . "あなた")
                     (text . ,text)
                     (type . "me"))))
      (live-comments--show comment)
      (setq live-comments--last-streamer-comment text)

      ;; --- ここがポイント：即座に反応させる ---
      (message "AIが反応を考えています...")
      ;; 既存の生成タイマーがあればキャンセルして即実行
      (when live-comments--generation-timer
        (cancel-timer live-comments--generation-timer))
      ;; 即座にリクエストを飛ばし、次のタイマーを再設定する
      (live-comments--schedule-next-generation))))

;;;###autoload
(defun live-comments-start ()
  "擬似ライブ配信コメント開始"
  (interactive)
  (when live-comments--active (user-error "Already running"))
  (unless live-comments-gemini-api-key (user-error "API key not set"))
  
  (add-hook 'post-command-hook (lambda () (setq live-comments--last-activity-time (current-time))))
  (live-comments--setup-buffer)
  (live-comments--split-window)
  (setq live-comments--active t)
  
  (live-comments--generate-and-queue)
  (setq live-comments--generation-timer
        (run-at-time (live-comments--generation-interval) nil #'live-comments--schedule-next-generation))
  (setq live-comments--viewer-timer (run-at-time 0 5 #'live-comments--update-header))
  
  (live-comments--display-loop)
  (message "Live Comments started! 視聴者: %d人" live-comments--viewer-count))

;;;###autoload
(defun live-comments-stop ()
  "擬似ライブ配信コメント停止"
  (interactive)
  (when live-comments--generation-timer (cancel-timer live-comments--generation-timer))
  (when live-comments--display-timer (cancel-timer live-comments--display-timer))
  (when live-comments--viewer-timer (cancel-timer live-comments--viewer-timer))
  (setq live-comments--generation-timer nil)
  (setq live-comments--display-timer nil)
  (setq live-comments--viewer-timer nil)
  (setq live-comments--active nil)
  (setq live-comments--queue '())
  (message "Live Comments stopped"))

(provide 'live-comments)
;;; live-comments.el ends here
