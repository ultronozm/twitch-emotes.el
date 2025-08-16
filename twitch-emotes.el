;;; twitch-emotes.el --- Display Twitch emotes in ERC -*- lexical-binding: t; -*-

;; Author: Ultrono
;; Version: 0.1
;; Keywords: erc, twitch
;; Package-Requires: ((emacs "26.1"))

;;; Commentary:
;; A simple package to display Twitch emotes in ERC chat.

;;; Code:
(require 'erc)
(require 'url)

(defgroup twitch-emotes nil
  "Settings for Twitch emotes in ERC."
  :group 'erc)

(defcustom twitch-emotes-dir (expand-file-name "twitch-emotes" user-emacs-directory)
  "Directory to store Twitch emote images."
  :type 'directory
  :group 'twitch-emotes)

(defcustom twitch-emotes-size 20
  "Size in pixels for Twitch emotes."
  :type 'integer
  :group 'twitch-emotes)

(defcustom twitch-emotes-refresh-interval 0.5
  "Seconds between automatic emote refreshes."
  :type 'number
  :group 'twitch-emotes)

(defvar twitch-emotes-list
  '(("Kappa" . "25")
    ("PogChamp" . "88")
    ("LUL" . "425618")
    ("BibleThump" . "86")
    ("KEKW" . "580816")
    ("monkaS" . "517198")
    ("TriHard" . "120232")
    ("cmonBruh" . "84608")
    ("KappaPride" . "55338")
    ("OMEGALUL" . "583089")
    ("Jebaited" . "114836")
    ("DansGame" . "33")
    ("PepeLaugh" . "1035672")
    ("WutFace" . "28087")
    ("Sadge" . "305890853")
    ("PogU" . "305783553")
    ("4Head" . "354")
    ("NotLikeThis" . "58765")
    ("ResidentSleeper" . "245")
    ("FailFish" . "360")
    ("AYAYA" . "301423973")
    ("BabyRage" . "22639")
    ("FrankerZ" . "65")
    ("Kreygasm" . "41")
    ("OhMyDog" . "81103")
    ("SwiftRage" . "34")
    ("FeelsBadMan" . "55767")
    ("FeelsGoodMan" . "55768")
    ("DinoDance" . "96380"))
  "List of Twitch emotes with their IDs.")

(defvar twitch-emotes-timer nil
  "Timer for automatic emote refreshing.")

(defun twitch-emotes-ensure-dir ()
  "Make sure the emotes directory exists."
  (unless (file-exists-p twitch-emotes-dir)
    (make-directory twitch-emotes-dir t)))

(defun twitch-emotes-get-file (emote-id)
  "Get filename for emote with EMOTE-ID."
  (unless (file-exists-p twitch-emotes-dir)
    (make-directory twitch-emotes-dir t))
  (let ((file (expand-file-name (format "%s.png" emote-id) twitch-emotes-dir)))
    (unless (file-exists-p file)
      (condition-case err
          (url-copy-file 
           (format "https://static-cdn.jtvnw.net/emoticons/v2/%s/default/dark/3.0" emote-id)
           file t)
        (error
         (message "Failed to download emote %s: %s" emote-id (error-message-string err)))))
    (when (file-exists-p file)
      file)))

(defun twitch-emotes-check-word-boundaries (beg end)
  "Check if emote at positions BEG to END has word boundaries."
  (and (or (= beg (point-min))
           (not (string-match-p "[[:alnum:]_]" (buffer-substring (1- beg) beg))))
       (or (= end (point-max))
           (not (string-match-p "[[:alnum:]_]" (buffer-substring end (1+ end)))))))

(defun twitch-emotes-replace-in-buffer ()
  "Replace all known Twitch emotes with images in the current buffer."
  (interactive)
  (when (eq major-mode 'erc-mode)
    (let ((inhibit-read-only t)
          (buf-name (buffer-name)))
      (when (not (string= buf-name "twitch-emotes.el"))
        (save-excursion
          (dolist (emote twitch-emotes-list)
            (let ((emote-name (car emote))
                  (emote-id (cdr emote)))
              (goto-char (point-min))
              (while (search-forward emote-name nil t)
                (let ((start (match-beginning 0))
                      (end (match-end 0)))
                  (when (twitch-emotes-check-word-boundaries start end)
                    (let ((file (twitch-emotes-get-file emote-id)))
                      (remove-text-properties start end '(display))
                      (when file
                        (condition-case err
                            (put-text-property
                             start end
                             'display (create-image file 'png nil 
                                                    :height twitch-emotes-size 
                                                    :width twitch-emotes-size))
                          (error
                           (message "Failed to display emote %s: %s" 
                                    emote-name (error-message-string err))))))))))))))))

(defun twitch-emotes-update-all-erc-buffers ()
  "Update all ERC buffers with emotes."
  (interactive)
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (eq major-mode 'erc-mode)
        (twitch-emotes-replace-in-buffer)))))

;;;###autoload
(define-minor-mode twitch-emotes-mode
  "Toggle displaying Twitch emotes in ERC."
  :lighter " TwitchEmotes"
  :global t
  (if twitch-emotes-mode
      (progn
        (add-hook 'erc-mode-hook #'twitch-emotes-mode)
        (twitch-emotes-ensure-dir)
        (when (and (boundp 'twitch-emotes-timer)
                   (timerp twitch-emotes-timer))
          (cancel-timer twitch-emotes-timer))
        (setq twitch-emotes-timer
              (run-with-timer
               0 twitch-emotes-refresh-interval
               #'twitch-emotes-update-all-erc-buffers))
        (add-hook 'window-configuration-change-hook #'twitch-emotes-update-all-erc-buffers)
        (define-key erc-mode-map (kbd "C-c e") #'twitch-emotes-update-all-erc-buffers)
        (twitch-emotes-update-all-erc-buffers))
    (remove-hook 'erc-mode-hook #'twitch-emotes-mode)
    (remove-hook 'window-configuration-change-hook #'twitch-emotes-update-all-erc-buffers)
    (when (and (boundp 'twitch-emotes-timer)
               (timerp twitch-emotes-timer))
      (cancel-timer twitch-emotes-timer)
      (setq twitch-emotes-timer nil))))

;;;###autoload
(defun twitch-emotes-setup ()
  "Set up Twitch emotes in current buffer."
  (interactive)
  (twitch-emotes-mode 1))

(with-eval-after-load 'erc
  (add-hook 'erc-mode-hook #'twitch-emotes-mode))

(provide 'twitch-emotes)
;;; twitch-emotes.el ends here
