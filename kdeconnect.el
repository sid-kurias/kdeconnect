;;; kdeconnect.el --- KDE Connect interface library  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Visuwesh

;; Author: Visuwesh <visuweshm@gmail.com>
;; Keywords: files, text

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Find here a library to interface with KDE Connect via its DBus bus.

;;; Code:
(require 'dbus)

;;;; Utilities
;; Scratch file: ~/doc/scratch-20220516.el.
(defconst kdeconnect-daemon-service "org.kde.kdeconnect.daemon"
  "Name of the KDE Connect daemon DBus service.")

(defconst kdeconnect-device-interface "org.kde.kdeconnect.device"
  "Name of the KDE Connect device DBus interface.")

;; dbus-monitor, then opening kdeconnect-sms is super helpful.
(defun kdeconnect--devices ()
  "Return a list of full paths of all devices available.
Every device under the path /modules/kdeconnect/devices is
returned without any filtering."
  (mapcar (lambda (x) (concat "/modules/kdeconnect/devices/" x))
          (dbus-call-method :session kdeconnect-daemon-service "/modules/kdeconnect"
                            kdeconnect-daemon-service "devices")))

;;;###autoload
(defun kdeconnect-device-reachable-p (device)
  "Return non-nil if remote device DEVICE is paired and reachable."
  ;; See (dbus-introspect :session kdeconnect-daemon-service "/modules/kdeconnect/devices/76e88a7fc6d6b3e8")
  (and (dbus-get-property :session kdeconnect-daemon-service device
                          kdeconnect-device-interface "isPaired")
       (dbus-get-property :session kdeconnect-daemon-service device
                          kdeconnect-device-interface "isReachable")
       device))

;;;###autoload
(defun kdeconnect-reachable-devices ()
  "Return a list of paths of paired and reachable devices."
  (delq nil (mapcar #'kdeconnect-device-reachable-p
                    (kdeconnect--devices))))

(defun kdeconnect--device-name (path)
  "Return the device name of device with path PATH."
  (condition-case nil
      (dbus-get-property :session kdeconnect-daemon-service path
                         kdeconnect-device-interface "name")
    ;; This can happen sometimes.
    (error (file-name-nondirectory path))))

;;;###autoload
(defun kdeconnect-find-device-by-name (name)
  "Return path of remote device with display name NAME, nil if not."
  (let ((devices (kdeconnect--devices))
        donep)
    (while (and (null donep) devices)
      (when (equal name (kdeconnect--device-name (car devices)))
        (setq donep (car devices)))
      (setq devices (cdr devices)))
    donep))

;;;###autoload
(defun read-kdeconnect-device (prompt &optional devices)
  "Read device connected via KDE Connect and return its DBus path.
The prompt string is given by PROMPT.  If no devices are
connected, this function errors.
If optional argument DEVICES is non-nil, then use that instead of
reachable devices."
  (let ((devices (mapcar (lambda (x) (cons (kdeconnect--device-name x) x))
                         (or devices (kdeconnect-reachable-devices)))))
    (if devices
        (assoc-default (completing-read (format-prompt prompt (caar devices))
                                        devices nil 'req-match nil nil
                                        (caar devices))
                       devices)
      (error "No devices connected"))))

(defun kdeconnect--plugin-enabled-p (device plugin)
  "Return non-nil if plugin PLUGIN is enabled for device DEVICE."
  (dbus-call-method :session kdeconnect-daemon-service device
                    kdeconnect-device-interface "isPluginEnabled" plugin))

;;;; File & URL sharing
(defconst kdeconnect-device-share-interface
  (concat kdeconnect-device-interface ".share")
  "Interface name for the `share' plugin.")

(defvar url-unreserved-chars)
(defun kdeconnect--file-url (file-name)
  "Return file:// URL for the file FILE-NAME."
  (concat "file://" (url-hexify-string (expand-file-name file-name)
                                       (cons ?/ url-unreserved-chars))))

;;;###autoload
(defun kdeconnect-send-files (device files)
  "Send FILES to DEVICE via KDE Connect.
FILES is a list of files to send, and DEVICE is the DBus path of
the device to send it to.
This function errors when DEVICE does not have the `share' plugin
enabled."
  (unless (kdeconnect--plugin-enabled-p device "kdeconnect_share")
    (error "`kdeconnect_share' plugin is not enabled in device %s" device))
  (dbus-call-method :session kdeconnect-daemon-service (concat device "/share")
                    kdeconnect-device-share-interface "shareUrls"
                    (mapcar #'kdeconnect--file-url files)))

;;;###autoload
(defun kdeconnect-share-urls (device urls)
  "Send URLS to DEVICE via KDE Connect.
URLS is a list of URL to send, and DEVICE is the DBus path of the
device to send it to.
This function errors when DEVICE does not have the `share' plugin
enabled."
  (unless (kdeconnect--plugin-enabled-p device "kdeconnect_share")
    (error "`kdeconnect_share' plugin is not enabled in device %s" device))
  (dbus-call-method :session kdeconnect-daemon-service (concat device "/share")
                    kdeconnect-device-share-interface "shareUrls" urls))

(defconst kdeconnect-url-regexp (rx bos (or (seq "http" (? "s"))
                                               "magnet")
                                       ":")
  "Regexp a given string should match to be sent as a URL.")

;;;###autoload
(defun kdeconnect-send-region (begin end device)
  "Send BEGIN..END as URL or text depending on its nature to DEVICE.
See `kdeconnect-url-regexp'."
  (interactive
   (let ((beg (and (use-region-p) (region-beginning)))
         (end (and (use-region-p) (region-end))))
     (list beg end (read-kdeconnect-device "Select device"))))
  (let ((string (if (and begin end)
                    (buffer-substring-no-properties begin end)
                  (read-string "Send to device: "))))
    (dbus-call-method :session kdeconnect-daemon-service (concat device "/share")
                      kdeconnect-device-share-interface
                      (if (string-match-p kdeconnect-url-regexp string)
                          "shareUrl"
                        "shareText")
                      string)))

;;;; File system sharing
(defconst kdeconnect-sftp-interface
  (concat kdeconnect-device-interface ".sftp")
  "Interface name for filesystem share plugin.")

(defvar kdeconnect--mounted-devices '()
  "List of devices mounted.")

(defun kdeconnect--mounted-directories (device)
  "Return mounted directories of device DEVICE.
An alist (DIRNAME . DIR) where DIRNAME is the name of the
directory named in the device, and DIR is the absolute filename
of the directory."
  (let ((dir (dbus-call-method :session kdeconnect-daemon-service
                               (concat device "/sftp")
                               kdeconnect-sftp-interface "getDirectories"))
        ret)
    (dolist (d dir)
      (push (cons (caadr d) (car d)) ret))
    ret))

;;;###autoload
(defun kdeconnect-mount-device (device)
  "Mount remote device DEVICE and visit exposed directory in `dired'.
Exposed directories to visit is read from the user."
  (interactive (list (read-kdeconnect-device "Mount device")))
  (unless (kdeconnect--plugin-enabled-p device "kdeconnect_sftp")
    (error "Plugin `kdeconnect_sftp' not enabled for device `%s'" device))
  ;; TODO: This fails to wait?  After mounting the device, the
  ;; directory was not accessible!
  (unless (dbus-call-method :session kdeconnect-daemon-service
                            (concat device "/sftp")
                            kdeconnect-sftp-interface
                            "mountAndWait")
    (error "Failed to mount device `%s'" device))
  (push device kdeconnect--mounted-devices)
  (let* ((dirs (kdeconnect--mounted-directories device))
         (dir (completing-read "Goto directory: " dirs nil t)))
    (with-current-buffer (dired (assoc-default dir dirs))
      (rename-buffer (concat "*" (kdeconnect--device-name device)
                             ": " dir "*")))))

;;;###autoload
(defun kdeconnect-unmount-device (device)
  "Unmount mounted remote device DEVICE."
  (interactive (list (read-kdeconnect-device
                      "Unmount device"
                      kdeconnect--mounted-devices)))
  (dbus-call-method :session kdeconnect-daemon-service
                    (concat device "/sftp") kdeconnect-sftp-interface
                    "unmount")
  (setq kdeconnect--mounted-devices
        (delete device kdeconnect--mounted-devices)))

;;;; Report battery percentage
(defvar kdeconnect-device-battery-interface
  (concat kdeconnect-device-interface ".battery")
  "Interface name for battery plugin.")

;;;;###autoload
(defun kdeconnect-device-battery (device)
  "Report battery charge and charging status of DEVICE."
  (interactive (list (read-kdeconnect-device "Report battery of device")))
  (unless (kdeconnect--plugin-enabled-p device "kdeconnect_battery")
    (error "Plugin `kdeconnect_battery' not enabled for device `%s'" device))
  (message "%d%%%s"
           (dbus-get-property :session kdeconnect-daemon-service
                              (concat device "/battery")
                              kdeconnect-device-battery-interface
                              "charge")
           (if (dbus-get-property :session kdeconnect-daemon-service
                                  (concat device "/battery")
                                  kdeconnect-device-battery-interface
                                  "isCharging")
               "+"
             "")))

;;;; Dired integration
(declare-function dired-get-marked-files "dired"
                  (&optional localp arg filter
                   distinguish-one-marked error))

;;;###autoload
(defun dired-send-via-kdeconnect (device)
  "Send the marked files to DEVICE via kdeconnect."
  (interactive
   (condition-case nil
       (list (read-kdeconnect-device "Select the device, good sire"))
     (error (user-error "No device connected")))
   dired-mode)
  (kdeconnect-send-files device (dired-get-marked-files)))

(provide 'kdeconnect)
;;; kdeconnect.el ends here
