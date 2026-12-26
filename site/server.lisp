;;;; Static public site, independent of Emacs and IRC.
(require :asdf)
(let ((root (truename (or (uiop:getenv "FLUXION_ROOT") "../../Fluxion/"))))
  (push root asdf:*central-registry*)
  (assert (equal root (truename (asdf:system-source-directory "fluxion")))))
(if (find-package :quicklisp)
    (uiop:symbol-call :quicklisp :quickload "fluxion/hunchentoot" :silent t)
    (asdf:load-system "fluxion/hunchentoot"))

(defpackage #:clatter.site (:use #:cl) (:local-nicknames (#:fx #:fluxion)))
(in-package #:clatter.site)

(defparameter *page*
  (fx:render-page
   :title "Clatter | IRC in Common Lisp and Emacs Lisp"
   :head-html "<link rel='icon' href='/mark.svg'><link rel='stylesheet' href='/site.css'>
<meta name='theme-color' content='#0a1110'>
<meta name='description' content='Meet the CLatter terminal client, clatter-irc library, clatter.el for Emacs and the clatter-clim prototype. Try an offline IRC session.'>"
   :body-html (uiop:read-file-string "index.html") :script-path "/demo.js"))

(defparameter *assets*
  '(("/mark.svg" "image/svg+xml" "mark.svg")
    ("/signals.svg" "image/svg+xml" "signals.svg")
    ("/terminal.webp" "image/webp" "terminal.webp")
    ("/emacs.png" "image/png" "../images/screenshot.png")
    ("/site.css" "text/css" "site.css")
    ("/demo.js" "application/javascript" "demo.js")
    ("/grotesk.woff2" "font/woff2" "fonts/space-grotesk.woff2")
    ("/mono.woff2" "font/woff2" "fonts/ibm-plex-mono.woff2")))

(defun routes (handler)
  (declare (ignore handler))
  (lambda (env)
    (let* ((path (getf env :path-info))
           (get (member (getf env :request-method) '(:get :head)))
           (asset (assoc path *assets* :test #'equal)))
      (cond ((and get (equal path "/"))
             (list 200 '(:content-type "text/html; charset=utf-8" :cache-control "no-store"
                         :content-security-policy "default-src 'self'; connect-src 'none'; object-src 'none'; frame-ancestors 'none'; base-uri 'none'; form-action 'none'"
                         :referrer-policy "no-referrer") (list *page*)))
            ((and get asset)
             (list 200 (list :content-type (second asset)) (truename (third asset))))
            (t '(404 (:content-type "text/plain") ("Not found")))))))

(defvar *stopping* nil)
(defun main ()
  (let* ((*default-pathname-defaults* (uiop:getcwd))
         (app (fx:make-fluxion-app :server :hunchentoot
                                  :port (parse-integer (or (uiop:getenv "PORT") "5317"))
                                  :max-thread-count 64 :max-accept-count 96 :listen-backlog 96
                                  :request-log nil)))
    (fx:add-middleware app #'routes)
    (dolist (signal (list sb-unix:sigint sb-unix:sigterm))
      (sb-sys:enable-interrupt signal (lambda (&rest args) (declare (ignore args)) (setf *stopping* t))))
    (unwind-protect
         (progn (fx:start app nil :address "127.0.0.1" :debug nil)
                (loop until *stopping* do (sleep .25)))
      (fx:stop app))))

(let ((output (uiop:getenv "CLATTER_SITE_BUILD")))
  (if output
      (sb-ext:save-lisp-and-die output :executable t :save-runtime-options t
                                :toplevel (lambda () (sb-ext:disable-debugger) (main) (sb-ext:exit)))
      (main)))
