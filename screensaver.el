;;; screensaver.el --- an Emacs-based screensaver for X -*- lexical-binding: t -*-
;; Copyright (C) 2019 Lars Magne Ingebrigtsen

;; Author: Lars Magne Ingebrigtsen <larsi@gnus.org>
;; Keywords: extensions, processes

;; screensaver.el is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 2, or (at your option)
;; any later version.

;; screensaver.el is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.	 See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with GNU Emacs; see the file COPYING.  If not, write to the
;; Free Software Foundation, Inc., 59 Temple Place - Suite 330,
;; Boston, MA 02111-1307, USA.

;;; Commentary:

;; This package requires the xelb library to talk to X:
;; git clone https://github.com/ch11ng/xelb.git

;; (push "~/src/screensaver.el" load-path)
;; (autoload 'screensaver-start "screensaver" nil t)
;; (autoload 'screensaver-hide-and-start "screensaver" nil t)

;; (screensaver-start 300 (lambda (seconds) (unless seconds (screensaver-display-image "/music/repository/Four Tet/New Energy/sleeve.jpg"))))

;; To start from the command line, you'd typically say something like:
;;
;; $ emacs --funcall screensaver-hide-and-start
;;
;; which will start a normal Emacs frame and then hide it. 
;;
;; $ emacs --eval "(screensaver-hide-and-start 60 'my-display-function)"
;;
;; to make it trigger after 60 seconds and call the function mentioned
;; to screensave.

;; The xcb window manipulation stuff was cribbed from
;; https://github.com/Vannil/cheerilee.el

;;; Code:

(require 'xcb)
(require 'xcb-screensaver)
(require 'xcb-ewmh)
(require 'xcb-bigreq)
(require 'color)

(defvar screensaver-display ":0"
  "The display we're running on.")

(defvar screensaver-image nil
  "Function to be called to return an image file.
It takes one parameter, which is either nil, or the time passed
since the previous time the function was called.")

(defvar screensaver--timer nil)
(defvar screensaver--timeout (* 5 60))
(defvar screensaver--hidden nil)

(defun screensaver-hide-and-start (&optional timeout action)
  "Like `screensaver-start', but hide the selected frame first."
  (let ((frame (selected-frame)))
    (make-frame-invisible frame t)
    (set-frame-width frame 0 nil t)
    (set-frame-height frame 0 nil t)
    (set-frame-position (selected-frame) -200 -200))
  (setq screensaver--hidden t)
  (screensaver-start timeout action))

(defun screensaver-start (&optional timeout action)
  "Start saving the screen after TIMEOUT seconds.
Perform ACTION when saving the screen.  The default is to display
a blank Emacs frame.

ACTION should be a function that takes a single parameter.  When
TIMEOUT has passed, the function is called with nil as the
parameter, and it will then be called about every five seconds
with the number of elapsed seconds as the parameter.  The
function is called in the buffer that's displayed on the screen,
and the function is free to do whatever it wants in that buffer.

The function should return non-nil if it changed anything."
  (interactive)
  (screensaver-stop)
  (when timeout
    (setq screensaver--timeout timeout))
  (setq screensaver--timer (screensaver--schedule)))

(defun screensaver-stop ()
  "Stop saving the screen."
  (interactive)
  (when screensaver--timer
    (cancel-timer screensaver--timer)
    (setq screensaver--timer nil)))

(defun screensaver-activate ()
  "Activate the screensaver immediately."
  (interactive)
  (screensaver--activate))

(defun screensaver--schedule ()
  "Compute the first likely time that screen saving can happen."
  (let ((idle (plist-get (screensaver--get-idle) :idle)))
    (when (>= (/ idle 1000) screensaver--timeout)
      ;; We've already been activated.
      (unless (get-buffer "*screensaver*")
	(ignore-errors (screensaver--activate))))
    (screensaver-stop)
    (setq screensaver--timer
	  (run-at-time (- screensaver--timeout (/ idle 1000)) nil
		       'screensaver--schedule))))

(defmacro screensaver--with-x (&rest body)
  `(let* ((x (xcb:connect screensaver-display))
	  (root (slot-value (car (slot-value (xcb:get-setup x) 'roots))
                            'root)))
     (unwind-protect
	 (progn
	   ,@body)
       (xcb:flush x)
       (xcb:disconnect x))))

(defun screensaver--get-active-window ()
  (screensaver--with-x
   (cl-destructuring-bind (res err)
       (xcb:+request+reply x
			   (make-instance 'xcb:GetInputFocus))
     (if res
	 (screensaver--find-real-window x (slot-value res 'focus))
       (screensaver--error (car err))))))

(defun screensaver--find-real-window (x id)
  "Return ID if it's a real window, or the first parent it finds that's real."
  (if (screensaver--real-window-p x id)
      id
    (let ((parent
	   (slot-value
	    (xcb:+request-unchecked+reply x
		(make-instance 'xcb:QueryTree
			       :window id))
	    'parent)))
      (if parent
	  (screensaver--find-real-window x parent)
	id))))

(defun screensaver--real-window-p (x id)
  "Determine if ID is a real window based on whether it has a WM_CLASS."
  (plusp
   (length
    (slot-value
     (xcb:+request-unchecked+reply x
	 (make-instance 'xcb:GetProperty
			:delete 0
			:window id
			:type xcb:Atom:STRING
			:property xcb:Atom:WM_CLASS
			:long-length 256
			:long-offset 0))
     'value))))

(defun screensaver--set-active-window (x id)
  (xcb:+request x
      (make-instance 'xcb:SetInputFocus
		     :revert-to xcb:InputFocus:Parent
		     :focus id
		     :time xcb:Time:CurrentTime)))

(defun screensaver--random-chunks (x y width height budget max-size)
  "Divide a rectangle into at most BUDGET randomly sized chunks.
The rectangle is at X, Y and is WIDTH by HEIGHT pixels.  No chunk is
wider or taller than MAX-SIZE.  Return a list of (X Y WIDTH HEIGHT)
elements that cover the rectangle exactly, without overlaps.
BUDGET must be at least the number of MAX-SIZE squares needed to
cover the rectangle."
  (cl-flet ((needed (w h) (* (ceiling w max-size) (ceiling h max-size))))
    (if (or (= budget 1)
	    ;; Don't keep cutting up pieces that are already small.
	    (and (= (needed width height) 1)
		 (< (max width height) 60)))
	(list (list x y width height))
      (let (horizontal cut w1 h1 w2 h2)
	(cl-flet ((try (horiz pos)
		    (setq horizontal horiz
			  cut pos
			  w1 (if horiz pos width)
			  h1 (if horiz height pos)
			  w2 (if horiz (- width pos) width)
			  h2 (if horiz height (- height pos)))
		    (<= (+ (needed w1 h1) (needed w2 h2)) budget)))
	  ;; Try some random cuts, mostly across the longer side, 20-80%
	  ;; of the way along.
	  (unless (cl-loop repeat 10
			   for horiz = (< (random (+ (* width width)
						     (* height height)))
					  (* width width))
			   for size = (if horiz width height)
			   thereis (try horiz
					(max 1 (+ (/ size 5)
						  (random (max 1 (/ (* size 3) 5)))))))
	    ;; The budget is too tight for those, so pick a cut that
	    ;; doesn't increase the number of chunks needed.
	    (let* ((horiz (> width max-size))
		   (size (if horiz width height))
		   (n (ceiling size max-size))
		   (slack (- (* n max-size) size)))
	      (try horiz (- (* (1+ (random (1- n))) max-size)
			    (random (1+ slack)))))))
	;; Hand out the spare budget randomly, weighted by area.
	(let* ((need1 (needed w1 h1))
	       (need2 (needed w2 h2))
	       (extra (cl-loop repeat (- budget need1 need2)
			       count (< (random (* width height)) (* w1 h1)))))
	  (nconc (screensaver--random-chunks
		  x y w1 h1 (+ need1 extra) max-size)
		 (screensaver--random-chunks
		  (if horizontal (+ x cut) x)
		  (if horizontal y (+ y cut))
		  w2 h2 (- budget need1 extra) max-size)))))))

(defun screensaver--shuffle (list)
  "Return the elements of LIST in random order."
  (mapcar #'cdr
	  (sort (mapcar (lambda (elem) (cons (random) elem)) list)
		#'car-less-than-car)))

(defun screensaver--activate ()
  (let ((start (float-time))
	(times 0)
	x)
    (unwind-protect
	(progn
	  (setq x (xcb:connect screensaver-display))
	  ;; Probably not necessary to initialise the extended
	  ;; window manager hints, but be future-proof.  Ish.
	  (xcb:ewmh:init x t)
	  ;; Put a transparent window on the screen.
	  (let* ((width (or nil (x-display-pixel-width)))
		 (height (or nil (x-display-pixel-height)))
		 (id (screensaver--make-window x width height))
		 (event-triggered nil))
	    (screensaver--set-active-window x id)
	    (dolist (event '(xcb:ButtonPress
			     xcb:MotionNotify
			     xcb:KeyPress))
	      ;; Register event handling on this window to stop
	      ;; saving the screen when something happens (button
	      ;; presses, mouse moves and key presses).
	      (xcb:+event x event
			  (lambda (&rest event)
			    (setq event-triggered nil))))
	    (run-at-time 20 nil (lambda () (setq event-triggered t)))
	    (when screensaver-image
	      (let ((file (funcall screensaver-image nil)))
		(when (file-exists-p file)
		  (screensaver--display-image file
					      x id width height
					      (lambda ()
						event-triggered)))))
	    (while (not event-triggered)
	      (sleep-for 0.1)
	      ;; Allow updating every second.
	      (when (and (> (- (float-time) start) 1)
			 (zerop (mod (cl-incf times) 10)))
		(when-let ((file (funcall screensaver-image
					  (- (float-time) start))))
		  (when (file-exists-p file)
		    (screensaver--display-image
		     file x id width height
		     (lambda ()
		       event-triggered))))))))
      (xcb:disconnect x))))

(defun screensaver--display-image (file x window width height stop-callback)
  (let ((gid (xcb:generate-id x)))
    ;; Set up a "graphics context", which is just a bag of
    ;; colour/line/etc settings used when drawing.
    (xcb:-+request
     x
     (make-instance 'xcb:CreateGC
		    :cid gid
		    :drawable window
		    :value-mask (logior xcb:GC:Foreground
					xcb:GC:Background
					xcb:GC:GraphicsExposures
					xcb:GC:LineWidth)
		    :foreground (screensaver--get-color "green")
		    :background (screensaver--get-color "red")
		    :line-width 10
		    :graphics-exposures xcb:GX:clear))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert-file-contents-literally file)
      (call-process-region
       (point-min) (point-max) "convert" t (current-buffer) t
       (format "%s:-" (cadr (split-string
			     (screensaver--content-type (buffer-string))
			     "/")))
       "-resize" (format "%dx%d" width height)
       "-background" "black" "-gravity" "center"
       "-extent" (format "%dx%d" width height) "png:-")
      ;; Transform the image into RGB (with padding) data (in
      ;; little-endian 32-bit order).
      (call-process-region
       (point-min) (point-max) "stream" t (current-buffer) t
       "-map" "bgrp" "-storage-type" "char" "png:-" "-")
      ;; Now we have the RGB data in the buffer, and the image is the
      ;; same dimensions as the window (see the "convert" invocation).
      ;; Transfer the data to the X server in chunks, since we can't do
      ;; it in one go.
      (xcb:+request+reply x (make-instance 'xcb:bigreq:Enable))
      (let* ((max-size 255)
	     (min-chunks (* (ceiling width max-size)
			    (ceiling height max-size))))
	(cl-loop for (x-offset y-offset chunk-width chunk-height)
		 in (screensaver--shuffle
		     (screensaver--random-chunks
		      0 0 width height (* 3 min-chunks) max-size))
		 while (not (funcall stop-callback))
		 do
		 (sit-for 0.01)
		 (xcb:-+request
		  x
		  (make-instance
		   'xcb:PutImage
		   :format xcb:ImageFormat:ZPixmap
		   :drawable window
		   :gc gid
		   :width chunk-width
		   :height chunk-height
		   :dst-x x-offset
		   :dst-y y-offset
		   :left-pad 0
		   :depth 24
		   :data (screensaver--to-string
			  (screensaver--image-chunk
			   width height
			   chunk-width chunk-height
			   x-offset y-offset))))
		 (xcb:flush x))))))

(defun screensaver--to-string (lines)
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (mapc #'insert lines)
    (buffer-string)))

(defun screensaver--image-chunk (width height chunk-width chunk-height
				       x-offset y-offset)
  (cl-loop for y from 0 upto (1- chunk-height)
	   for start = (+ (* (+ y-offset y) width 4) (* x-offset 4) 1)
	   collect (buffer-substring start (+ start (* chunk-width 4)))))

(defun screensaver--content-type (image)
  ;; Get the MIME type by running "file" over it.
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert image)
    (call-process-region (point-min) (point-max)
			 "file" t (current-buffer) nil
			 "--mime-type" "-")
    (cadr (split-string (buffer-string)))))

(defun screensaver--resize (x id &optional width height)
  (unless (numberp width)
    (setq width (+ (x-display-pixel-width) 100)
	  height (+ (x-display-pixel-height) 100)))
  (xcb:-+request
   x
   (make-instance 'xcb:ConfigureWindow
		  :window id
		  :value-mask (logior xcb:ConfigWindow:Width
				      xcb:ConfigWindow:Height)
		  :width width
		  :height height))
  (xcb:flush x))

(defun screensaver-display-image (file)
  "Example action that can be performed when the screensaver activates."
  (let* ((window-height (min (window-size nil nil t)
			     (x-display-pixel-height)))
	 (window-width (min (window-size nil t t)
			    (x-display-pixel-width)))
	 (svg (svg-create window-width window-height))
	 (image-size (image-size (create-image file) t))
	 ;; Fit the image to the window.
	 (image-height window-height)
	 (image-width (* (car image-size)
			 (/ window-height (float (cdr image-size))))))
    (when (> image-width window-width)
      (setq image-width window-width
	    image-height (* (cdr image-size)
			    (/ window-width (float (car image-size))))))
    (svg-rectangle svg 0 0 window-width window-height
		   :fill "#000000")
    (svg-embed svg file (mailcap-file-name-to-mime-type file) nil
	       :y (/ (- window-height image-height) 2)
	       :x (/ (- window-width image-width) 2)
	       :width image-width
	       :height image-height)
    (insert-image (svg-image svg))))

(defun screensaver--get-idle ()
  (screensaver--with-x
   (when (zerop (slot-value (xcb:get-extension-data x 'xcb:screensaver)
			    'present))
     (error "No screensaver present in the X server"))
   (cl-destructuring-bind (res err)
       (xcb:+request+reply x
			   (make-instance 'xcb:screensaver:QueryInfo
					  :drawable root))
     (if res
	 (list :idle (slot-value res 'ms-since-user-input))
       (screensaver--error (car err))))))

(defun screensaver--error (error)
  (cl-loop for slot in (object-slots error)
	   collect (cons slot (slot-value error slot))))

(defun screensaver--get-color (name)
  "Return the value of the color specified by NAME."
  (let* ((color (mapcar #'float (color-values name)))
	 (white (mapcar #'float (color-values "white")))
	 (hex (color-rgb-to-hex
	       (/ (nth 0 color) (nth 0 white))
	       (/ (nth 1 color) (nth 1 white))
	       (/ (nth 2 color) (nth 2 white)))))
    (string-to-number (substring hex 1) 16)))

(defun screensaver--make-window (x width height)
  "Create the window that'll get the events from X."
  (let ((root (slot-value (car (slot-value (xcb:get-setup x) 'roots))
                          'root))
	(id (xcb:generate-id x))
	(name "Screensaver Layer"))
    (xcb:-+request
     x (make-instance 'xcb:CreateWindow
		      :depth xcb:WindowClass:CopyFromParent
		      :wid id
		      :parent root
		      :x 0
		      :y 0
		      :width width
		      :height height
		      :border-width 1
		      :class xcb:WindowClass:InputOutput
		      :visual 0
		      :value-mask (logior xcb:CW:EventMask
					  xcb:CW:BackingStore
					  xcb:CW:OverrideRedirect)
		      :backing-store xcb:BackingStore:Always
		      :event-mask (logior xcb:EventMask:Exposure
					  xcb:EventMask:ButtonPress
					  xcb:EventMask:ButtonRelease
					  xcb:EventMask:StructureNotify
					  xcb:EventMask:PointerMotion
					  xcb:EventMask:KeyPress
					  xcb:EventMask:KeyRelease)
		      :background-pixel (screensaver--get-color "blue")
		      :override-redirect 1))
    ;; Give the window a name (not really necessary).
    (xcb:-+request x (make-instance 'xcb:ChangeProperty
				    :mode xcb:PropMode:Replace
				    :window id
				    :property xcb:Atom:WM_NAME
				    :type xcb:Atom:STRING
				    :format 8
				    :data-len (length name)
				    :data name))
    ;; Display the window on the screen.
    (xcb:-+request x (make-instance 'xcb:MapWindow :window id))
    ;; Flush all the commands, which will make X actually do the
    ;; preceding actions.
    (xcb:flush x)
    ;; Return the window id.
    id))

(provide 'screensaver)

;;; screensaver.el ends here
