;;;; nuclear-mass.lisp
(in-package #:nuclear-mass)


(declaim (inline atomic-units->mev))
(defun atomic-units->mev (u)
  (* u +atomic-units->mev+))

(declaim (inline atomic-units->kev))
(defun atomic-units->kev (u)
  (* 1000.0 (* u +atomic-units->mev+)))

(declaim (inline mev->atomic-units))
(defun mev->atomic-units (mev)
  (/ mev +atomic-units->mev+))

(defun get-nuclei-info (string)
  "Pull the info from the mass table hash."
  (arrows:->> string
	      translate-nucleus-name
	      (apply #'str:concat)
	      (sera:@ *mass-table*)))

(defun electron-binding-energy (charge-number)
  "Binding energy in keV. Adapted from Eq.A4 of Lunney et. al. 2003."
  (/ (+ (* 14.4381 (expt charge-number 2.39))
	(* 1.55468e-6 (expt charge-number 5.35)))
     1000.0))

(defun atomic-mass->nuclear-mass (atomic-mass charge-number)
  "Converts an atomic mass to nuclear mass. ATOMIC-MASS is
an instance of the MEASUREMENT class."
  (let ((binding-energy (electron-binding-energy charge-number))
	(total-electron-mass (* +electron-mass+ charge-number))
	(mass-kev (atomic-units->kev (value atomic-mass))))
    (make-instance 'measurement
		   :value (mev->atomic-units (/ (+ (- mass-kev total-electron-mass)
						   binding-energy)
						1000.0))
		   :uncertainty (uncertainty atomic-mass))))

(defclass nucleus ()
  ((mass-number :accessor mass-number :initarg :mass-number)
   (charge-number :accessor charge-number :initarg :charge-number)
   (name :accessor name :initarg :name)
   (atomic-mass :accessor atomic-mass :initarg :atomic-mass)
   (nuclear-mass :accessor nuclear-mass :initarg :nuclear-mass)
   (mass-excess :accessor mass-excess :initarg :mass-excess)
   (nuclear-mass-excess :accessor nuclear-mass-excess :initarg :nuclear-mass-excess)))

(defclass measurement () 
  ((value :initarg :value :accessor value)
   (uncertainty :initarg :uncertainty :accessor uncertainty)))

(defmethod initialize-instance :after ((nuc nucleus) &rest initargs)
  (declare (ignorable initargs))
  (when (string= (slot-value nuc 'name) "g")
    (setf (slot-value nuc 'nuclear-mass) 0.0)
    (return-from initialize-instance
      (setf (slot-value nuc 'nuclear-mass-excess)
	    (make-instance 'measurement :value 0.0 :uncertainty 0.0))))
  (setf (slot-value nuc 'nuclear-mass)
	(atomic-mass->nuclear-mass (slot-value nuc 'atomic-mass)
				   (slot-value nuc 'charge-number))
	;; nuclear mass excess calculation
	(slot-value nuc 'nuclear-mass-excess)
	(make-instance 'measurement
		       :value (+ (- (value (slot-value nuc 'mass-excess))
				    (* +electron-mass+ (slot-value nuc 'charge-number)))
				 (electron-binding-energy (slot-value nuc 'charge-number)))
		       :uncertainty (uncertainty (slot-value nuc 'mass-excess)))))

(defmethod print-object ((nuc nucleus) out)
  (print-unreadable-object (nuc out :type t)
    (format out "{Name: ~A | A = ~A | Z = ~A | Atomic Mass = ~,3F | Nuclear Mass = ~,3F}"
	    (name nuc)
	    (mass-number nuc)
	    (charge-number nuc)
	    (value (atomic-mass nuc))
	    (value (nuclear-mass nuc)))))

(defmethod print-object ((obj measurement) out)
  (print-unreadable-object (obj out :type t)
    (format out "{VALUE: ~,3F | UNC: ~,3E}" (value obj) (uncertainty obj))))

(defun make-photon ()
  (make-instance 'nucleus
		 :charge-number 0
		 :mass-number 0
		 :name "g"
		 :atomic-mass (make-instance 'measurement :value 0d0 :uncertainty 0d0)))

(defun make-nucleus (nucleus-name)
  "Creates a nucleus object from a string containing the atomic mass number and element name."
  (when (or (string= nucleus-name "g")
	    (string= nucleus-name "G"))
    (return-from make-nucleus (make-photon)))
  (let ((info (get-nuclei-info nucleus-name)))
    (make-instance 'nucleus
		   :charge-number (aref info 0)
		   :mass-number (aref info 1)
		   :name (aref info 2)
		   :atomic-mass
		   (make-instance 'measurement
				  :value (aref info 3)
				  :uncertainty (aref info 4))
		   :mass-excess
		   (make-instance 'measurement
				  :value (aref info 5)
				  :uncertainty (aref info 6)))))

(defun make-nucleus-from-atomic-number (atomic-mass-number atomic-number)
  "Creates a nucleus object from a mass and atomic number."
  (arrows:->> atomic-number
	      (aref *atomic-number-to-mass-name*)
	      (format nil "~A~A" atomic-mass-number)
	      (make-nucleus)))


(defun get-atomic-mass (nucleus-name)
  "If you just want an atomic mass and uncertainty."
  (let ((mass (atomic-mass (make-nucleus nucleus-name))))
    (values (value mass)
	    (uncertainty mass))))

(defun get-nuclear-mass (nucleus-name)
  "If you just want a nuclear mass and uncertainty."
  (let ((mass (nuclear-mass (make-nucleus nucleus-name))))
    (values (value mass)
	    (uncertainty mass))))

(defparameter *default-mass-function* #'get-atomic-mass)

(defun add-nuclei (&rest nuc)
  "Find the compound system from two nuclei."
  (let* ((nuc-list (mapcar #'make-nucleus nuc))
	 (a (reduce #'+ nuc-list :key #'mass-number))
	 (z (reduce #'+ nuc-list :key #'charge-number)))
    (make-nucleus-from-atomic-number a z)))


(defmacro with-nuclear-masses (mass-list &body body)
  `(prog1
       (let ,(append `((*default-mass-function* #'get-nuclear-mass))
		     (loop for mass in mass-list
			   collect `(,mass (get-nuclear-mass ,(string mass)))))
	 ,@body)
     ;; If the symbol did not have a value, unintern it
     (mapc #'unintern
	   ',(remove-if #'boundp mass-list))))

(defmacro with-atomic-masses (mass-list &body body)
  `(prog1
       (let ,(append `((*default-mass-function* #'get-atomic-mass))
		     (loop for mass in mass-list
			   collect `(,mass (get-atomic-mass ,(string mass)))))
	 ,@body)
     ;; If the symbol did not have a value, unintern it
     (mapc #'unintern
	   ',(remove-if #'boundp mass-list))))
