(in-package #:nuclear-mass)

(defun q-value (nuclei-in nuclei-out &key (mass-function *default-mass-function*))
  "Calculate the q-value in keV according to a :mass-function. Default is nuclear mass."
  (let ((initial 0d0)
	(final 0d0)
	(uncertainty 0d0))
    ;; first do the initial masses
    (loop :for (mass unc) :in (mapcar (lambda (nuc)
					(multiple-value-list
					 (funcall mass-function nuc)))
				      nuclei-in)
	  :do
	     (incf initial mass)
	     (incf uncertainty (expt unc 2)))
    ;; next the final
    (loop :for (mass unc) :in (mapcar (lambda (nuc)
					(multiple-value-list
					 (funcall mass-function nuc)))
				      nuclei-out)
	  :do
	     (incf final mass)
	     (incf uncertainty (expt unc 2)))
    ;; convert to keV
    (values (atomic-units->kev (- initial final))
	    (atomic-units->kev (sqrt uncertainty)))))

(defun bombarding->excitation-energy (lab-energy projectile target ejectile recoil
				      &key (mass-function *default-mass-function*))
  "Convert a laboratory bombarding energy to an excitation energy."
  (let* ((proj (funcall mass-function projectile))
	 (targ (funcall mass-function target))
	 (eject (funcall mass-function ejectile))
	 (reco (funcall mass-function recoil))
	 (com-energy (* lab-energy (/ targ (+ targ proj)))))
    (multiple-value-bind (q dq)
	(q-value (list projectile target) (list ejectile recoil))
      (values (+ q com-energy)
	      dq))))

(defun de-broglie-wavelength (projectile target energy &key (mass-function *default-mass-function*))
  "Calculate the center of mass de-Broglie wavelength from a laboratory resonance energy (keV).
See Iliadis Eq. 4.107"
  (let ((m-0 (funcall mass-function projectile))
	(m-1 (funcall mass-function target)))
    (* (/ (+ m-0 m-1) m-1)
       (sqrt
	(/ (* 4.125d-18 2.0)
	   (* m-0 (* 1000.0 energy)))))))

(defun reduced-mass (projectile target &key (mass-function *default-mass-function*))
  (let ((m-0 (funcall mass-function projectile))
	(m-1 (funcall mass-function target)))
    (/ (* m-0 m-1) (+ m-0 m-1))))

(defmacro define-com-coversion (base-name projectile)
  "Macro to define com to lab and lab to com conversion functions
for a specific projectile."
  `(progn
     (defun ,(intern (string-upcase
		      (str:concat (string base-name) "-lab->com")))
	 (target energy &key (mass-function *default-mass-function*))
       (let ((proj (funcall mass-function ,(string projectile)))
	     (targ (funcall mass-function target)))
	 (* energy (/ targ (+ proj targ)))))
     (defun ,(intern (string-upcase
		      (str:concat (string base-name) "-com->lab")))
	 (target energy &key (mass-function *default-mass-function*))
       (let ((proj (funcall mass-function ,(string projectile)))
	     (targ (funcall mass-function target)))
	 (* energy (/ (+ proj targ) targ))))))

(define-com-coversion p-g 1h)
(define-com-coversion a-g 4he)


(defun nuclear-radius (r0 projectile target &key (mass-function *default-mass-function*))
  (let ((m-0 (funcall mass-function projectile))
	(m-1 (funcall mass-function target)))
    (* r0 (+ (expt m-0 1/3)
	     (expt m-1 1/3)))))

(defun gamow-peak (projectile target temperature)
  "Calculate the gamow peak energy for a given TEMPERATURE in GK."
  (with-slots ((m0 atomic-mass) (z0 charge-number)) (make-nucleus projectile)
    (with-slots ((m1 atomic-mass) (z1 charge-number)) (make-nucleus target)
      (let* ((m0 (value m0))
	     (m1 (value m1))
	     (const (* (sqr z0)
		       (sqr z1)
		       (/ (* m0 m1)
			  (+ m0 m1))))
	     (peak 
	       (* 0.1220 1000.0
		  (expt
		   (* const
		      (sqr temperature))
		   1/3)))
	     (width (* 0.2368 1000.0
		       (expt
			(* const (expt temperature 5))
			1/6))))
	(values peak width)))))


(deftype lifetime-or-half-life ()
  '(member :lifetime :half-life))

(declaim (ftype (function (number &optional lifetime-or-half-life) number) line-width))
(defun line-width (value &optional (lifetime-or-half-life :lifetime))
  "Returns the line width in eV."
  (case lifetime-or-half-life
    (:lifetime (/ +h-bar+ value))
    (:half-life (/ +h-bar+
		   (/ value (log 2))))))

(defun half-life->lifetime (half-life)
  "Convert half-life to lifetime."
  (/ half-life (log 2)))

(defun lifetime->half-life (lifetime)
  "Convert lifetime to half-life."
  (* lifetime (log 2)))

(defun gamow-factor (projectile target energy)
  "Eq. 3.71 and Eq. 3.75 in Iliadis. Energy in MeV."
  (with-slots ((m0 atomic-mass) (z0 charge-number)) (make-nucleus projectile)
    (with-slots ((m1 atomic-mass) (z1 charge-number)) (make-nucleus target)
      (let ((2-pi-eta  (* 0.98951013 z0 z1 (sqrt (* (/ (* (value m0) (value m1))
						       (+ (value m0) (value m1)))
						    (/ 1.0 energy))))))
	(exp (* -1.0 2-pi-eta))))))

(defun s-factor->cross-section (projectile target s-factor energy)
  "Calculate the reaction cross section based on the astrophysical s-factor.
Energy must be MeV in the center-of-mass frame."
  (* (/ 1.0 energy)
     (gamow-factor projectile target energy)
     s-factor))

(defun cross-section->s-factor (projectile target cross-section energy)
  "Calculate the astrophysical s-factor from the cross section.
Energy must be MeV in the center-of-mass frame."
  (* cross-section energy (/ 1.0 (gamow-factor projectile target energy))))

(deftype gamma-ray-multipolarity ()
  '(member :E1 :M1 :E2 :M2 :E3 :M3))

(declaim (ftype (function (gamma-ray-multipolarity number number) number) weisskopf-estimate))
(defun weisskopf-estimate (gamma-ray-multipolarity mass-number e-gamma)
  "These are from Endt 1993. Might be a bit inaccurate. E-GAMMA is in keV."
  (let ((e-gamma (/ e-gamma 1000d0)))
    (ecase gamma-ray-multipolarity
      (:E1 (* 6.8d-2 (expt mass-number 2/3) (expt e-gamma 3)))
      (:E2 (* 4.9d-8 (expt mass-number 4/3) (expt e-gamma 5)))
      (:E3 (* 2.3d-14 (expt mass-number 2) (expt e-gamma 7)))
      (:M1 (* 2.1d-2 (expt e-gamma 3)))
      (:M2 (* 1.5d-8 (expt mass-number 2/3) (expt e-gamma 5)))
      (:M3 (* 6.8d-15 (expt mass-number 4/3) (expt e-gamma 7))))))
