;;;; Creates lisp-calendars.csv and lisp-holidays.csv from the original
;;;; Lisp code, CALENDRICA 4.0, by Reingold and Dershowitz, available at
;;;; https://github.com/EdReingold/calendar-code2
;;;;
;;;; To run, using SBCL, from the folder containing this file:
;;;;
;;;;   sbcl --control-stack-size 100 --script lisp-fixtures.lisp /path/to/calendar.l

(defpackage "CC4" (:use "COMMON-LISP"))
(declaim (sb-ext:muffle-conditions warning sb-ext:compiler-note))
(handler-bind ((warning #'muffle-warning)
               (sb-ext:defconstant-uneql
                 (lambda (c) (declare (ignore c)) (invoke-restart 'continue))))
  (load (car (last sb-ext:*posix-argv*))))
(in-package "CC4")

;;; Correct the sign error for 2051-2150 (item 14 of the published errata)
(defvar *ephemeris-correction* (fdefinition 'ephemeris-correction))
(defun ephemeris-correction (tee)
  (let ((year (gregorian-year-from-fixed (floor tee))))
    (if (<= 2051 year 2150)
        (* 1/86400
           (- (+ -20 (* 32 (expt (/ (- year 1820) 100) 2)))
              (* 0.5628L0 (- 2150 year))))
      (funcall *ephemeris-correction* tee))))

;;; Define the start of the sidereal zodiac from the autumn equinox of 285 CE
;;; (item 16 of the published errata)
(defparameter *sidereal-start*
  (precession (solar-longitude-after
               autumn (fixed-from-julian (julian-date (ce 285) september 1)))))
(defun sidereal-solar-longitude (tee)
  (mod (+ (solar-longitude tee) (- (precession tee)) *sidereal-start*) 360))

;;; Use universal time, and the same depression angle for sunrise and sunset,
;;; in the astronomical Hindu calendars (item 15 of the published errata)
(defun alt-hindu-sunrise (date)
  (universal-from-standard
   (* 1/24 1/60 (round (* (dawn date hindu-location (angle 0 47 0)) 24 60)))
   hindu-location))
(defun astro-hindu-sunset (date)
  (universal-from-standard
   (dusk date hindu-location (angle 0 47 0)) hindu-location))

(defun csv (stream name key values)
  (format stream "~(~a~),~d~{,~d~}~%" name key
          (mapcar (lambda (v) (cond ((eq v nil) 0) ((eq v t) 1) (t v)))
                  values)))

;;; Calendars ---------------------------------------------------------------

(defparameter *dates*
  (append
   ;; Sample dates from Appendix C of the book
   '(-214193 -61387 25469 49217 171307 210155 253427 369740 400085 434355
     452605 470160 473837 507850 524156 544676 567118 569477 601716 613424
     626596 645554 664224 671401 694799 704424 708842 709409 709580 727274
     728714 744313 764652)
   ;; Dates from year 1 to 2190
   (loop for d from 1 to 800000 by 8011 collect d)
   ;; Dates from 2023 to 2026
   (loop for d from 738521 to 739981 by 11 collect d)))

(defun mayan-round-from-fixed (date)
  (append (mayan-tzolkin-from-fixed date) (mayan-haab-from-fixed date)))

(defun aztec-round-from-fixed (date)
  (append (aztec-tonalpohualli-from-fixed date) (aztec-xihuitl-from-fixed date)))

(defparameter *calendars*
  '((gregorian gregorian-from-fixed fixed-from-gregorian)
    (julian julian-from-fixed fixed-from-julian)
    (roman roman-from-fixed fixed-from-roman)
    (iso iso-from-fixed fixed-from-iso)
    (icelandic icelandic-from-fixed fixed-from-icelandic)
    (egyptian egyptian-from-fixed fixed-from-egyptian)
    (armenian armenian-from-fixed fixed-from-armenian)
    (coptic coptic-from-fixed fixed-from-coptic)
    (ethiopic ethiopic-from-fixed fixed-from-ethiopic)
    (islamic islamic-from-fixed fixed-from-islamic)
    (oislamic observational-islamic-from-fixed
              fixed-from-observational-islamic)
    (alt_oislamic alt-observational-islamic-from-fixed
                  alt-fixed-from-observational-islamic)
    (saudi saudi-islamic-from-fixed fixed-from-saudi-islamic)
    (hebrew hebrew-from-fixed fixed-from-hebrew)
    (ohebrew observational-hebrew-from-fixed fixed-from-observational-hebrew)
    (alt_ohebrew alt-observational-hebrew-from-fixed
                 alt-fixed-from-observational-hebrew)
    (samaritan samaritan-from-fixed fixed-from-samaritan)
    (babylonian babylonian-from-fixed fixed-from-babylonian)
    (mayan mayan-long-count-from-fixed fixed-from-mayan-long-count)
    (mayan_haab mayan-haab-from-fixed)
    (mayan_tzolkin mayan-tzolkin-from-fixed)
    (mayan_round mayan-round-from-fixed)
    (aztec_xihuitl aztec-xihuitl-from-fixed)
    (aztec_tonalpohualli aztec-tonalpohualli-from-fixed)
    (aztec_round aztec-round-from-fixed)
    (akan akan-name-from-fixed)
    (balinese bali-pawukon-from-fixed)
    (old_hindu_solar old-hindu-solar-from-fixed fixed-from-old-hindu-solar)
    (old_hindu_lunar old-hindu-lunar-from-fixed fixed-from-old-hindu-lunar)
    (hindu_solar hindu-solar-from-fixed fixed-from-hindu-solar)
    (hindu_lunar hindu-lunar-from-fixed fixed-from-hindu-lunar)
    (astro_hindu_solar astro-hindu-solar-from-fixed fixed-from-astro-hindu-solar)
    (astro_hindu_lunar astro-hindu-lunar-from-fixed fixed-from-astro-hindu-lunar)
    (tibetan tibetan-from-fixed fixed-from-tibetan)
    (persian persian-from-fixed fixed-from-persian)
    (apersian arithmetic-persian-from-fixed fixed-from-arithmetic-persian)
    (bahai bahai-from-fixed fixed-from-bahai)
    (astro_bahai astro-bahai-from-fixed fixed-from-astro-bahai)
    (french french-from-fixed fixed-from-french)
    (afrench arithmetic-french-from-fixed fixed-from-arithmetic-french)
    (chinese chinese-from-fixed fixed-from-chinese)))

(defun write-calendar (stream name from-fixed to-fixed)
  (dolist (d *dates*)
    (let ((date (funcall from-fixed d)))
      ;; The Lisp code must agree with itself
      (when to-fixed (assert (= d (funcall to-fixed date))))
      (csv stream name d date))))

(with-open-file (s "lisp-calendars.csv" :direction :output
                   :if-exists :supersede)
  (dolist (c *calendars*)
    (write-calendar s (first c) (second c) (third c)))
  ;; These are the Chinese calendar with a different location
  (let ((original (fdefinition 'chinese-location)))
    (dolist (c '((japanese japanese-location) (korean korean-location)
                 (vietnamese vietnamese-location)))
      (setf (fdefinition 'chinese-location) (fdefinition (second c)))
      (write-calendar s (first c) 'chinese-from-fixed 'fixed-from-chinese))
    (setf (fdefinition 'chinese-location) original)))

;;; Holidays ----------------------------------------------------------------

(defun islamic (month day)
  (lambda (year) (islamic-in-gregorian month day year)))

(defun moons (next)
  (lambda (year)
    (let ((end (gregorian-new-year (1+ year))))
      (loop for tee = (funcall next (gregorian-new-year year))
                    then (funcall next (+ tee 1))
            while (< tee end) collect tee))))

(defparameter *holidays*
  `((advent advent) (christmas christmas)
    (orthodox_christmas eastern-orthodox-christmas) (epiphany epiphany)
    (easter easter) (orthodox_easter orthodox-easter)
    (astronomical_easter astronomical-easter) (pentecost pentecost)
    (coptic_christmas coptic-christmas)
    (yom_kippur yom-kippur) (passover passover) (purim purim)
    (ta_anit_esther ta-anit-esther) (tishah_be_av tishah-be-av)
    (hanukkah hanukkah)
    (rosh_hashanah ,(lambda (y) (hebrew-in-gregorian 7 1 y)))
    (sukkot ,(lambda (y) (hebrew-in-gregorian 7 15 y)))
    (shavuot ,(lambda (y) (hebrew-in-gregorian 3 6 y)))
    (yom_ha_zikkaron yom-ha-zikkaron) (sh_ela sh-ela)
    (birkath_ha_hama birkath-ha-hama)
    (mawlid mawlid) (islamic_new_year ,(islamic 1 1))
    (ramadan ,(islamic 9 1)) (eid_al_fitr ,(islamic 10 1))
    (eid_al_adha ,(islamic 12 10))
    (us_memorial_day memorial-day) (us_independence_day independence-day)
    (us_labor_day labor-day) (us_election_day election-day)
    (us_daylight_saving_start daylight-saving-start)
    (us_daylight_saving_end daylight-saving-end)
    (bahai_new_year bahai-new-year) (naw_ruz naw-ruz)
    (feast_of_ridvan feast-of-ridvan) (birth_of_the_bab birth-of-the-bab)
    (chinese_new_year chinese-new-year) (dragon_festival dragon-festival)
    (qing_ming qing-ming) (hindu_lunar_new_year hindu-lunar-new-year)
    (mesha_sankranti mesha-samkranti) (diwali diwali) (shiva shiva)
    (rama rama) (sacred_wednesdays sacred-wednesdays)
    (tibetan_new_year tibetan-new-year) (losar losar)
    (unlucky_fridays unlucky-fridays)))

;; These occur many times a year
(defparameter *frequent*
  `((kajeng_keliwon kajeng-keliwon) (tumpek tumpek)
    (new_moons ,(moons #'new-moon-at-or-after))
    (full_moons ,(moons (lambda (tee) (lunar-phase-at-or-after full tee))))))

(defun write-holidays (stream holidays years)
  (dolist (h holidays)
    (dolist (y years)
      (let ((dates (funcall (second h) y)))
        (dolist (d (if (listp dates) dates (list dates)))
          (csv stream (first h) y (list (floor d))))))))

(with-open-file (s "lisp-holidays.csv" :direction :output
                   :if-exists :supersede)
  (write-holidays s *holidays* (loop for y from 1990 to 2080 collect y))
  (write-holidays s *frequent* '(1997 2024 2025 2026 2060)))
