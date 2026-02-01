;; The first three lines of this file were inserted by DrRacket. They record metadata
;; about the language level of this file in a form that our tools can easily process.
#reader(lib "htdp-advanced-reader.ss" "lang")((modname player_1) (read-case-sensitive #t) (teachpacks ((lib "image.rkt" "teachpack" "2htdp") (lib "universe.rkt" "teachpack" "2htdp"))) (htdp-settings #(#t constructor repeating-decimal #t #t none #f ((lib "image.rkt" "teachpack" "2htdp") (lib "universe.rkt" "teachpack" "2htdp")) #f)))
(require 2htdp/image)
(require 2htdp/universe)

;; General Constants
(define MAX-CHARS-HORIZONTAL 20)
(define MAX-CHARS-VERTICAL 15)
(define IMAGE-WIDTH 30)
(define IMAGE-HEIGHT 30)
(define MIN-IMG-X 0)
(define MAX-IMG-X (sub1 MAX-CHARS-HORIZONTAL))
(define MIN-IMG-Y 0)
(define MAX-IMG-Y (sub1 MAX-CHARS-VERTICAL))
(define E-SCENE-W (* MAX-CHARS-HORIZONTAL IMAGE-WIDTH)) ;; def & testing draw-last-world
(define E-SCENE-H (* MAX-CHARS-VERTICAL IMAGE-HEIGHT)) ;; def & testing draw-last-world

(define MY-NAME "Marco") ;; ***
(define E-SCENE-COLOR   'teal) ;; ***
(define E-SCENE (empty-scene E-SCENE-W E-SCENE-H E-SCENE-COLOR)) ;; ***


;; Drawing Testing Constants

(define ALIEN-COLOR2 'orange)
(define WINDOW2-COLOR   'white)
(define FUSELAGE2-COLOR 'orange)
(define NACELLE2-COLOR  'brown)

(define ALIEN-IMG2 (overlay (text "X" 25 ALIEN-COLOR2) (circle (/ IMAGE-WIDTH 4) 'solid ALIEN-COLOR2)))





;; Contants for INIT-WORLD
(define AN-IMG-X (/ MAX-CHARS-HORIZONTAL 2))
(define INIT-ROCKET  (make-posn AN-IMG-X MAX-IMG-Y))
(define INIT-DIR  'right)
(define NUM-ALIENS 48)
(define NUM-ALIEN-LINES 6)
(define ALIENS-PER-LINE (/ NUM-ALIENS NUM-ALIEN-LINES)) ;6
(define STARTING-X-LINE 0)
(define INIT-LOA (list (make-posn 1 1) (make-posn 2 1) (make-posn 3 1) (make-posn 7 1) (make-posn 8 1) (make-posn 9 1) (make-posn 14 1) (make-posn 15 1) (make-posn 16 1)
                       (make-posn 3 4) (make-posn 4 4) (make-posn 5 4) (make-posn 9 4) (make-posn 10 4) (make-posn 11 4) (make-posn 15 4) (make-posn 16 4) (make-posn 17 4)
                       (make-posn 1 7) (make-posn 2 7) (make-posn 6 7) (make-posn 7 7) (make-posn 12 7) (make-posn 13 7) (make-posn 17 7) (make-posn 18 7)
                       (make-posn 3 10) (make-posn 7 10) (make-posn 11 10) (make-posn 15 10)))

;; Contants for INIT-WORLD2 
(define INIT-ROCKET2 (make-posn 15 MAX-IMG-Y))
(define INIT-ALIEN2 (make-posn 3 MAX-IMG-Y))
(define DIR2 'left)

;;; ***

;; An ally is a structure: (make-ally posn string)
;; with this player's position and name

(define-struct ally (pos name))

;; TEMPLATE FOR FUNCTIONS ON AN ALLY
;; ally ... --> ...
;; Purpose:
;; (define (f-on-ally an-ally ...)
;;   (... (world-allies an-ally) ... (world-aliens an-ally)
;;    ... (world-dir an-ally) ... )))
;;
;;  ;; Sample instances of ally
;;  (define ALLY1  (make-ally ... ...))
;;
;;  ;; Sample expressions for f-on-ally
;;  (define ALLY1-VAL ... ALLY1 ...) ...
;;
;;  ;; Tests using sample computations for f-on-ally
;;  (check-expect (f-on-ally ALLY1 ...) ALLY-VAL) ...
;;
;;  ;; Tests using sample values for f-on-ally
;;  (check-expect (f-on-ally ... ...) ... ) ...

;; Sample instances of ally
(define INIT-ALLY  (make-ally INIT-ROCKET  MY-NAME))
(define INIT-ALLY2 (make-ally INIT-ROCKET2 MY-NAME))

;; lor is a (listof ally)
;; Sample instances of lor
(define INIT-ALLIES  (list INIT-ALLY))
(define INIT-ALLIES2 (list INIT-ALLY2))

;; A world is either
;;  1. 'uninitialized
;;  2. a structure: (make-world lor loa dir)

(define-struct world (allies aliens dir))

;; TEMPLATE FOR FUNCTIONS ON A WORLD
;; world ... --> ...
;; Purpose:
;; (define (f-on-world w ...)
;;   (if (eq? a-world 'uninitialized)
;;       ...
;;       (... (world-allies w)... (world-aliens w)
;;        ... (world-dir w)... )))
;;
;;  ;; Sample instances of world
;;  (define WORLD1  'uninitialized)
;;  (define WORLD2  (make-world ... ... ... ...))
;;
;;  ;; Sample expressions for f-on-world
;;  (define WORLD1-VAL ... WORLD1 ...)
;;  (define WORLD2-VAL ... WORLD2 ...) ...
;;
;;  ;; Tests using sample computations for f-on-world
;;  (check-expect (f-on-world WORLD1 ...) WORLD1-VAL)
;;  (check-expect (f-on-world WORLD2 ...) WORLD2-VAL) ...
;;
;;  ;; Tests using sample values for f-on-world
;;  (check-expect (f-on-world ... ...) ... ) ...

(define INIT-WORLD  (make-world INIT-ALLIES  INIT-LOA  INIT-DIR))
(define INIT-WORLD2 (make-world INIT-ALLIES2 (list INIT-ALIEN2) DIR2))
(define WORLD3 (make-world (list (make-ally (make-posn 7 4) MY-NAME)) (list (make-posn 3 3)) 'right))
(define UNINIT-WORLD 'uninitialized) 

;; DRAWING FUNCTIONS

;; world --> scene
;; Purpose: To draw the world in E-SCENE
(define (draw-world a-world)
  (local [;; Color Constants
          (define ALIEN-COLOR 'black)
          (define ROCKET-COLOR 'DARKGREEN)
          (define ROCKET-COLOR2 'black)
          (define WINDOW-COLOR 'lightblue)
          (define BOOSTER-COLOR 'red)
          (define NACELLE-COLOR 'black)

          ;; Rocket Constants
          (define ROCKET-Y (sub1 MAX-CHARS-VERTICAL))

          ;; Image Functions          

          ;; color --> image
          ;; Purpose: Create an alien image of the given color
          (define (mk-alien-img a-color)
            (overlay (text "X" 25 a-color) (circle (/ IMAGE-WIDTH 4) 'solid a-color)))

          (define ALIEN-IMG (overlay/xy (rotate 225 (wedge 4 180 'solid 'red)) -11 -12 (overlay/xy (rotate 135 (wedge 4 180 'solid 'red)) -2.5 -12 (overlay/xy (text "X" 30 'lightpurple) 0 7.5 (circle 10 'solid 'lightpurple)))))


          ; Rocket image
          (define BODY (overlay/xy (rectangle 1.5 9 'solid ROCKET-COLOR) -3 -8
                                   (overlay/xy (rectangle 1.5 9 'solid ROCKET-COLOR) -13 -8
                                               (overlay/xy (rectangle 18 3 'solid ROCKET-COLOR) 2 -20
                                                           (overlay/xy (circle 2 'solid ROCKET-COLOR) -5 1
                                                                       (isosceles-triangle 20 40 'solid ROCKET-COLOR))))))
          (define WINDOW (circle 2 'solid WINDOW-COLOR))
          (define BOOSTERS (rotate 180 (beside (isosceles-triangle 8 70 'solid BOOSTER-COLOR) (isosceles-triangle 8 70 'solid BOOSTER-COLOR))))
          (define NACELLE (rectangle 18 3 'solid NACELLE-COLOR))
          (define ROCKET-IMG (overlay/xy BOOSTERS 0 -25(overlay/xy NACELLE 0 -22 (overlay/xy WINDOW -7 -9.5 BODY))))

          (define BODY2 (overlay/xy (rectangle 1.5 9 'solid ROCKET-COLOR2) -3 -8
                                   (overlay/xy (rectangle 1.5 9 'solid ROCKET-COLOR2) -13 -8
                                               (overlay/xy (rectangle 18 3 'solid ROCKET-COLOR2) 2 -20
                                                           (overlay/xy (circle 2 'solid ROCKET-COLOR2) -5 1
                                                                       (isosceles-triangle 20 40 'solid ROCKET-COLOR2))))))
          
          (define ROCKET-IMG2 (overlay/xy BOOSTERS 0 -25(overlay/xy NACELLE 0 -22 (overlay/xy WINDOW -7 -9.5 BODY2))))

          ;; image image-x image-y image --> image
          ;; Purpose: Place the first given image in the seocond given image at the given image coordinates
          (define (draw-ci char-img an-img-x an-img-y scn)
            (local [;; image-x --> pixel-x
                    ;; Purpose: To translate the given image-x to a pixel-x
                    (define (image-x->pix-x ix)
                      (+ (* ix IMAGE-WIDTH) (/ IMAGE-WIDTH 2)))
                    
                    ;; image-y --> pixel-y
                    ;; Purpose: To translate the given image-y to a pixel-y
                    (define (image-y->pix-y iy)
                      (+ (* iy IMAGE-HEIGHT) (/ IMAGE-HEIGHT 2)))
                    
                    ;; image image-x image-y image --> image
                    ;; Purpose: Place the first given image in the seocond given image at the given image coordinates
                    (define (draw-ci char-img an-img-x an-img-y scn)
                      (place-image char-img (image-x->pix-x an-img-x) (image-y->pix-y an-img-y) scn))]
              (draw-ci char-img an-img-x an-img-y scn)))

          (define (accum base-val ffirst comb a-lox)
            (if (empty? a-lox)
                base-val
                (comb (ffirst (first a-lox))
                      (accum base-val ffirst comb (rest a-lox)))))

          (define (id x) x)
          
          ;; (listof X) image --> image
          ;; Purpose: To draw the given list in the given scene
          (define (draw-lox draw-x a-lox scn) (accum scn id draw-x a-lox))

          ;; (X image --> image) --> ((listof X) image ! image)
          ;; Purpose: Return a function to draw a (listof X)
          (define (draw-lox-maker draw-x)
            (λ (a-lox scn) (draw-lox draw-x a-lox scn)))

          ;; loa scene --> scene
          ;; Purpose: To draw the given loa in the given scene
          (define draw-loa (draw-lox-maker (λ (an-alien scn)
                                             (draw-ci ALIEN-IMG
                                                      (posn-x an-alien)
                                                      (posn-y an-alien)
                                                      scn))))
          
          
          ;;***
          ;; image --> (rocket scene --> scene)
          ;; Purpose: Create a rocket drawing function
          (define (draw-ally-maker rocket-img)
            (local [ ;; rocket scene --> scene
                    ;; Purpose: To draw the rocket in the given scene
                    (define (draw-ally an-ally a-scene)
                      (draw-ci rocket-img (posn-x (ally-pos an-ally)) (posn-y (ally-pos an-ally)) a-scene))]
              draw-ally))
          ;; rocket scene --> scene
          ;; Purpose: To draw the rocket in the given scene
          (define draw-rocket (draw-ally-maker ROCKET-IMG))

          ;; rocket scene --> scene
          ;; Purpose: To draw the rocket in the given scene
          (define draw-ally (draw-ally-maker ROCKET-IMG2))
          

          ;; lor scene --> scene
          ;; Purpose: Draw the given allies in the given scene
          (define draw-allies
            (draw-lox-maker (λ (an-ally scn)
                              (if (string=? (ally-name an-ally) MY-NAME)
                                  (draw-rocket an-ally scn)
                                  (draw-ally   an-ally scn)))))
          

          ;; world --> scene
          ;; Purpose: To draw the world in E-SCENE
          ;; ASSUMPTION: The given world is a structure
          (define (draw-world a-worldrawd)
                      (draw-loa (world-aliens a-world)
                                (draw-allies (world-allies a-world) ;; ***
                                             E-SCENE)))]
    (if (eq? a-world UNINIT-WORLD)
        E-SCENE
        (draw-world a-world))))

;; Sample expressions for draw-world *** 
(define WORLD-SCN1  (if (eq? INIT-WORLD UNINIT-WORLD)
                        E-SCENE
                        (draw-world INIT-WORLD)))
(define WORLD-SCN2  (if (eq? UNINIT-WORLD UNINIT-WORLD)
                        E-SCENE
                        (draw-world UNINIT-WORLD)))                                         


;; Tests using sample computations for draw-world
(check-expect (draw-world INIT-WORLD)   WORLD-SCN1)
(check-expect (draw-world UNINIT-WORLD) WORLD-SCN2)



;; Key Processing Functions

;; world key --> world or package
;; Purpose: Process a key event to return next world
(define (process-key a-world a-key)
  (local [;; world key --> world
          ;; Purpose: Process a key event to return next world
          ;; ASSUMPTION: The given world is a structure
          (define (process-key a-world a-key)
            (cond [(or (key=? a-key "right") (key=? a-key "left"))
                   (make-package a-world (list 'move a-key))]
                  [(key=? a-key " ")
                   (make-package a-world (list 'shoot))]                         
                  [else a-world]))]
    (if (eq? a-world UNINIT-WORLD)
        a-world
        (process-key a-world a-key))))


;; Tests using sample values for process-key
(check-expect (process-key (make-world (list (make-ally (make-posn 10 5) MY-NAME))
                                       (list (make-posn 7 2))
                                       'right)
                           "right")
              (make-package (make-world (list (make-ally (make-posn 10 5) MY-NAME))
                                        (list (make-posn 7 2))
                                        'right) 
                            (list 'move "right")))

(check-expect (process-key (make-world (list (make-ally (make-posn 8 3) MY-NAME))
                                       (list (make-posn 7 2))
                                       'right)
                           "left")
              (make-package (make-world (list (make-ally (make-posn 8 3) MY-NAME))
                                        (list (make-posn 7 2))
                                        'right)
                            (list 'move "left")))

(check-expect (process-key (make-world (list (make-ally (make-posn 10 4) MY-NAME))
                                       (list (make-posn 7 2))
                                       'right)
                           "d")
              (make-world (list (make-ally (make-posn 10 4) MY-NAME))
                          (list (make-posn 7 2))
                          'right))



;; GAME OVER

     
;; world --> Boolean
;; Purpose: Detect if the game is over

(define (game-over? a-world)
  (and (not (eq? a-world UNINIT-WORLD))
       (andmap (λ (an-ally) (= (posn-y (ally-pos an-ally)) 0)) 
                  (world-allies a-world))))

    
;; Sample expressions for game-over? ***
(define GAME-OVER1 (and (not (eq? INIT-WORLD2 UNINIT-WORLD))
                        (or (ormap (λ (an-alien) (= (posn-y an-alien) MAX-IMG-Y)) 
                                   (world-aliens INIT-WORLD2))
                            (empty? (world-aliens INIT-WORLD2)))))
(define GAME-OVER2 (and (not (eq? WORLD3 UNINIT-WORLD))
                        (or (ormap (λ (an-alien) (= (posn-y an-alien) MAX-IMG-Y)) 
                                   (world-aliens WORLD3))
                            (empty? (world-aliens WORLD3)))))
(define GAME-NOT-OVER (and (not (eq? INIT-WORLD UNINIT-WORLD))
                           (or (ormap (λ (an-alien) (= (posn-y an-alien) MAX-IMG-Y)) 
                                      (world-aliens INIT-WORLD))
                               (empty? (world-aliens INIT-WORLD)))))
(define GAME-NOT-DONE (and (not (eq? UNINIT-WORLD UNINIT-WORLD))
                           (or (ormap (λ (an-alien) (= (posn-y an-alien) MAX-IMG-Y)) 
                                      (world-aliens UNINIT-WORLD))
                               (empty? (world-aliens UNINIT-WORLD)))))
    

;; Tests using sample values for game-over? ***
(check-expect (game-over? (make-world (list (make-ally (make-posn 8 6) MY-NAME)) (list (make-posn 0 3)) 'right))
              #false)
(check-expect (game-over? (make-world (list (make-ally (make-posn 8 0) MY-NAME)) (list (make-posn 0 MAX-IMG-Y)) 'right))
              #true)
(check-expect (game-over? (make-world (list (make-ally (make-posn 8 6) MY-NAME)) (list (make-posn 0 5)) 'right))
              #false)

;; last scene

;; world --> scene throws error
;; Purpose: To draw the game's final scene

(define (draw-last-world a-world)
  (cond [(and (not (eq? a-world UNINIT-WORLD))
              (andmap (λ (an-ally) (= (posn-y (ally-pos an-ally)) 0)) 
                  (world-allies a-world)))
         (place-image (text "YOU ESCAPED THE BLOCKADE!" 36 'green)
                      (/ E-SCENE-W 2)
                      (/ E-SCENE-H 4)
                      (draw-world a-world))]
        [else (error (format "draw-last-world: Given world has ~s aliens and none have reached earth."
                             (length (world-aliens a-world))))]))

;; Sample Instance of (final) world ***
(define FWORLD1 (make-world (list (make-ally (make-posn 7 4) MY-NAME)) (list (make-posn  0 MAX-IMG-Y)) 'right))
(define FWORLD2 (make-world (list (make-ally (make-posn 7 4)  MY-NAME)) (list (make-posn 19 MAX-IMG-Y)) 'left))
(define FWORLD3 (make-world (list (make-ally (make-posn 7 4)  MY-NAME)) '() 'left))

;; Sample expressions for draw-last-world
(define FWORLD1-VAL (place-image
                     (text "EARTH WAS CONQUERED!" 36 'red)
                     (/ E-SCENE-W 2)
                     (/ E-SCENE-H 4)
                     (draw-world FWORLD1)))
(define FWORLD2-VAL (place-image
                     (text "EARTH WAS CONQUERED!" 36 'red)
                     (/ E-SCENE-W 2)
                     (/ E-SCENE-H 4)
                     (draw-world FWORLD2)))
(define FWORLD3-VAL (place-image
                     (text "EARTH WAS SAVED!" 36 'green)
                     (/ E-SCENE-W 2)
                     (/ E-SCENE-H 4)
                     (draw-world FWORLD3)))


;; A marshaled world (mw) is:
;;        (listof image-x string)
;;        (listof image-x image-y)
;;        direction




;; mw --> world 
;; Purpose: Unmarshal the world in the given tpm
(define (unmarshal-world a-mw)
  (make-world (map (λ (rn) (make-ally (make-posn (first rn) (second rn)) (third rn))) (first a-mw))
              (map (λ (xy) (make-posn (first xy) (second xy))) (second a-mw)) 
              (third a-mw)))

;; Sample instances of tpm
(define TPM1 (cons 'world
                   (list (list (list 10 5 "San Martin"))
                         (list (list 5  8))
                         'right
                         (list (list 12 4)))))

(define TPM2 (cons 'world
                   (list (list (list 0 8 "Juarez"))
                         (list (list 5 3))
                         'right
                         (list (list 7 7)))))

;; world tpm --> world
;; Purpose: Update the world with the given tpm
(define (process-message a-world a-tpm)
  (unmarshal-world (rest a-tpm)))

;; Sample expressions for process-message
(define PM-TPM1 (unmarshal-world (rest TPM1)))
(define PM-TPM2 (unmarshal-world (rest TPM2)))

;; Tests using sample computations for process-message
(check-expect (process-message INIT-WORLD  TPM1) PM-TPM1)
(check-expect (process-message INIT-WORLD2 TPM2) PM-TPM2)

;; Tests using sample values for process-message
(check-expect (process-message WORLD3
                               (list
                                'world
                                (list (list 9 7 "Bolivar"))
                                (list (list 7 2))
                                'left
                                '()))
              (make-world (list (make-ally (make-posn 9 7) "Bolivar"))
                          (list (make-posn 7 2))
                          'left))


  
; Z --> world
; Purpose: To run the game
(define (run a-z)
  (big-bang 
    UNINIT-WORLD
    [on-draw draw-world]
    [name MY-NAME]
    [on-key process-key]
    [stop-when game-over? draw-last-world]
    [register LOCALHOST]
    [on-receive process-message]
    ))

(run "a")
