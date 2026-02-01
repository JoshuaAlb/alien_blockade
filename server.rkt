;; The first three lines of this file were inserted by DrRacket. They record metadata
;; about the language level of this file in a form that our tools can easily process.
#reader(lib "htdp-intermediate-lambda-reader.ss" "lang")((modname server) (read-case-sensitive #t) (teachpacks ()) (htdp-settings #(#t constructor repeating-decimal #f #t none #f () #f)))
(require 2htdp/universe)

;; Constants
(define MAX-CHARS-HORIZONTAL 20)
(define MAX-CHARS-VERTICAL 15)
(define MIN-IMG-X 0)
(define MAX-IMG-X (sub1 MAX-CHARS-HORIZONTAL))
(define MIN-IMG-Y 0)
(define MAX-IMG-Y (sub1 MAX-CHARS-VERTICAL))
(define MY-NAME "Marco")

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
(define INIT-ROCKET2 (make-posn 10 MAX-IMG-Y))
(define INIT-ALIEN2 (make-posn 3 MAX-IMG-Y))
(define DIR2 'left)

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

#|
 TEMPLATE FOR FUNCTIONS ON A WORLD
 world ... --> ...
 Purpose:
 (define (f-on-world w ...)
   (if (eq? a-world 'uninitialized)
       ...
       (... (f-on-lor (world-allies w))... (f-on-loa (world-aliens w))
        ... (world-dir w)... ))))

  ;; Sample instances of world
  (define WORLD1  'uninitialized)
  (define WORLD2  (make-world ... ... ... ...))

  ;; Sample expressions for f-on-world
  (define WORLD1-VAL ... WORLD1 ...)
  (define WORLD2-VAL ... WORLD2 ...) ...

  ;; Tests using sample computations for f-on-world
  (check-expect (f-on-world WORLD1 ...) WORLD1-VAL)
  (check-expect (f-on-world WORLD2 ...) WORLD2-VAL) ...

  ;; Tests using sample values for f-on-world
  (check-expect (f-on-world ... ...) ... ) ...     |#

(define INIT-WORLD  (make-world INIT-ALLIES  INIT-LOA  INIT-DIR))
(define INIT-WORLD2 (make-world INIT-ALLIES2 (list INIT-ALIEN2) DIR2))
(define WORLD3 (make-world (list (make-ally (make-posn 8 6) "iworld1")
                                 (make-ally (make-posn 8 8) "iworld2"))
                           (list (make-posn 3 3))
                           'right))
(define WORLD4 (make-world (list (make-ally (make-posn 4 3) "iworld3")
                                 (make-ally (make-posn 8 5) "iworld2"))
                           (list (make-posn 8 2))
                           'right))
(define UNINIT-WORLD 'uninitialized)

;; A universe is a structure: (make-univ (listof iworld) world)
(define-struct univ (iws game))

;; Template for a function on a universe
#| ;; Sample instances of univ
   (define UNIV1 (make-univ ... ...))

   universe ... --> ...
   Purpose:
   (define (f-on-univ a-univ ...)
     (...(univ-iws a-univ)...(univ-world a-univ)...))

   ;; Sample expressions for f-on-univ
   (define UNIV1-VAL ...) ...

   ;; Tests using sample computations for f-on-univ
   (check-expect (f-on-univ UNIV1 ...) UNIV1-VAL) ...

   ;; Tests using sample values for f-on-univ
   (check-expect (f-on-univ ... ...) ...) ...
|#

;; Sample instances of universe
(define INIT-UNIV  (make-univ '() UNINIT-WORLD))
(define OTHR-UNIV  (make-univ (list iworld1 iworld2) WORLD3))
(define OTHR-UNIV2 (make-univ (list iworld3 iworld2) WORLD4))

;; Marshaling and Unmarshaling

;; ally --> mr
;; Purpose: Marshal the given ally

(define (marshal-ally an-ally)
  (list (posn-x (ally-pos an-ally)) (posn-y (ally-pos an-ally)) (ally-name an-ally)))

;; Sample expressions for marshal-ally 
(define M-ALLY1 (list (posn-x (ally-pos INIT-ALLY)) (posn-y (ally-pos INIT-ALLY)) (ally-name INIT-ALLY)))
(define M-ALLY2 (list (posn-x (ally-pos INIT-ALLY2)) (posn-y (ally-pos INIT-ALLY2)) (ally-name INIT-ALLY2)))

;; Tests using sample computations for marshal-ally 
(check-expect (marshal-ally  INIT-ALLY)  M-ALLY1)
(check-expect (marshal-ally  INIT-ALLY2) M-ALLY2)

;; Tests using sample values for marshal-ally 
(check-expect (marshal-ally  (make-ally (make-posn 12 3) "Cordula"))
              (list 12 3 "Cordula"))


;; alien --> ma
;; Purpose: Marshal the given alien
(define (marshal-alien an-alien)
  (list (posn-x an-alien) (posn-y an-alien)))

;; Sample expressions for marshal-alien
(define MINIT-ALIEN2 (list (posn-x INIT-ALIEN2) (posn-y INIT-ALIEN2)))


;; Tests using sample computations for marshal-alien 
(check-expect (marshal-alien INIT-ALIEN2) MINIT-ALIEN2)

;; Tests using sample values for unmarshal-alien 
(check-expect (marshal-alien (make-posn 5 5)) (list 5 5))


;; world --> mw
;; Purpose: Marshal the given world
;; ASSUMPTION: The given world is a structure
(define (marshal-world a-world)
  (list (map marshal-ally  (world-allies a-world))
        (map marshal-alien (world-aliens a-world))
        (world-dir a-world)))

;; Sample expressions for marshal-world
(define MWORLD3 (list (map marshal-ally  (world-allies WORLD3))
                      (map marshal-alien (world-aliens WORLD3))
                      (world-dir WORLD3)))

(define MWORLD4 (list (map marshal-ally  (world-allies WORLD4))
                      (map marshal-alien (world-aliens WORLD4))
                      (world-dir WORLD4)))

;; Tests using sample computations for marshal-world
(check-expect (marshal-world WORLD3) MWORLD3)
(check-expect (marshal-world WORLD4) MWORLD4)

;; Tests using sample values for marshal-world
(check-expect (marshal-world (make-world (list (make-ally (make-posn 5 6) "Luis")
                                               (make-ally (make-posn 8 9) "Cova"))
                                         (list (make-posn  2 17))
                                         "left"))
              (list (list (list 5 6 "Luis")
                          (list 8 9 "Cova"))
                    (list (list  2 17))
                    "left"))

#|
     A to-player message (tpm) is: (cons 'world mw)

 tpm ... --> ...
 Purpose:
 (define (f-on-tpm a-tpm ...)
    (...(f-on-mw (rest a-tpm) ...)...))

 Sample instances of tpm
 (define A-TPM (cons 'world ...))

 Sample expressions for f-on-tpm
 (define A-TPM-VAL (f-on-mw (rest A-TPM) ...))

 Tests using sample for computations for f-on-mw
 (check-expect  (f-on-tpm A-TPM ...) A-TPM-VAL) ...

 Tests using sample for vaues for f-on-mw
 (check-expect  (f-on-tpm ... ...) ...) ...
|#

;; TICK PROCESSING
     
;; univ --> bundle 
;; Purpose: Create a new universe after a clock tick
(define (process-tick a-univ)
  (local [;; dir --> (alien --> alien)
          ;; Purpose: Return a function to move an alien in the given direction
          (define (move-alien-maker a-dir)
            (lambda (an-alien)
              (local [;; image-y<max --> image-y
                      ;; Purpose: To move the given image-y<max down
                      (define (move-down-image-y an-img-y<max) (add1 an-img-y<max))
                    
                      ;; image-x>min \arrow image-x
                      ;; Purpose: Move the given image-x>min left
                      (define (move-left-image-x an-img-x>min) (sub1 an-img-x>min))
                    
                      ;; image-x<max \arrow image-x
                      ;; Purpose: Move the given image-x<max right
                      (define (move-right-image-x an-img-x<max) (add1 an-img-x<max))]
                (cond [(eq? a-dir 'right)
                       (make-posn (move-right-image-x (posn-x an-alien))
                                  (posn-y an-alien))]
                      [(eq? a-dir 'left)
                       (make-posn (move-left-image-x (posn-x an-alien))
                                  (posn-y an-alien))]
                      [else (make-posn (posn-x an-alien)
                                       (move-down-image-y (posn-y an-alien)))]))))
          
          ;; loa dir --> loa
          ;; Purpose: To move the given loa in the given dir
          (define (move-loa a-loa dir)
            (map (move-alien-maker dir) a-loa))

          
          ; lor --> lor
          ;Purpose: To move the given list of allies up
          
          (define (move-lor-up a-lor)
            (map (lambda (an-ally)
                   (cond [(= (posn-y (ally-pos an-ally)) MIN-IMG-Y) an-ally]
                         [else (make-ally (make-posn (posn-x (ally-pos an-ally))
                                                     (sub1 (posn-y (ally-pos an-ally))))
                                          (ally-name an-ally))]))
                 a-lor))
          

          ;; loa dir --> dir
          ;; Purpose: Return new aliens direction
          
          (define (new-dir-after-tick a-loa old-dir)
            (local [;; loa --> Boolean
                    ;; Purpose: To determine if any alien is at scene's right edge
                    (define (any-alien-at-right-edge? a-loa)
                      (ormap (lambda (an-alien) (= (posn-x an-alien) MAX-IMG-X)) a-loa))
                    
                    ;; loa --> Boolean
                    ;; Purpose: To determine if any alien is at scene's left edge
                    (define (any-alien-at-left-edge? a-loa)
                      (ormap (lambda (an-alien) (= (posn-x an-alien) MIN-IMG-X)) a-loa))]
              (cond 
                    [(eq? old-dir 'left)
                     (if (any-alien-at-left-edge? a-loa) 'right 'left)]
                    [else (if (any-alien-at-right-edge? a-loa) 'left 'right)])))

          ; ally alien --> Boolean
          ; Determine whether given ally and alien occupy same position
          (define (hit-alien? an-ally an-alien)
            (and
                 (= (posn-x (ally-pos an-ally)) (posn-x an-alien))
                 (= (posn-y (ally-pos an-ally)) (posn-y an-alien))))

          ; ally ally --> Boolean
          ; Determine whether given allies are two different players and occupy same position
          (define (hit-rocket? an-ally1 an-ally2)
            (and (not (eq? (ally-name an-ally1) (ally-name an-ally2)))
             (= (posn-x (ally-pos an-ally1)) (posn-x (ally-pos an-ally2)))
             (= (posn-y (ally-pos an-ally1)) (posn-y (ally-pos an-ally2)))))

          ; ally loa --> Boolean
          ; Determines whether hit-alien? is true for given ally and any alien in given list of aliens
          (define (rocket-collides? an-ally a-loa)
            (ormap (lambda (an-alien) (hit-alien? an-ally an-alien)) a-loa))

          
          ; ally loa --> ally
          ; Updtaes given ally if rocket-collides holds true for given ally and list of aliens
          (define (update-ally an-ally a-loa) 
            (if (rocket-collides?  an-ally a-loa)
                (make-ally (make-posn (posn-x (ally-pos an-ally)) MAX-IMG-Y) (ally-name an-ally))
                an-ally))

          
          ; lor loa --> lor
          ; Updates given lor basd on based on update-ally
          (define (process-rockets a-lor a-loa)
            (map (lambda (an-ally) (update-ally an-ally a-loa)) a-lor))


          ; ally lor --> boolean
          ; Determine if hit-rocket? is true for any ally in given list of allies
          (define (rocket-collides2? an-ally1 a-lor)
            (ormap (lambda (an-ally2) (hit-rocket? an-ally1 an-ally2)) a-lor))

          
          ; ally lor --> ally
          ;Update position of given ally is rocket-collides2? is true with given ally and lor
          (define (update-ally2 an-ally a-lor)
            (if (rocket-collides2?  an-ally a-lor)
                (make-ally (make-posn (random 18) MAX-IMG-Y) (ally-name an-ally))
                an-ally))

          
          ; lor --> lor
          ; Applies update-ally2 to given list of allies
          (define (process-rockets2 a-lor)
            (map (lambda (an-ally) (update-ally2 an-ally a-lor)) a-lor))
          

          
           

          ;; world --> world
          ;; Purpose: Create a new world after a clock tick
          ;; ASSUMPTION: The world is a structure
          
          (define (process-tick a-world)
            (make-world (process-rockets2 (process-rockets (move-lor-up
                                                            (world-allies a-world))
                                                           (world-aliens a-world)))
                        (move-loa (world-aliens a-world) (world-dir a-world))
                                           
                        (new-dir-after-tick (move-loa (world-aliens a-world)
                                                      (world-dir a-world))
                                            (world-dir a-world))))]
    (if (equal? a-univ INIT-UNIV)
        (make-bundle a-univ '() '())
        (local [(define new-game (process-tick (univ-game a-univ)))]
          (make-bundle
           (make-univ (univ-iws a-univ) new-game)
           (map (λ (iw) (make-mail iw (cons 'world (marshal-world new-game))))
                (univ-iws a-univ))
           '())))))








#| A to-server message (tsm) is (list 'move direction)

  ;; tsm ... --> ...
  ;; Purpose:
  (define (f-on-tsm a-tsm ...)
    (local [(define tag (first a-tsm))]
      (cond [(eq? tag 'move)  ...]
            [else
              (error (format "Unknown to-server message type ~s"
                       a-tsm))])))

  ;; Sample instances of tsm
  (define MV-TSM ...)
  (define SH-TSM ...) ...

  ;; Sample expressions for f-on-tsm
  (define MV-TSM-VAL ...)
  (define SH-TSM-VAL ...)

  ;; Tests using sample computations for f-on-tsm
  (check-expect (f-on-tsm MV-TSM ...) MV-TSM-VAL)
  (check-expect (f-on-tsm SH-TSM ...) SH-TSM-VAL) ...

  ;; Tests using sample values for f-on-tsm
  (check-expect (f-on-tsm ... ...) ...) ...
|#

;; Sample instances of tsm
(define MV-LEFT (list 'move "left"))
(define MV-RGHT (list 'move "right"))


;; univ iworld tsm --> bundle throws error
;; Purpose: Process the message to create new universe
;; ASSUMPTION: The given univ is not INIT-UNIV
(define (process-message a-univ an-iw a-tsm)
  (local [(define tag (first a-tsm))
          (define name (iworld-name an-iw))
          (define game (univ-game a-univ))
          ;; key --> bundle
          ;; Purpose: Process a key event to return next world
          (define (process-key a-key)
            (local [(define (make-rocket-mover cmp val f)
                      (λ (rckt)
                        (if (cmp rckt val) (f rckt) rckt)))
            
                    ;; rocket --> rocket
                    ;; Purpose: Move the given rocket left
                    (define move-rckt-left (make-rocket-mover > 0 sub1))

                    ;; rocket --> rocket
                    ;; Purpose: Move the given rocket right
                    (define move-rckt-right (make-rocket-mover <
                                                               (sub1 MAX-CHARS-HORIZONTAL)
                                                               add1))

                    ;; ***
                    ;; (rocket --> rocket) --> (string lor --> lor)
                    ;; Purpose: Make an ally-moving function
                    
                    (define (make-ally-mover move-rckt)
                      (λ (a-name a-lor)
                        (map (λ (an-ally)
                               (if (string=? a-name (ally-name an-ally))
                                   (make-ally (make-posn (move-rckt
                                                          (posn-x (ally-pos an-ally)))
                                                         (posn-y (ally-pos an-ally)))
                                              (ally-name an-ally))
                                   an-ally))
                             a-lor)))
          
                    ;; string lor --> lor
                    ;; Purpose: Move ally with given name right
                    (define move-ally-right (make-ally-mover move-rckt-right))

                    ;; string lor --> lor
                    ;; Purpose: Move ally with given name left
                    (define move-ally-left (make-ally-mover move-rckt-left))

                    ;; string lor --> ally
                    ;; Purpose: Extract ally with given name
                    ;; ASSUMPTIONS: All allies have a unique name
                    ;;              There is an ally with given name
                    (define (get-ally a-name a-lor)
                      (first (filter (λ (an-ally) (string=? a-name (ally-name an-ally))) a-lor)))

                    (define nw (make-world
                                (cond [(key=? a-key "right")
                                       (move-ally-right name (world-allies game))]
                                      [(key=? a-key "left")
                                       (move-ally-left name (world-allies game))]
                                      [else (world-allies game)])
                                (world-aliens game)
                                (world-dir game)))]
              (make-bundle (make-univ (univ-iws a-univ) nw)
                           (map (λ (iw)
                                  (make-mail iw (cons 'world (marshal-world nw))))
                                (univ-iws a-univ))
                           '())))]
    (if (or (eq? tag 'shoot) (eq? tag 'move))
        (process-key (if (eq? tag 'shoot)
                         " "
                         (second a-tsm)))
        (error (format "Unknown to-server message type ~s"
                       a-tsm)))))


(check-error (process-message OTHR-UNIV iworld2 (list 'move-left 'left))
             (format "Unknown to-server message type ~s"
                     (list 'move-left 'left)))
         

;; universe iworld --> bundle
;; Purpose: Add new world to the universe
(define (add-player a-univ an-iw)
  (if (member? (iworld-name an-iw) (map iworld-name (univ-iws a-univ)))
      (make-bundle a-univ '() (list an-iw))
      (local [(define new-iws (cons an-iw (univ-iws a-univ)))
              (define game (univ-game a-univ))
              (define new-game (if (equal? game UNINIT-WORLD)
                                   (make-world
                                    (list (make-ally (make-posn AN-IMG-X MAX-IMG-Y) (iworld-name an-iw)))
                                    (world-aliens INIT-WORLD)
                                    (world-dir    INIT-WORLD))
                                   (make-world
                                    (cons (make-ally (make-posn 15 MAX-IMG-Y) (iworld-name an-iw))
                                          (world-allies game))
                                    (world-aliens game)
                                    (world-dir game))))]
        (make-bundle
         (make-univ new-iws new-game)
         (map
          (λ (iw)
            (make-mail iw
                       (cons 'world (marshal-world new-game))))
          new-iws)
         '()))))

;; Sample expressions for add-player
(define RPT-ADD (make-bundle OTHR-UNIV '() (list iworld1)))
(define EMP-ADD (local [(define new-iws (cons iworld2 (univ-iws INIT-UNIV)))
                        (define game (univ-game INIT-UNIV))
                        (define new-game (if (equal? game UNINIT-WORLD)
                                             (make-world
                                              (list (make-ally INIT-ROCKET (iworld-name iworld2)))
                                              INIT-LOA
                                              INIT-DIR)
                                             (make-world
                                              (cons (make-ally INIT-ROCKET (iworld-name iworld2))
                                                    (world-allies game))
                                              (world-aliens game)
                                              (world-dir game))))]
                  (make-bundle
                   (make-univ new-iws new-game)
                   (map
                    (λ (iw)
                      (make-mail iw
                                 (cons 'world (marshal-world new-game))))
                    new-iws)
                   '())))

(define NEW-ADD (local [(define new-iws (cons iworld3 (univ-iws OTHR-UNIV)))
                        (define game (univ-game OTHR-UNIV))
                        (define new-game (if (equal? game UNINIT-WORLD)
                                             (make-world
                                              (list (make-ally INIT-ROCKET (iworld-name iworld3)))
                                              INIT-LOA
                                              INIT-DIR)
                                             (make-world
                                              (cons (make-ally INIT-ROCKET (iworld-name iworld3))
                                                    (world-allies game))
                                              (world-aliens game)
                                              (world-dir game))))]
                  (make-bundle
                   (make-univ new-iws new-game)
                   (map
                    (λ (iw)
                      (make-mail iw
                                 (cons 'world (marshal-world new-game))))
                    new-iws)
                   '())))

;; Tests using sample computations for add-player
(check-expect (add-player OTHR-UNIV iworld1) RPT-ADD)
(check-expect (add-player INIT-UNIV iworld2) EMP-ADD)



;; univ iworld --> bundle
;; Purpose: Remove given iw from universe and game
;; ASSUMPTION: Given univ is not INIT-UNIV
(define (rm-player a-univ an-iw)
  (local [(define iws  (univ-iws a-univ))
          (define game (univ-game a-univ))
          (define new-iws (filter (λ (iw)
                                    (not (string=? (iworld-name an-iw)
                                                   (iworld-name iw))))
                                  iws))
          (define new-game (make-world
                            (filter (λ (a) (not (string=? (iworld-name an-iw)
                                                          (ally-name a))))
                                    (world-allies game))
                            (world-aliens game)
                            (world-dir game)))]
    (make-bundle (make-univ new-iws new-game)
                 (map (λ (iw) (make-mail iw (cons 'world (marshal-world new-game))))
                      new-iws)
                 '())))

;; Sample expressions for rm-player
(define RM-IW1 (local [(define iws  (univ-iws OTHR-UNIV))
                       (define game (univ-game OTHR-UNIV))
                       (define new-iws (filter (λ (iw)
                                                 (not (string=? (iworld-name iworld1)
                                                                (iworld-name iw))))
                                               iws))
                       (define new-game (make-world
                                         (filter (λ (a) (not (string=? (iworld-name iworld1)
                                                                       (ally-name a))))
                                                 (world-allies game))
                                         (world-aliens game)
                                         (world-dir game)))]
                 (make-bundle (make-univ new-iws new-game)
                              (map (λ (iw) (make-mail iw (cons 'world (marshal-world new-game))))
                                   new-iws)
                              '())))

(define RM-IW2 (local [(define iws  (univ-iws OTHR-UNIV2))
                       (define game (univ-game OTHR-UNIV2))
                       (define new-iws (filter (λ (iw)
                                                 (not (string=? (iworld-name iworld2)
                                                                (iworld-name iw))))
                                               iws))
                       (define new-game (make-world
                                         (filter (λ (a) (not (string=? (iworld-name iworld2)
                                                                       (ally-name a))))
                                                 (world-allies game))
                                         (world-aliens game)
                                         (world-dir game)))]
                 (make-bundle (make-univ new-iws new-game)
                              (map (λ (iw) (make-mail iw (cons 'world (marshal-world new-game))))
                                   new-iws)
                              '())))

;; Tests using sample computations for rm-player
(check-expect (rm-player OTHR-UNIV  iworld1) RM-IW1)
(check-expect (rm-player OTHR-UNIV2 iworld2) RM-IW2)

;; Tests using sample computations for rm-player
(check-expect (rm-player (make-univ
                          (list iworld3)
                          (make-world (list (make-ally 8 "iworld3"))
                                      '()
                                      'down))
                         iworld3)
              (make-bundle
               (make-univ
                '()
                (make-world '()
                            '()
                            'down))
               '()
               '()))


;; Z --> univ
;; Purpose: To run the server
(define (run-server a-z)
  (local [(define TICK-RATE 1/4)]
    (universe
     INIT-UNIV
     (on-tick       process-tick TICK-RATE)
     (on-msg        process-message)
     (on-new        add-player)
     (on-disconnect rm-player))))
   
(run-server "a")
