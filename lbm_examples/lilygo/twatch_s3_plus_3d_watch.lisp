; A wristwatch in 3D for the LilyGO T-Watch S3 Plus, whose hands show the time of
; the RTC. It tilts and turns slowly while two lights move around it. Drag on the
; screen to turn it, and it swings back when it is let go. The rotation, the
; lighting and the sorting are done in LispBM, and every frame is drawn from the
; start into an rgb565 image, which is the format of the display.
;
; The math uses integers where 1024 is 1.0, as they are faster than floats and
; need no garbage collection. Enable Compile to Bytecode on Upload in VESC Tool
; for it to run smoothly.
;
; Side button (through the PMU):
;   Short press: next dial color
;   Long press: power off
; The watch also powers off by itself after on-time seconds without a touch or
; a press. A short press boots it again.
;
; Needs the firmware built for the T-Watch S3 Plus, which provides pmu-read,
; pmu-write and twatch-power-off. The UTC offset is read from EEPROM slot 0,
; where twatch_s3_plus_clock.lisp stores it. When the RTC is not set the watch
; starts at 10:09:30.

; Shared I2C bus: PMU 0x34, RTC 0x51. The pins must be given, otherwise port 0
; moves away from the PMU.
(i2c-start 'rate-400k 10 11)

; ST7789 240x240, rotated 180 degrees for how the panel is mounted. The panel
; shows 240 of the controller's 320 rows, which after the flip are rows 80..319.
(disp-load-st7789 13 18 12 -1 38 40)
(disp-reset)
(ext-disp-orientation 2)
(def disp-y 80)
(gpio-write 45 1) ; Backlight on

; Touch is optional, the watch works without it
(def touch-ok (eq (car (trap (touch-load-ft6x36 39 40 -1 16 240 240))) 'exit-ok))

(def size 240)
(def middle 120)
(def scene (img-buffer 'rgb565 size size))
(def scene-back (img-buffer 'rgb565 size size))

(def camera-dist 4.2)
(def zoom 400)

; The watch faces the camera along -z, and y points down as on the screen, so
; 12 o'clock is at -y.
(def case-r 1.0)    ; Outer radius of the case
(def dial-r 0.86)   ; Radius of the dial and inner radius of the bezel
(def bezel-z -0.15) ; Height of the bezel at its inner edge
(def back-z 0.18)   ; Case back
(def seg-num 32)    ; Segments around the case

; Positions and directions are x y z as i16, where 1024 is 1.0
(def corner-max 256)
(def face-max 192)
(def corner-num 0)
(def face-num 0)
(def points (bufcreate (* corner-max 6))) ; Corners
(def screen (bufcreate (* corner-max 8))) ; x y on the screen as i16 and the distance as i32
(def quads (bufcreate (* face-max 8)))    ; Where the 4 corners of a face are in screen as u16
(def normals (bufcreate (* face-max 6)))  ; Direction of a face
(def paints (bufcreate (* face-max 4)))   ; Red, green, blue and shine of a face as u8
(def biases (bufcreate (* face-max 2)))   ; Added to the distance for sorting, see bias
(def colors (bufcreate (* face-max 4)))   ; Color of a face with the light on it

; First corner, end corner, first face and end face of each part as u16. The
; parts are the case, the hour hand, the minute hand and the second hand.
(def part-num 4)
(def parts (bufcreate (* part-num 8)))

(def matrix (bufcreate 18)) ; Rotation of the part, as i16
(def light (bufcreate 24))  ; Directions of the two lights and their reflections, seen from the part

; Red, green, blue and shine (how much the light reflects) from 0 to 255
(def steel '(200 204 214 255))
(def dark-steel '(110 114 124 180))
(def white '(236 236 240 120))
(def orange '(255 96 32 140))
(def leather '(66 42 30 20))
(def dial-paints '(
    (18 42 100 150)
    (16 16 20 200)
    (20 74 52 150)
    (150 140 120 120)
))
(def dial-ind 0)
(def dial-first 0) ; The faces of the dial, for changing its color
(def dial-end 0)

; Two lights that move around, red, green and blue from 0 to 255
(def light-1 '(255 200 150))
(def light-2 '(110 150 255))
(def ambient 230) ; In 1024 of the paint
(def light-dirs nil)

; Faces are drawn in groups, and sorted by distance in a group. A higher rank is
; drawn first. The strap is behind everything, the dial and the marks are below
; the case and the hands, and the case back covers all when it is seen. Lift moves
; a face forward a little, so that the hands are in the right order where they
; overlap.
(defun bias (rank lift) (+ (* rank 8192) 256 (- (* lift 16))))
(def rank-strap (bias 4 0))
(def rank-dial (bias 3 0))
(def rank-marks (bias 2 0))
(def rank-case (bias 1 0))
(def rank-back (bias 0 0))

(defun put-vec (buf ind values)
    (loopforeach v values {
        (bufset-i16 buf ind (to-i (* v 1024.0)))
        (setq ind (+ ind 2))
    })
)

; a * ka + b * kb for vectors
(defun vec-mix (a ka b kb) {
    (var (ax ay az) a)
    (var (bx by bz) b)
    (list (+ (* ax ka) (* bx kb)) (+ (* ay ka) (* by kb)) (+ (* az ka) (* bz kb)))
})

(defun cross (a b) {
    (var (ax ay az) a)
    (var (bx by bz) b)
    (list (- (* ay bz) (* az by)) (- (* az bx) (* ax bz)) (- (* ax by) (* ay bx)))
})

(defun dot (a b) {
    (var (ax ay az) a)
    (var (bx by bz) b)
    (+ (* ax bx) (* ay by) (* az bz))
})

(defun normalize (v) {
    (var k (/ 1.0 (sqrt (dot v v))))
    (vec-mix v k v 0.0)
})

(defun add-corner (x y z) {
    (var p (* corner-num 6))
    (bufset-i16 points p (to-i (* x 1024.0)))
    (bufset-i16 points (+ p 2) (to-i (* y 1024.0)))
    (bufset-i16 points (+ p 4) (to-i (* z 1024.0)))
    (setq corner-num (+ corner-num 1))
    (- corner-num 1)
})

(defun corner (i)
    (map (fn (k) (/ (bufget-i16 points (+ (* i 6) k)) 1024.0)) '(0 2 4)))

(defun set-paint (f paint)
    (looprange k 0 4 (bufset-u8 paints (+ (* f 4) k) (ix paint k))))

; A face with the corners a b c d, which go around its edge. Out is about where
; the face points, and the corners are turned around if needed so that the face
; is seen from that side.
(defun add-face (a b c d out paint order) {
    (var n (cross (vec-mix (corner c) 1.0 (corner a) -1.0) (vec-mix (corner d) 1.0 (corner b) -1.0)))
    (if (< (dot n out) 0.0) {
        (var tmp b)
        (setq b d)
        (setq d tmp)
    })
    (setq n (normalize n))
    (if (< (dot n out) 0.0) (setq n (vec-mix n -1.0 n 0.0)))
    (var f face-num)
    (bufset-u16 quads (* f 8) (* a 8))
    (bufset-u16 quads (+ (* f 8) 2) (* b 8))
    (bufset-u16 quads (+ (* f 8) 4) (* c 8))
    (bufset-u16 quads (+ (* f 8) 6) (* d 8))
    (put-vec normals (* f 6) n)
    (set-paint f paint)
    (bufset-u16 biases (* f 2) order)
    (setq face-num (+ face-num 1))
})

(defun begin-part (part) {
    (bufset-u16 parts (* part 8) corner-num)
    (bufset-u16 parts (+ (* part 8) 4) face-num)
})

(defun end-part (part) {
    (bufset-u16 parts (+ (* part 8) 2) corner-num)
    (bufset-u16 parts (+ (* part 8) 6) face-num)
})

; seg-num corners in a circle, starting at 12 o'clock. Returns the first one.
(defun ring (r z) {
    (var start corner-num)
    (looprange k 0 seg-num {
        (var a (* k (/ 6.283185 seg-num)))
        (add-corner (* r (sin a)) (- (* r (cos a))) z)
    })
    start
})

; The dial is a little higher in the middle, so that its segments catch the
; light one after the other as the watch turns
(defun dial-z (r) (* -0.025 (- 1.0 (/ r dial-r))))

(defun build-case () {
    (var outer-back (ring case-r back-z))
    (var outer-top (ring case-r (+ bezel-z 0.05)))
    (var inner-top (ring dial-r bezel-z))
    (var inner-low (ring dial-r 0.0))
    (var dial-mid (add-corner 0.0 0.0 (dial-z 0.0)))
    (var back-mid (add-corner 0.0 0.0 back-z))

    (looprange k 0 seg-num {
        (var k2 (mod (+ k 1) seg-num))
        (var a (* (+ k 0.5) (/ 6.283185 seg-num)))
        (var out (list (sin a) (- (cos a)) 0.0))
        (add-face (+ outer-back k) (+ outer-back k2) (+ outer-top k2) (+ outer-top k) out steel rank-case)
        (add-face (+ outer-top k) (+ outer-top k2) (+ inner-top k2) (+ inner-top k) '(0.0 0.0 -1.0) steel rank-case)
        (add-face (+ inner-top k) (+ inner-top k2) (+ inner-low k2) (+ inner-low k) (vec-mix out -1.0 out 0.0) steel rank-case)
    })

    (setq dial-first face-num)
    (looprange j 0 (/ seg-num 2) {
        (var k (* j 2))
        (var k2 (mod (+ k 2) seg-num))
        (add-face dial-mid (+ inner-low k) (+ inner-low k 1) (+ inner-low k2) '(0.0 0.0 -1.0) (ix dial-paints dial-ind) rank-dial)
    })
    (setq dial-end face-num)

    (looprange j 0 (/ seg-num 2) {
        (var k (* j 2))
        (var k2 (mod (+ k 2) seg-num))
        (add-face back-mid (+ outer-back k) (+ outer-back k 1) (+ outer-back k2) '(0.0 0.0 1.0) dark-steel rank-back)
    })
})

; The marks for the hours, longer and wider at 12, 3, 6 and 9
(defun build-marks ()
    (looprange h 0 12 {
        (var a (* h (/ 6.283185 12)))
        (var big (= (mod h 3) 0))
        (var w (if big 0.055 0.03))
        (var r0 (if big 0.58 0.66))
        (var r1 0.79)
        (var ux (sin a))
        (var uy (- (cos a)))
        (var c (add-corner (- (* r0 ux) (* w uy)) (+ (* r0 uy) (* w ux)) (- (dial-z r0) 0.004)))
        (add-corner (- (* r1 ux) (* w uy)) (+ (* r1 uy) (* w ux)) (- (dial-z r1) 0.004))
        (add-corner (+ (* r1 ux) (* w uy)) (- (* r1 uy) (* w ux)) (- (dial-z r1) 0.004))
        (add-corner (+ (* r0 ux) (* w uy)) (- (* r0 uy) (* w ux)) (- (dial-z r0) 0.004))
        (add-face c (+ c 1) (+ c 2) (+ c 3) '(0.0 0.0 -1.0) white rank-marks)
    })
)

; How far the strap is from the middle and how far back it goes, at the ends of
; its segments
(def strap-path '((0.72 0.02) (1.12 0.05) (1.50 0.16) (1.86 0.38)))
(def strap-w 0.40)
(def strap-t 0.07)

; side is 1.0 for the strap at 6 o'clock and -1.0 for the one at 12
(defun build-strap (side) {
    (var c corner-num)
    (loopforeach p strap-path {
        (var y (* side (ix p 0)))
        (var z (ix p 1))
        (add-corner (- strap-w) y z)
        (add-corner strap-w y z)
        (add-corner strap-w y (+ z strap-t))
        (add-corner (- strap-w) y (+ z strap-t))
    })
    (looprange s 0 (- (length strap-path) 1) {
        (var a (+ c (* s 4)))
        (var b (+ a 4))
        (add-face a (+ a 1) (+ b 1) b '(0.0 0.0 -1.0) leather rank-strap)
        (add-face (+ a 3) (+ a 2) (+ b 2) (+ b 3) '(0.0 0.0 1.0) leather rank-strap)
        (add-face (+ a 1) (+ a 2) (+ b 2) (+ b 1) '(1.0 0.0 0.0) leather rank-strap)
        (add-face a (+ a 3) (+ b 3) b '(-1.0 0.0 0.0) leather rank-strap)
    })
})

; A hand pointing to 12, from tail behind the middle to len in front of it. The
; top has a ridge along the middle, so that its two sides shine at different times.
(defun build-hand (len tail w front back ridge paint order) {
    (var tip (* w 0.45))
    (var c corner-num)
    (add-corner (- w) tail front)            ; c     Top, left at the tail
    (add-corner 0.0 tail (- front ridge))    ; c + 1 Top, ridge at the tail
    (add-corner w tail front)                ; c + 2 Top, right at the tail
    (add-corner tip (- len) front)           ; c + 3 Top, right at the tip
    (add-corner 0.0 (- len) (- front ridge)) ; c + 4 Top, ridge at the tip
    (add-corner (- tip) (- len) front)       ; c + 5 Top, left at the tip
    (add-corner (- w) tail back)             ; c + 6 Bottom
    (add-corner w tail back)                 ; c + 7
    (add-corner tip (- len) back)            ; c + 8
    (add-corner (- tip) (- len) back)        ; c + 9
    (add-face c (+ c 1) (+ c 4) (+ c 5) '(-0.3 0.0 -1.0) paint order)
    (add-face (+ c 1) (+ c 2) (+ c 3) (+ c 4) '(0.3 0.0 -1.0) paint order)
    (add-face (+ c 2) (+ c 3) (+ c 8) (+ c 7) '(1.0 0.0 0.0) paint order)
    (add-face c (+ c 5) (+ c 9) (+ c 6) '(-1.0 0.0 0.0) paint order)
    (add-face (+ c 3) (+ c 5) (+ c 9) (+ c 8) '(0.0 -1.0 0.0) paint order)
    (add-face c (+ c 2) (+ c 7) (+ c 6) '(0.0 1.0 0.0) paint order)
})

; The cap over the middle, an octagon
(defun build-cap (r z paint order) {
    (var mid (add-corner 0.0 0.0 z))
    (var c corner-num)
    (looprange k 0 8 {
        (var a (* k (/ 6.283185 8)))
        (add-corner (* r (sin a)) (- (* r (cos a))) z)
    })
    (looprange j 0 4
        (add-face mid (+ c (* j 2)) (+ c (* j 2) 1) (+ c (mod (+ (* j 2) 2) 8)) '(0.0 0.0 -1.0) paint order))
})

(defun build-watch () {
    (begin-part 0)
    (build-case)
    (build-marks)
    (build-strap 1.0)
    (build-strap -1.0)
    (end-part 0)

    (begin-part 1)
    (build-hand 0.46 0.10 0.055 -0.045 -0.02 0.012 steel (bias 1 2))
    (end-part 1)

    (begin-part 2)
    (build-hand 0.72 0.12 0.040 -0.070 -0.05 0.010 steel (bias 1 4))
    (end-part 2)

    (begin-part 3)
    (build-hand 0.78 0.20 0.012 -0.085 -0.075 0.0 orange (bias 1 6))
    (build-cap 0.045 -0.095 orange (bias 1 8))
    (end-part 3)
})

(defun next-dial () {
    (setq dial-ind (mod (+ dial-ind 1) (length dial-paints)))
    (looprange f dial-first dial-end (set-paint f (ix dial-paints dial-ind)))
})

; A soft glow behind the watch
(defun draw-back ()
    (looprange i 0 18 {
        (var k (/ i 17.0))
        (img-circle scene-back middle middle (to-i (- 172 (* i 9)))
            (color-mix 0x03040A 0x22264A (* k k)) '(filled))
    })
)

; Move the lights to where they are at time. They point from the watch to the lights.
(defun move-lights (time)
    (setq light-dirs (list
        (normalize (list (* 0.8 (cos (* time 0.31))) (- -0.5 (* 0.3 (sin (* time 0.23)))) -0.7))
        (normalize (list (* 0.9 (sin (+ (* time 0.47) 2.0))) 0.55 -0.45))))
)

; Set the matrix and the lights for a part. The watch is turned by yaw and tilted by
; pitch, and the part is turned by angle around the middle of the watch. The lights
; are rotated the other way instead of all faces.
(defun set-part (yaw pitch angle) {
    (var cy (cos yaw))
    (var sy (sin yaw))
    (var cp (cos pitch))
    (var sp (sin pitch))
    (var ca (cos angle))
    (var sa (sin angle))
    ; The columns of the rotation of the watch, and then of the part on it
    (var w0 (list cy (* sp sy) (- (* cp sy))))
    (var w1 (list 0.0 cp sp))
    (var w2 (list sy (- (* sp cy)) (* cp cy)))
    (var m0 (vec-mix w0 ca w1 sa))
    (var m1 (vec-mix w0 (- sa) w1 ca))
    (var m (list m0 m1 w2))
    (looprange i 0 3
        (looprange j 0 3
            (bufset-i16 matrix (* (+ (* i 3) j) 2) (to-i (* 1024.0 (ix (ix m j) i))))))

    ; Toward the camera, seen from the part
    (var view (list (- (ix m0 2)) (- (ix m1 2)) (- (ix w2 2))))
    (looprange k 0 2 {
        (var dir (ix light-dirs k))
        (var seen (list (dot m0 dir) (dot m1 dir) (dot w2 dir)))
        (put-vec light (* k 6) seen)
        (put-vec light (+ 12 (* k 6)) (normalize (vec-mix seen 1.0 view 1.0)))
    })
})

; Rotate the corners of a part and put them on the screen
(defun transform (part) {
    (var m00 (bufget-i16 matrix 0))
    (var m01 (bufget-i16 matrix 2))
    (var m02 (bufget-i16 matrix 4))
    (var m10 (bufget-i16 matrix 6))
    (var m11 (bufget-i16 matrix 8))
    (var m12 (bufget-i16 matrix 10))
    (var m20 (bufget-i16 matrix 12))
    (var m21 (bufget-i16 matrix 14))
    (var m22 (bufget-i16 matrix 16))
    (var camera (to-i (* 1024 camera-dist)))

    (looprange i (bufget-u16 parts (* part 8)) (bufget-u16 parts (+ (* part 8) 2)) {
        (var p (* i 6))
        (var s (* i 8))
        (var x (bufget-i16 points p))
        (var y (bufget-i16 points (+ p 2)))
        (var z (bufget-i16 points (+ p 4)))
        (var dist (+ camera (/ (+ (* m20 x) (* m21 y) (* m22 z)) 1024)))
        (bufset-i16 screen s
            (+ middle (/ (* (/ (+ (* m00 x) (* m01 y) (* m02 z)) 1024) zoom) dist)))
        (bufset-i16 screen (+ s 2)
            (+ middle (/ (* (/ (+ (* m10 x) (* m11 y) (* m12 z)) 1024) zoom) dist)))
        (bufset-i32 screen (+ s 4) dist)
    })
})

; Calculate the colors of the faces of a part that are seen and add them to the list
; res, as numbers with the group and the distance for sorting and the face.
(defun shade (part res) {
    (var l1x (bufget-i16 light 0))
    (var l1y (bufget-i16 light 2))
    (var l1z (bufget-i16 light 4))
    (var l2x (bufget-i16 light 6))
    (var l2y (bufget-i16 light 8))
    (var l2z (bufget-i16 light 10))
    (var h1x (bufget-i16 light 12))
    (var h1y (bufget-i16 light 14))
    (var h1z (bufget-i16 light 16))
    (var h2x (bufget-i16 light 18))
    (var h2y (bufget-i16 light 20))
    (var h2z (bufget-i16 light 22))
    (var (r1 g1 b1) light-1)
    (var (r2 g2 b2) light-2)

    (looprange f (bufget-u16 parts (+ (* part 8) 4)) (bufget-u16 parts (+ (* part 8) 6)) {
        (var q (* f 8))
        (var a (bufget-u16 quads q))
        (var b (bufget-u16 quads (+ q 2)))
        (var c (bufget-u16 quads (+ q 4)))
        (var d (bufget-u16 quads (+ q 6)))

        ; From the two diagonals, as the corners go around in the other direction
        ; when a face points away
        (if (< (* (- (bufget-i16 screen c) (bufget-i16 screen a))
                  (- (bufget-i16 screen (+ d 2)) (bufget-i16 screen (+ b 2))))
               (* (- (bufget-i16 screen (+ c 2)) (bufget-i16 screen (+ a 2)))
                  (- (bufget-i16 screen d) (bufget-i16 screen b)))) {
            (var n (* f 6))
            (var nx (bufget-i16 normals n))
            (var ny (bufget-i16 normals (+ n 2)))
            (var nz (bufget-i16 normals (+ n 4)))

            (var d1 (/ (+ (* nx l1x) (* ny l1y) (* nz l1z)) 1024))
            (var d2 (/ (+ (* nx l2x) (* ny l2y) (* nz l2z)) 1024))
            (if (< d1 0) (setq d1 0))
            (if (< d2 0) (setq d2 0))

            ; The reflections, to the power of 16. Below 760 they are hardly visible.
            (var s1 (/ (+ (* nx h1x) (* ny h1y) (* nz h1z)) 1024))
            (var s2 (/ (+ (* nx h2x) (* ny h2y) (* nz h2z)) 1024))
            (if (< s1 760) (setq s1 0) {
                (setq s1 (/ (* s1 s1) 1024))
                (setq s1 (/ (* s1 s1) 1024))
                (setq s1 (/ (* s1 s1) 1024))
                (setq s1 (/ (* s1 s1) 1024))
            })
            (if (< s2 760) (setq s2 0) {
                (setq s2 (/ (* s2 s2) 1024))
                (setq s2 (/ (* s2 s2) 1024))
                (setq s2 (/ (* s2 s2) 1024))
                (setq s2 (/ (* s2 s2) 1024))
            })

            (var p (* f 4))
            (var shine (bufget-u8 paints (+ p 3)))
            (var red (+ (* (bufget-u8 paints p) (+ ambient (/ (+ (* d1 r1) (* d2 r2)) 256)))
                        (* shine (/ (+ (* s1 r1) (* s2 r2)) 256))))
            (var green (+ (* (bufget-u8 paints (+ p 1)) (+ ambient (/ (+ (* d1 g1) (* d2 g2)) 256)))
                          (* shine (/ (+ (* s1 g1) (* s2 g2)) 256))))
            (var blue (+ (* (bufget-u8 paints (+ p 2)) (+ ambient (/ (+ (* d1 b1) (* d2 b2)) 256)))
                         (* shine (/ (+ (* s1 b1) (* s2 b2)) 256))))

            ; 261120 is 255 * 1024
            (bufset-u32 colors p (+
                (* (if (> red 261120) 255 (/ red 1024)) 65536)
                (* (if (> green 261120) 255 (/ green 1024)) 256)
                (if (> blue 261120) 255 (/ blue 1024))))

            (var depth (/ (+ (bufget-i32 screen (+ a 4)) (bufget-i32 screen (+ b 4))
                             (bufget-i32 screen (+ c 4)) (bufget-i32 screen (+ d 4))) 4))
            (setq res (cons (+ (* (+ (bufget-u16 biases (* f 2)) depth) 512) f) res))
        })
    })
    res
})

; Draw faces as two triangles each
(defun draw-faces (faces)
    (loopforeach i faces {
        (var f (mod i 512))
        (var q (* f 8))
        (var a (bufget-u16 quads q))
        (var b (bufget-u16 quads (+ q 2)))
        (var c (bufget-u16 quads (+ q 4)))
        (var d (bufget-u16 quads (+ q 6)))
        (var ax (bufget-i16 screen a))
        (var ay (bufget-i16 screen (+ a 2)))
        (var cx (bufget-i16 screen c))
        (var cy (bufget-i16 screen (+ c 2)))
        (var color (bufget-u32 colors (* f 4)))
        (img-triangle scene ax ay (bufget-i16 screen b) (bufget-i16 screen (+ b 2)) cx cy color '(filled))
        (img-triangle scene ax ay cx cy (bufget-i16 screen d) (bufget-i16 screen (+ d 2)) color '(filled))
    })
)

; ---------- Time from the RTC ----------

(def tz (eeprom-read-i 0)) ; UTC offset in minutes
(setq tz (if tz (to-i tz) 0))
(def rtc-buf (bufcreate 7))

(defun from-bcd (b) (+ (* (shr b 4) 10) (bitwise-and b 0x0f)))

; Local seconds since midnight, or nil when the RTC has not been set
(defun rtc-seconds ()
    (if (and (= (i2c-tx-rx 0x51 '(2) rtc-buf) 0)
            (= (bitwise-and (bufget-u8 rtc-buf 0) 0x80) 0))
        (mod (+ (* (from-bcd (bitwise-and (bufget-u8 rtc-buf 2) 0x3f)) 3600)
                (* (from-bcd (bitwise-and (bufget-u8 rtc-buf 1) 0x7f)) 60)
                (from-bcd (bitwise-and (bufget-u8 rtc-buf 0) 0x7f))
                (* tz 60) 86400)
            86400)
        nil))

(def clock-base (or (rtc-seconds) 36570))
(def clock-read (systime))

; Angle of a hand that goes around once in period seconds
(defun hand-angle (period) {
    (var t0 (+ clock-base (secs-since clock-read)))
    (* 6.283185 (/ (- t0 (* period (to-i (/ t0 period)))) period))
})

; ---------- Buttons and touch ----------

; AXP2101 IRQ status 1 (0x49): bit 3 = short press, bit 2 = long press.
; Write 1 to clear.
(def pmu-irq-status1 0x49)
(def pkey-short 0x08)
(def pkey-long 0x04)

; Returns 'short, 'long or nil
(defun button () {
    (var s (bitwise-and (pmu-read pmu-irq-status1) (bitwise-or pkey-short pkey-long)))
    (if (> s 0) (pmu-write pmu-irq-status1 s))
    (cond
        ((> (bitwise-and s pkey-long) 0) 'long)
        ((> (bitwise-and s pkey-short) 0) 'short)
        (t nil))
})

; How far the watch has been turned by touch, and how fast it turns
(def user-yaw 0.0)
(def user-pitch 0.0)
(def speed-yaw 0.0)
(def speed-pitch 0.0)
(def last-touch nil)

(def on-time 30.0) ; Seconds without a touch or a press before automatic power off
(def last-activity (systime))

(defun wrap-angle (a) (cond ((> a 3.14159) (- a 6.283185)) ((< a -3.14159) (+ a 6.283185)) (t a)))

; While a finger is down the watch follows it. When it is let go the watch keeps
; turning for a while and swings back.
(defun handle-touch () {
    (var tp (if touch-ok (touch-read) nil))
    ; touch-read gives unsigned numbers, which would wrap around when subtracted
    (if tp (setq tp (list (to-i (ix tp 0)) (to-i (ix tp 1)))))
    (if tp {
        (if last-touch {
            (setq speed-yaw (* -0.012 (- (ix tp 0) (ix last-touch 0))))
            (setq speed-pitch (* 0.012 (- (ix tp 1) (ix last-touch 1))))
        } {
            (setq speed-yaw 0.0)
            (setq speed-pitch 0.0)
        })
        (setq last-touch tp)
        (setq last-activity (systime))
    } {
        (setq last-touch nil)
        (setq speed-yaw (* speed-yaw 0.94))
        (setq speed-pitch (* speed-pitch 0.94))
        (setq user-yaw (* user-yaw 0.96))
        (setq user-pitch (* user-pitch 0.96))
    })
    (setq user-yaw (wrap-angle (+ user-yaw speed-yaw)))
    (setq user-pitch (wrap-angle (+ user-pitch speed-pitch)))
})

(defun power-off () {
    (gpio-write 45 0)
    ; Fails with USB connected, as the PMU stays on. Keep running then.
    (trap (twatch-power-off))
    (gpio-write 45 1)
    (setq last-activity (systime))
})

; ---------- Main ----------

(build-watch)
(draw-back)

(loopwhile-thd ("Buttons" 150) t {
    (var b (button))
    (if b (setq last-activity (systime)))
    (cond
        ((eq b 'short) (next-dial))
        ((eq b 'long) (power-off))
        ((> (secs-since last-activity) on-time) (power-off))
        (t nil))
    (sleep 0.05)
})

(loopwhile-thd ("Watch" 250) t {
    (var time (secs-since 0))
    (handle-touch)
    (move-lights time)

    (var yaw (+ user-yaw (* 0.5 (sin (* time 0.5)))))
    (var pitch (+ user-pitch 0.3 (* 0.18 (sin (* time 0.37)))))
    (var angles (list 0.0 (hand-angle 43200.0) (hand-angle 3600.0) (hand-angle 60.0)))

    (var faces nil)
    (looprange part 0 part-num {
        (set-part yaw pitch (ix angles part))
        (transform part)
        (setq faces (shade part faces))
    })

    (bufcpy scene 5 scene-back 5 (* size size 2))
    (draw-faces (sort > faces))
    (disp-render scene 0 disp-y)

    ; Time for the buttons and the REPL
    (sleep 0.001)
})
