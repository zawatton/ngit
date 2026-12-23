;;; ngit-codec-checksum-source.el --- raw checksum kernels -*- lexical-binding: t; -*-

(defconst ngit-codec-checksum--program
  '((defun ngitSha1Blocks (state schedule input length state-length schedule-length)
      (if (or (< length 0) (/= (logand length 63) 0)
              (< state-length 20) (< schedule-length 320))
          -2
        (let ((pos 0) (i 0) (word 0) (a 0) (b 0) (c 0) (d 0) (e 0)
              (f 0) (k 0) (next 0))
          (while (< pos length)
            (setq i 0)
            (while (< i 64)
              (setq word (ptr-read-u32 input (+ pos i)))
              (ptr-write-u32 schedule i
                             (logior (logior (shl (logand word 255) 24)
                                             (shl (logand word 65280) 8))
                                     (logior (logand (shr word 8) 65280)
                                             (shr word 24))))
              (setq i (+ i 4)))
            (while (< i 320)
              (setq word
                    (logxor (logxor (ptr-read-u32 schedule (- i 12))
                                    (ptr-read-u32 schedule (- i 32)))
                            (logxor (ptr-read-u32 schedule (- i 56))
                                    (ptr-read-u32 schedule (- i 64)))))
              (ptr-write-u32 schedule i
                             (logior (logand (shl word 1) #xffffffff)
                                     (shr word 31)))
              (setq i (+ i 4)))
            (setq a (ptr-read-u32 state 0) b (ptr-read-u32 state 4)
                  c (ptr-read-u32 state 8) d (ptr-read-u32 state 12)
                  e (ptr-read-u32 state 16) i 0)
            (while (< i 320)
              (if (< i 80)
                  (setq f (logxor d (logand b (logxor c d))) k #x5a827999)
		(if (< i 160)
                    (setq f (logxor (logxor b c) d) k #x6ed9eba1)
                  (if (< i 240)
                      (setq f (logior (logand b c) (logand d (logior b c)))
                            k #x8f1bbcdc)
                    (setq f (logxor (logxor b c) d) k #xca62c1d6))))
              (setq next
                    (logand #xffffffff
                            (+ (+ (logior (shl a 5) (shr a 27)) f)
                               (+ (+ e k) (ptr-read-u32 schedule i))))
                    e d d c
                    c (logior (logand (shl b 30) #xffffffff) (shr b 2))
                    b a a next
                    i (+ i 4)))
            (ptr-write-u32 state 0 (logand #xffffffff (+ a (ptr-read-u32 state 0))))
            (ptr-write-u32 state 4 (logand #xffffffff (+ b (ptr-read-u32 state 4))))
            (ptr-write-u32 state 8 (logand #xffffffff (+ c (ptr-read-u32 state 8))))
            (ptr-write-u32 state 12 (logand #xffffffff (+ d (ptr-read-u32 state 12))))
            (ptr-write-u32 state 16 (logand #xffffffff (+ e (ptr-read-u32 state 16))))
            (setq pos (+ pos 64)))
          0)))
    (defun ngitCrc32 (input length initial table table-length)
      (if (or (< length 0) (< table-length 4096))
          -2
        (let ((crc (logxor initial #xffffffff)) (pos 0) (word 0))
          ;; Four byte positions use independent tables.
          (while (<= (+ pos 4) length)
            (setq word (logxor crc (ptr-read-u32 input pos))
                  crc (logxor
                       (logxor
			(ptr-read-u32 table (+ 3072 (* 4 (logand word 255))))
			(ptr-read-u32 table (+ 2048 (* 4 (logand (shr word 8) 255)))))
                       (logxor
			(ptr-read-u32 table (+ 1024 (* 4 (logand (shr word 16) 255))))
			(ptr-read-u32 table (* 4 (shr word 24)))))
                  pos (+ pos 4)))
          (while (< pos length)
            (setq crc
                  (logxor (shr crc 8)
                          (ptr-read-u32 table
					(* 4 (logand (logxor crc (ptr-read-u8 input pos)) 255))))
                  pos (+ pos 1)))
          (logxor crc #xffffffff))))
    (defun ngitAdler32 (input length initial)
      (let ((a (logand initial 65535)) (b (shr initial 16))
            (pos 0) (end 0))
        (while (< pos length)
          (setq end (+ pos 4096))
          (when (> end length) (setq end length))
          (while (< pos end)
            (setq a (+ a (ptr-read-u8 input pos)) b (+ b a) pos (+ pos 1)))
          ;; Fold at 65536, which is 15 modulo 65521.
          (setq a (+ (logand a 65535) (* 15 (shr a 16)))
                b (+ (logand b 65535) (* 15 (shr b 16)))
                b (+ (logand b 65535) (* 15 (shr b 16))))
          (when (>= a 65521) (setq a (- a 65521)))
          (when (>= b 65521) (setq b (- b 65521))))
        (logior (shl b 16) a)))))

(provide 'ngit-codec-checksum-source)
;;; ngit-codec-checksum-source.el ends here
