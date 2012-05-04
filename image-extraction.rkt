#lang racket

(require 2htdp/image
         mrlib/cache-image-snip)


(define (process-file inpath outpath)
  (printf "converting ~s -> ~s\n" inpath outpath)
  (define ip
    (open-input-file inpath))
  
  (match-define (list glop xdim/str ydim/str)
    (regexp-match #px#"\n% Image geometry\n([[:digit:]]+) ([[:digit:]]+) 8\n[^\n]*\n[^\n]*\n[^\n]*\nimage\n" ip))
  
  (define xdim (string->number (bytes->string/utf-8 xdim/str)))
  (define ydim (string->number (bytes->string/utf-8 ydim/str)))
  
  (define data (apply bytes-append
                      (sequence->list (in-bytes-lines ip))))
  
  (close-input-port ip)
  
  (unless (<= (* xdim ydim) (/ (bytes-length data) 2))
    (error "not enough data."))
  
  (define argb-vec
    (make-vector (* xdim ydim 4) 0))
  
  (for ([y (in-range ydim)])
    (define local-data (subbytes data (* 2 xdim y) (* 2 xdim (add1 y))))
    (for ([x (in-range xdim)])
      (define v (string->number 
                 (bytes->string/utf-8
                  (subbytes local-data (* x 2) (* (add1 x) 2))) 16))
      (define idx (* 4 (+ (* xdim y) x)))
      (vector-set! argb-vec idx 0)
      (vector-set! argb-vec (+ 1 idx) v)
      (vector-set! argb-vec (+ 2 idx) v)
      (vector-set! argb-vec (+ 3 idx) v)))
  
  
  (save-image (argb->bitmap (make-argb argb-vec xdim ydim))
              outpath))

(for/list ([f (in-directory "/Users/clements/csc-history-pre")]
      #:when (regexp-match #rx#".*\\.ps" f)
      #:when (not (or (regexp-match #rx"/baker1.ps$" f)
                      (regexp-match #rx"/csl-staaff.ps$" f)
                      (regexp-match #rx"/curtis1.ps$" f)
                      (regexp-match #rx"/erica-grad.ps$" f)
                      (regexp-match #rx"/grimes-luthra.ps$" f))))
  
  (define-values (path final dc) (split-path f))
  (with-handlers ([exn:fail? (lambda (exn)
                               (eprintf "failed on file: ~s\n" f))])
    (define out-final (regexp-replace #px".ps" (path->string final) ".png" ))
    (process-file (build-path path final)
                  (build-path "/Users/clements/csc-history-images/" 
                              out-final))
    (delete-file f)))





