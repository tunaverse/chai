(library (web address)
  (export addresses local-address?)
  (import (chezscheme) (only (net resolve) resolve address-family address-host))

  (define libc (load-shared-object #f))
  (define mac? (and (memq (machine-type) '(a6osx ta6osx arm64osx tarm64osx)) #t))
  (define %inet 2)
  (define %inet6 (if mac? 30 10))

  (define (addresses host port)
    "The addresses of HOST, a name or a numeric address without brackets: pairs of one as a text and its bytes."
    (map (lambda (sa)
           (let* ([v4? (= (address-family sa) %inet)] [bytes (make-bytevector (if v4? 4 16))])
             (bytevector-copy! sa (if v4? 4 8) bytes 0 (bytevector-length bytes))
             (cons (address-host sa) bytes)))
      (resolve 'addresses host port #f #f)))

  ;; The addresses and masks of this computer's interfaces. In struct ifaddrs the next one is at 0, the address at 24
  ;; and the mask at 32 on every 64-bit system; a sockaddr has its family in two bytes on Linux, and on macOS in one
  ;; after its own length, which also cuts a mask short.
  (define (interfaces)
    (define getifaddrs (foreign-procedure "getifaddrs" (uptr) int))
    (define freeifaddrs (foreign-procedure "freeifaddrs" (uptr) void))
    (define (family sa) (if mac? (foreign-ref 'unsigned-8 sa 1) (foreign-ref 'unsigned-16 sa 0)))
    (define (bytes sa offset size)
      (let ([made (make-bytevector size 0)] [end (if mac? (foreign-ref 'unsigned-8 sa 0) (+ offset size))])
        (do ([i 0 (+ i 1)]) ((or (= i size) (>= (+ offset i) end)) made)
          (bytevector-u8-set! made i (foreign-ref 'unsigned-8 sa (+ offset i))))))
    (let ([head (foreign-alloc 8)])
      (foreign-set! 'uptr head 0 0)
      (unless (= 0 (getifaddrs head))
        (foreign-free head)
        (errorf #f "the addresses of this computer are not to be had"))
      (let ([first (foreign-ref 'uptr head 0)])
        (let loop ([at first] [found '()])
          (if (= at 0)
              (begin (freeifaddrs first) (foreign-free head) found)
              (let* ([next (foreign-ref 'uptr at 0)] [sa (foreign-ref 'uptr at 24)] [mask (foreign-ref 'uptr at 32)]
                     [f (and (not (= sa 0)) (family sa))])
                (if (memv f (list %inet %inet6))
                    (let-values ([(offset size) (if (= f %inet) (values 4 4) (values 8 16))])
                      (loop next
                        (cons (cons (bytes sa offset size)
                                    (if (= mask 0) (make-bytevector size 255) (bytes mask offset size)))
                          found)))
                    (loop next found))))))))

  ;; A mask that leaves the first byte open, as some tunnels have, would make every address one of this network.
  (define (on-this-network? address)
    (define n (bytevector-length address))
    (exists (lambda (interface)
              (let ([own (car interface)] [mask (cdr interface)])
                (and (= (bytevector-length own) n)
                     (or (bytevector=? own address)
                         (and (= (bytevector-u8-ref mask 0) 255)
                              (let same? ([i 0])
                                (or (= i n)
                                    (and (= (fxand (bytevector-u8-ref address i) (bytevector-u8-ref mask i))
                                            (fxand (bytevector-u8-ref own i) (bytevector-u8-ref mask i)))
                                         (same? (+ i 1))))))))))
      (interfaces)))

  ;; The ranges that are not addresses of the public network.
  (define (reserved-4? a b c)
    (or (= a 0) (= a 10) (= a 127) (>= a 224)
        (and (= a 100) (<= 64 b 127))
        (and (= a 169) (= b 254))
        (and (= a 172) (<= 16 b 31))
        (and (= a 192) (= b 168))
        (and (= a 192) (= b 0) (or (= c 0) (= c 2)))
        (and (= a 192) (= b 88) (= c 99))
        (and (= a 198) (or (= b 18) (= b 19)))
        (and (= a 198) (= b 51) (= c 100))
        (and (= a 203) (= b 0) (= c 113))))

  (define (reserved? bytes)
    (define (at i) (bytevector-u8-ref bytes i))
    (define (zero-to? from to) (or (= from to) (and (= (at from) 0) (zero-to? (+ from 1) to))))
    (define (within-4? i) (reserved-4? (at i) (at (+ i 1)) (at (+ i 2))))
    (cond
      [(= (bytevector-length bytes) 4) (within-4? 0)]
      ;; An IPv4 address within an IPv6 one: mapped, translated (64:ff9b::/96) and 6to4.
      [(and (zero-to? 0 10) (= (at 10) 255) (= (at 11) 255)) (within-4? 12)]
      [(and (= (at 0) 0) (= (at 1) #x64) (= (at 2) #xff) (= (at 3) #x9b) (zero-to? 4 12)) (within-4? 12)]
      [(not (= (fxand (at 0) #xe0) #x20)) #t]
      [(and (= (at 0) #x20) (= (at 1) #x02)) (within-4? 2)]
      ;; Teredo, which hides an IPv4 address, and what is for documents.
      [(and (= (at 0) #x20) (= (at 1) #x01))
       (or (and (= (at 2) 0) (= (at 3) 0)) (and (= (at 2) #x0d) (= (at 3) #xb8)))]
      [else #f]))

  (define (local-address? bytes)
    "Whether the address BYTES, 4 or 16 of them, is one of this computer or its network, or of no public network."
    (or (reserved? bytes) (on-this-network? bytes))))
