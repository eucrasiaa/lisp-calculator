; (let ((a 10))
;   ; a => 10
;   (decf a) ; a => 9
;   (decf a 10) ; a=>-1
;   (incf a) ; a => 0
;   (incf a 10) ; a => 10
;   a
;   )



(defun print_err_index(source index errmsg &optional (amtprint 20))
  (let (
    (start (max 0 (- index amtprint)))
    (end (min (length source) (+ index amtprint)))
  );let def end
  (let (
      (excerpt (subseq source start end))
      ( printind (- index start 1)) ; local offset for ^, and -1 because 0 indexed
          (pointer_line "")
      ); let def end
 
      (dotimes (i printind)
        (setq pointer_line (concatenate 'string pointer_line " ")))
      (setq pointer_line (concatenate 'string pointer_line "^"))
      (setq errmsg (format nil "~A at: ~A" errmsg index))
      ; now all set, format
      (format nil "Error: ~A~%~A~%~A~%" 
                errmsg 
                excerpt 
                pointer_line)
    );let context end
  );let context end
)
(print_err_index "1234567890abcdefghi" 9 "woah. too many 9s")

(defun tokenize (str)
  (let ((len (length str))
        (tokens (list))
        (i 0)
        (paren_tally 0)
        )
    (print str) ; input
    ;(print len) ; length of input
    ;(print tokens) ; working tokens decypered
    ;(print i) ; index ctr
    (labels (
             (peek ()
                   (if (< i len) (char str i) nil)
                   ; if (condition, i < len), then (char str i, get char at pos i), else we are over so Nil
                   )
             (consume ()
                      (prog1 (peek) (incf i))
                      ; prog is a weird. but it evaluates peek (function) and returns input
                      ; then increases i but doesnt care to capture the result.
                      ; basically the way u chain
                      )
             )
      (loop while (< i len) do
            (let ((c (peek)))
              ; (print (consume))
              ;; like a match. default is `t`
              (cond
                ((char= c #\Space) (consume)) ; if c == char(\space), just eat and continue. drop spaces
                ; if `c` in the list of `+` or `-`. returns (+,-)
                ((member c '(#\+ #\-)) (push (intern (string (consume))) tokens)
                                       ; push into the tokens list the intern (result of consume as string)
                                       ; interns to speed up later parsing!
                                       ; (push (intern (string (consume))) tokens)
                                       ; for numbers. looks at firt to see a number. then keeps peeking until no number (eg, multi-digit values)
                                       )
                ((member c '(#\( #\))) 
                      (cond
                        ((char= c #\()
                          (prog1 (push (intern (string (consume))) tokens) (incf paren_tally))
                        )
                        ((char= c #\))
                          (prog1 (push (intern (string (consume))) tokens) 
                            (when (= (decf paren_tally) -1)
                              (error (print_err_index str i "Unexpected closing parenthesis"))
                            ))
                        )
                      );cond end
                    ); parencheck
                ((digit-char-p c) ; digit-char-p -> checks char, converts to number/nil!  see als: digit-char, which is number->char
                 (let(
                      (num-str   ;num-str = all written chars
                        ; with-output-to-string makes variable `s`, that catches all output stream.
                        ; use? write the output you wanna keep, `s` catches it all (eg, loop)
                        ; then handle s!
                        (with-output-to-string (s)
                          (loop while (and (peek) (digit-char-p (peek)))
                                do (
                                    write-char (consume) s
                                    )
                                ))
                        ))
                   ;; parse-integer conversts string to number-
                   ; pushes to tokens
                   (push (parse-integer num-str) tokens)
                   ))
                ; in the match, t acts as the _ from rust, or swtich default or whatver. its the fall thru basically
                (t (error "invalid input ~A" c))


                );cond end
              ); let end
            ) ; loop end
      (if (= paren_tally 0)
        (prog1
         (nreverse tokens)
         (print paren_tally)
        )
        (error "mismatched parenthesis!")
      )
      ) ;labels end
    ); let end
  ); end of funct
(tokenize "1()) +2-4+5")


(defun parse-tokens (tokens)
  (let ((result (pop tokens)))

    (if (not(numberp result)) (error "expression does not start with number, but ~A" result);if
      (loop while tokens do ; if hits here, first number parsed so we want an operator
            (let (
                  (oper (pop tokens)) ; operator ideally
                  (next_value (pop tokens)) ; number ideally
                  ) ; let defs end
              ; three conditions. oper exist, next_val exists, next_val is a number
              (if (and oper next_value (not(numberp result)))
                (error "malformed and invalid expression!!") ;if
                (case oper
                  (+ (setf result (+ result next_value)))
                  (- (setf result (- result next_value)))
                  (t (error "Unknown operator: ~A" oper))
                  ; case

                  ); case + else
                )


              ); let context end

            ); loop end
      ); else end
    result ; return the result!
    ); let end
  ); funct end
(parse-tokens (tokenize "1 +2-4+5"))
(defun run-calc (str)
  (parse-tokens (tokenize str))
  )
(run-calc "1 +3+5+6+5-122+124")
