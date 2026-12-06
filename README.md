<a id="x-28MLUTILS-3A-40MLUTILS-MANUAL-20MGL-PAX-3ASECTION-29"></a>

# cl-mlutils

## Table of Contents

- [1 Syntax][b3b3]
- [2 Reference][44b5]

###### \[in package MLUTILS\]
Personal list of utils to make Common Lisp feel a bit more like home

<a id="x-28MLUTILS-3A-40MLUTILS-SYNTAX-20MGL-PAX-3ASECTION-29"></a>

## 1 Syntax

MLUTILS defines a named readtable, [`:MLUTILS-SYNTAX`][821b], with a few reader
macros on top of the standard syntax.

<a id="x-28-3AMLUTILS-SYNTAX-20READTABLE-29"></a>

- [readtable] **:MLUTILS-SYNTAX**

    The standard readtable, extended with:
    
    - `[` and `]`, for partial application (see [`OPENING-BRAKET-READER`][409a])
    
    - `~`, for dot chains (see [`TILDE-READER`][a344])
    
    - `#;`, to discard the rest of the file (see [`SHARP-SEMICOLON-READER`][8b4f])
    
    Enable it with:
    
        (named-readtables:in-readtable :mlutils-syntax)


<a id="x-28MLUTILS-3AOPENING-BRAKET-READER-20FUNCTION-29"></a>

- [function] **OPENING-BRAKET-READER** *STREAM CHAR*

    Reader for the \[ macro character: reads forms up to the matching \], and
    emits a `LAMBDA`([`0`][e400] [`1`][5c01]) expression whose body is the list of those forms.
    
        [fn arg1 arg2 ...]  =>  (lambda (...) (fn arg1 arg2 ...))
    
    Inside the brackets, the arguments of the generated lambda are accessible
    via the following symbols:
    
    - `_`, `%`, or `%1`: the first argument
    
    - `%2`, `%3`, ..., `%n`: the second, third, ..., n-th argument
    
    - `%&`: the list of the arguments after the highest positional one
      referenced (all of them, if none of the above is referenced)
    
    All arguments are optional: missing ones default to `NIL`, and extra ones
    are collected into `%&`.
    
    \[ \] expressions can be nested; inside the inner one, the symbols above refer
    to the arguments of the inner lambda.
    
    Examples:
    
        (mapcar [* % 2] (list 1 2 3))
        ;; => (2 4 6)
        
        (reduce [+ %1 %2] (list 1 2 3))
        ;; => 6
        
        (funcall [list %3 %1] :a :b :c)
        ;; => (:C :A)
        
        (funcall [list* %1 %&] :a :b :c)
        ;; => (:A :B :C)
        
        (funcall [apply #'+ %&] 1 2 3)
        ;; => 6
        
        (funcall [mapcar [* % 10] %&] 1 2)
        ;; => (10 20)
    
    \[ is registered as a non-terminating macro character, so a \[ in the middle of
    a token is a plain constituent: `foo[` reads as the symbol `FOO[`.

<a id="x-28MLUTILS-3ATILDE-READER-20FUNCTION-29"></a>

- [function] **TILDE-READER** *STREAM CHAR*

    Reader for the ~ macro character: reads a dot chain, and emits nested
    function calls, each segment being applied to the result of the previous
    one.
    
        ~a.b.c  =>  (c (b a))
        ~a      =>  a
    
    A dot chain ends at the first whitespace or terminating macro character
    (parentheses, \], semicolon, double quote, quote, backquote, or comma).  Each segment is read with
    [`READ-FROM-STRING`][d813], so it can be any object whose printed representation
    contains none of those characters, nor a dot (e.g. `~foo.1` reads as
    `(1 FOO)`); in practice, segments are symbols.
    
    Examples:
    
        ~person.name               ;; => (NAME PERSON)
        (setf ~person.name "Bob")  ;; => (SETF (NAME PERSON) "Bob")
        ~config.db.host            ;; => (HOST (DB CONFIG))
        [~%.address.city]          ;; => (LAMBDA (...) ... (CITY (ADDRESS %)))
    
    ~ is processed as a dot chain only when followed by an alphanumeric
    character, or by one of the characters in `"_%*&"`; otherwise, the token is read
    with the standard syntax, so symbols such as [`~>`][fd16] and [`~>>`][91d4] keep on working.
    
    ~ is registered as a non-terminating macro character, so a ~ in the middle of
    a token is a plain constituent: `foo~bar` still reads as a single symbol.

<a id="x-28MLUTILS-3ASHARP-SEMICOLON-READER-20FUNCTION-29"></a>

- [function] **SHARP-SEMICOLON-READER** *STREAM SUB-CHAR NUMARG*

    Reader for the #; dispatch macro character: discards everything from #;
    up to the end of `stream`, like Perl's `__END__`.
    
    Use it to stop [`LOAD`][b5ec] or [`COMPILE-FILE`][0b69] from going past a certain point of a
    file, e.g. to keep scratch code or notes at the bottom of it.
    
    Note: this is *not* the Scheme / Racket datum comment, which skips the next
    form only; `(list #; 1 2)` signals an [`END-OF-FILE`][fe09] error.

<a id="x-28MLUTILS-3A-40MLUTILS-REFERENCE-20MGL-PAX-3ASECTION-29"></a>

## 2 Reference

<a id="x-28MLUTILS-3A-40-20MGL-PAX-3AMACRO-29"></a>

- [macro] **@** *X &REST PLACES*

<a id="x-28MLUTILS-3AAAND-20MGL-PAX-3AMACRO-29"></a>

- [macro] **AAND** *&REST FORMS*

    Like `AND`([`0`][425d] [`1`][dd55]), except binds the result of each form to IT (via [`LET`][4853]).

<a id="x-28MLUTILS-3AAIF-20MGL-PAX-3AMACRO-29"></a>

- [macro] **AIF** *TEST THEN &OPTIONAL ELSE*

    Like [`IF`][02ad], except binds the result of `test` to IT (via [`LET`][4853]) for the scope of `then` and `else` expressions.

<a id="x-28MLUTILS-3AALIST-20FUNCTION-29"></a>

- [function] **ALIST** *KEY VALUE &REST KEY-VALUES*

<a id="x-28MLUTILS-3AALIST-KEYS-20FUNCTION-29"></a>

- [function] **ALIST-KEYS** *ALIST*

    Return all the keys of `alist`.

<a id="x-28MLUTILS-3AALIST-VALUES-20FUNCTION-29"></a>

- [function] **ALIST-VALUES** *ALIST*

    Return all the values of `alist`.

<a id="x-28MLUTILS-3AAPPENDF-20MGL-PAX-3AMACRO-29"></a>

- [macro] **APPENDF** *PLACE &REST LISTS*

    Modify-macro for [`append`][d675]. Appends `lists` to the place designated by the first
    argument.

<a id="x-28MLUTILS-3AAPROG1-20MGL-PAX-3AMACRO-29"></a>

- [macro] **APROG1** *RESULT-FORM &BODY BODY*

    Like [`PROG1`][2053], except binds the result of the `result-form` (i.e., the returned
    form) to IT (via [`LET`][4853]) for the scope of `body`.
    
    Inspired by ActiveSupport: Object#returning
    https://weblog.jamisbuck.org/2006/10/27/mining-activesupport-object-returning.html

<a id="x-28MLUTILS-3AASSOC-VALUE-20FUNCTION-29"></a>

- [function] **ASSOC-VALUE** *ALIST KEY &KEY (TEST 'EQUAL)*

    `ASSOC-VALUE` is an alist accessor very much like [`ASSOC`][e5fc], but it can
    be used with [`SETF`][a138].

<a id="x-28MLUTILS-3AAWHEN-20MGL-PAX-3AMACRO-29"></a>

- [macro] **AWHEN** *TEST &BODY BODY*

    Like [`WHEN`][baaf], except binds the result of `test` to IT (via [`LET`][4853]) for the scope of `body`.

<a id="x-28MLUTILS-3ABND-2A-20MGL-PAX-3AMACRO-29"></a>

- [macro] **BND\*** *BINDINGS &BODY BODY*

    Like [`LET*`][49f5], but more powerful.
    
    Use a symbol as the name of the binding to expand to a standard [`LET`][4853]:
    
    (bnd\* (x
           (y (list 1 2 3)))
      (list x y)) ≡
    (let (x)
      (let ((y (list 1 2 3)))
        (list x y)))
    
    Use a list as the name of the binding to enable special type of expansions.
    
    If the [`CAR`][d5a2] of the list is the symbol `VALUES`([`0`][fc69] [`1`][eef3]), expand to [`MULTIPLE-VALUE-BIND`][625d]
    call:
    
    (bnd\* (((values f r) (floor 130 11)))
      (list f r)) ≡
    (multiple-value-bind (f r)
         (floor 130 11)
       (list f r))
    
    If the `CAR` of the list is the symbol [`WITH-SLOTS`][7de6], expand to a `WITH-SLOTS` call:
    
    (bnd\* (((with-slots x y) thing))
      (incf x) (incf y))
    ≡
    (with-slots (x y) thing
      (incf x) (incf y))
    
    Otherwise, if the name of the binding is a list but none of the above applies,
    `BND*` will expand to a [`DESTRUCTURING-BIND`][b105] call:
    
    (bnd\* (((a b) '(1 2)))
      (list a b))
    ≡
    (destructuring-bind (a b)
        '(1 2)
      (list a b))

<a id="x-28MLUTILS-3ABND1-20MGL-PAX-3AMACRO-29"></a>

- [macro] **BND1** *VAR VAL &BODY BODY*

    `BND1` is to [`BND*`][f029] like [`LET1`][8b63] is to [`LET*`][49f5].

<a id="x-28MLUTILS-3ACONTINUABLE-20MGL-PAX-3AMACRO-29"></a>

- [macro] **CONTINUABLE** *&BODY BODY*

    Wraps `body` in a [`RESTART-CASE`][a458] with a [`CONTINUE`][1867] restart. When invoked, the
    restart will simply return `NIL`, allowing the program to continue execution.
    
    Returns the value of the last form in body, or `NIL` if the [`CONTINUE`][1867] restart is
    invoked.
    
    By default, the message reported by the restart case will be "Continue.".
    This can be overridden by providing a :report form as the first element of the
    body.
    
    Examples:
    
    ;; Basic usage
      (continuable
        (format t "This might fail~%")
        (/ 1 0))
    
      ;; With custom report message
      (continuable
        (:report "Ignore division by zero and continue")
        (format t "This might fail~%")
        (/ 1 0))

<a id="x-28MLUTILS-3AD-B-20MGL-PAX-3AMACRO-29"></a>

- [macro] **D-B** *LAMBDA-LIST EXPRESSION &BODY BODY*

    Bind the variables in `LAMBDA-LIST` to the corresponding values in the
    tree structure resulting from the evaluation of `EXPRESSION`.

<a id="x-28MLUTILS-3ADBG-20FUNCTION-29"></a>

- [function] **DBG** *&REST ARGS*

    Print `args` to screen, separated by a space, and followed by a newline.
    Returns the first arg.

<a id="x-28MLUTILS-3ADBGL-20MGL-PAX-3AMACRO-29"></a>

- [macro] **DBGL** *&REST ARGS*

    Print `args`, labeled, separated by a newline, and followed by a final
    newline.  Returns the last arg. labeled and readably.

<a id="x-28MLUTILS-3ADOALIST-20MGL-PAX-3AMACRO-29"></a>

- [macro] **DOALIST** *(KEY VAL ALIST &OPTIONAL (RESULT NIL)) &BODY BODY*

    Iterates over the elements of `alist`.

<a id="x-28MLUTILS-3ADOESEQ-20MGL-PAX-3AMACRO-29"></a>

- [macro] **DOESEQ** *(COUNT VAR SEQ &OPTIONAL (RESULT NIL)) &BODY BODY*

    Executes `body` once for each element of `seq`, with `var` bound to the element,
    and `count` bound to increasing integer values starting from 0.  Then `result`
    is returned.
    
    Note: it's possible to change the count start value by passing in a `LIST`([`0`][79d8] [`1`][6d9f]),
    instad of a symbol, where the first element is the name of count variable, and
    the second is the count start value.
    
    Note: `DOESEQ` expands to a [`LOOP`][30e1] form, so `var` can either be a symbol, or a
    lambda-list.
    
    Examples:
    
        ;; Count starting from 0
        (doeseq (i x '(a b c d)) (prin1 i) (princ " ") (prin1 x) (princ " "))
        >> 0 A 1 B 2 C 3 D
        => NIL
        
        ;; Custom count start 
        (doeseq ((i 1) x '(a b c d)) (prin1 i) (princ " ") (prin1 x) (princ " "))
        >> 1 A 2 B 3 C 4 D
        => NIL


<a id="x-28MLUTILS-3ADOHASH-20MGL-PAX-3AMACRO-29"></a>

- [macro] **DOHASH** *(KEY VALUE TABLE &OPTIONAL (RESULT NIL)) &BODY BODY*

    Iterate over the hash table `table`, executing `body`, with `key` and
    `value` bound to the keys and values of the hash table
    respectively. Return `result` from the iteration form.

<a id="x-28MLUTILS-3ADOHASHK-20MGL-PAX-3AMACRO-29"></a>

- [macro] **DOHASHK** *(KEY TABLE &OPTIONAL (RESULT NIL)) &BODY BODY*

    Iterate over the hash table `table`, executing `body`, with
    `key` bound to the keys of the hash table.
    
    Return `result` from the iteration form.

<a id="x-28MLUTILS-3ADOHASHV-20MGL-PAX-3AMACRO-29"></a>

- [macro] **DOHASHV** *(VALUE TABLE &OPTIONAL (RESULT NIL)) &BODY BODY*

    Iterate over the hash table `table`, executing `body`, with 
    `value` bound to the values of the hash table.
    
    Return `result` from the iteration form.

<a id="x-28MLUTILS-3ADOLISTS-20MGL-PAX-3AMACRO-29"></a>

- [macro] **DOLISTS** *((VAR1 LIST1) (VAR2 LIST2) &REST VAR-LIST-SPECS) &BODY BODY*

    Like [`DOLIST`][1bfd], except it allows you to iterate over multiple lists in parallel.
    
    > (let ((list '(1 2 3 4)))
    >     (dolists ((x1 list)
    >               (x2 (cdr list)))
    >       (print (list x1 x2))))
    > ;; (1 2)
    > ;; (2 3)
    > ;; (3 4)
    > `NIL`


<a id="x-28MLUTILS-3ADORANGE-20MGL-PAX-3AMACRO-29"></a>

- [macro] **DORANGE** *(VAR FROM TO &OPTIONAL (STEP 1) (RESULT NIL)) &BODY BODY*

    Binds `var` to all the distinct values in the range \[`from`, `to`\[, with
    `step` step (note: `to` is excluded), and runs `body` inside that
    lexical environmnet.

<a id="x-28MLUTILS-3ADORANGEI-20MGL-PAX-3AMACRO-29"></a>

- [macro] **DORANGEI** *(VAR FROM TO &OPTIONAL (STEP 1) (RESULT NIL)) &BODY BODY*

    Like [`DORANGE`][6428], `to` is inclusive (the range is: \[`from`, `to`\]).

<a id="x-28MLUTILS-3ADOSEQ-20MGL-PAX-3AMACRO-29"></a>

- [macro] **DOSEQ** *(VAR SEQ &OPTIONAL (RESULT NIL)) &BODY BODY*

    Executes `body` once for each element of `seq`, with `var` bound to the element.
    Then `result` is returned.
    
    Note: `DOSEQ` expands to a [`LOOP`][30e1] form, so `var` can either be a symbol, or a
    lambda-list.
    
    Examples:
    
        ;; Iterate a LIST
        (doseq (x '(1 2 3 4)) (prin1 x) (princ " "))
        >> 1 2 3 4
        => NIL
        
        ;; Iterate a SEQUENCE
        (doseq (x #(1 2 3 4)) (prin1 x) (princ " "))
        >> 1 2 3 4
        => NIL
        
        ;; Return form
        (doseq (x '(1 2 3 4) 'ret-form) (prin1 x) (princ " "))
        >> 1 2 3 4
        => RET-FORM
        
        ;; Iteration with structural binding
        (doseq ((x _) '((1 a) (2 b) (3 c) (4 d)) 'ret-form) (prin1 x) (princ " "))
        >> 1 2 3 4
        => RET-FORM


<a id="x-28MLUTILS-3ADOSEQS-20MGL-PAX-3AMACRO-29"></a>

- [macro] **DOSEQS** *((VAR1 SEQ1) (VAR2 SEQ2) &REST VAR-SEQ-SPECS) &BODY BODY*

    Like [`DOSEQ`][d6a5], except `DOSEQS` can iterate over multiple sequences in parallel
    at the same time (it will stop looping as soon as one of the input sequences is
    exhausted).
    
    Unlike `DOSEQ`, `DOSEQS` does not have support for explicitly returning a value at
    the end of the iteration (e.g., via `result` form); this means `DOSEQS` will
    always return `NIL`.
    
    Also, unlike `DOSEQ`, `DOSEQS` does not expand into a [`LOOP`][30e1] form which means `var1`,
    `var2`, ..., all need to be symbols.

<a id="x-28MLUTILS-3ADOSUBLISTS-20MGL-PAX-3AMACRO-29"></a>

- [macro] **DOSUBLISTS** *(VAR LIST &OPTIONAL (RESULT NIL)) &BODY BODY*

    Like [`DOLIST`][1bfd], except:
    
    - `var` is bound to successive sublists of `list` (similar to [`MAPL`][1769], LOOP..ON)
    
    - `var` can be a lambda-list


<a id="x-28MLUTILS-3AECOND-20MGL-PAX-3AMACRO-29"></a>

- [macro] **ECOND** *&REST CLAUSES*

    Like [`COND`][5854], except `ECOND` will signal an `ERROR`([`0`][d162] [`1`][35ba]) if none of the `clauses` match.
    `ECOND` is to `COND` what [`ECASE`][c036] is to [`CASE`][b23d].
    
    Each clause should be of the form (test-form form\*), where test-form is evaluated
    first, and if it returns true, the remaining forms in that clause are evaluated
    and the last value is returned.
    
    If no test-form evaluates to true, `ECOND` signals an error, unlike `COND` which
    would return `NIL`.
    
    Examples:
    
        (econd ((> x 10) (print "Greater than 10"))
               ((< x 0)  (print "Negative")))
        ;; Signals error if x is between 0 and 10 inclusive
        
        (econd ((null lst) nil)
               ((consp lst) (car lst)))
        ;; Signals error if lst is neither NIL nor a CONS
        
        ;; Compare with regular COND:
        (cond ((> x 10) (print "Greater than 10"))
              ((< x 0)  (print "Negative")))
        ;; Returns NIL if x is between 0 and 10 inclusive


<a id="x-28MLUTILS-3AENUMERATE-20GENERIC-FUNCTION-29"></a>

- [generic-function] **ENUMERATE** *X &KEY START*

    Equivalent to `(zip (iota (length x)) x)`.

<a id="x-28MLUTILS-3AFLET-2A-20MGL-PAX-3AMACRO-29"></a>

- [macro] **FLET\*** *&REST BODY*

    Like [`LABELS`][c2ef], but 1 character shorter.
    Also, `FLET*` is to [`FLET`][091c] what [`LET*`][49f5] is to [`LET`][4853].
    
    Note: cannot use `ABBR` for this, because `LABELS` is a special operator.

<a id="x-28MLUTILS-3AFN-20MGL-PAX-3AMACRO-29"></a>

- [macro] **FN** *LAMBDA-LIST &BODY BODY*

    Like `LAMBDA`([`0`][e400] [`1`][5c01]), but 4 characters shorter.

<a id="x-28MLUTILS-3AHASH-TABLE-KEYS-20FUNCTION-29"></a>

- [function] **HASH-TABLE-KEYS** *TABLE*

    Returns a list containing the keys of hash table `table`.

<a id="x-28MLUTILS-3AHASH-TABLE-VALUES-20FUNCTION-29"></a>

- [function] **HASH-TABLE-VALUES** *TABLE*

    Returns a list containing the values of hash table `table`.

<a id="x-28MLUTILS-3AIF-LET-20MGL-PAX-3AMACRO-29"></a>

- [macro] **IF-LET** *BINDINGS &BODY (THEN-FORM &OPTIONAL ELSE-FORM)*

    Creates new variable bindings, and conditionally executes either
    `then-form` or `else-form`. `else-form` defaults to `nil`.
    
    `bindings` must be either single binding of the form:
    
        (variable initial-form)
    
    or a list of bindings of the form:
    
        ((variable-1 initial-form-1)
         (variable-2 initial-form-2)
         ...
         (variable-n initial-form-n))
    
    All initial-forms are executed sequentially in the specified order. Then all
    the variables are bound to the corresponding values.
    
    If all variables were bound to true values, the `then-form` is executed with the
    bindings in effect, otherwise the `else-form` is executed with the bindings in
    effect.

<a id="x-28MLUTILS-3AIF-NOT-20MGL-PAX-3AMACRO-29"></a>

- [macro] **IF-NOT** *TEST THEN &OPTIONAL ELSE*

    Like [`IF`][02ad], except `TEST` gets wrapped inside `NOT`([`0`][1013] [`1`][954a]).

<a id="x-28MLUTILS-3AIOTA-20FUNCTION-29"></a>

- [function] **IOTA** *N &KEY (START 0) (STEP 1)*

    Return a list of `n` numbers, starting from `start` (with numeric contagion
    from `step` applied), each consequtive number being the sum of the previous one
    and `step`. `start` defaults to `0` and `step` to `1`.
    
    Examples:
    
        (iota 4)                      => (0 1 2 3)
        (iota 3 :start 1 :step 1.0)   => (1.0 2.0 3.0)
        (iota 3 :start -1 :step -1/2) => (-1 -3/2 -2)


<a id="x-28MLUTILS-3AKEEP-IF-20FUNCTION-29"></a>

- [function] **KEEP-IF** *PREDICATE SEQUENCE &REST ARGS &KEY FROM-END (START 0) (END NIL) (COUNT NIL) (KEY NIL)*

    Return a copy of sequence with elements not satisfying `PREDICATE` removed.

<a id="x-28MLUTILS-3AKEEP-IF-NOT-20FUNCTION-29"></a>

- [function] **KEEP-IF-NOT** *PREDICATE SEQUENCE &REST ARGS &KEY FROM-END (START 0) (END NIL) (COUNT NIL) (KEY NIL)*

    Return a copy of sequence with elements satisfying `PREDICATE` removed.

<a id="x-28MLUTILS-3ALAST-ELT-20FUNCTION-29"></a>

- [function] **LAST-ELT** *SEQUENCE*

    Returns the last element of `SEQUENCE`. Signals a type-error if `SEQUENCE` is
    not a proper sequence, or is an empty sequence.

<a id="x-28MLUTILS-3ALET1-20MGL-PAX-3AMACRO-29"></a>

- [macro] **LET1** *VAR VAL &BODY BODY*

    Bind `VAR` to `VAL` within `BODY`. Equivalent to [`LET`][4853] with one binding.

<a id="x-28MLUTILS-3ALOOPING-20MGL-PAX-3AMACRO-29"></a>

- [macro] **LOOPING** *&BODY BODY*

    Run `body` in an environment where the symbols `COLLECT!`, `APPEND!`, `ADJOIN!`,
    `PUSH!`, `SUM!`, `MULTIPLY!`, `COUNT!`, `MINIMIZE!`, `MAXIMIZE!`, `ALWAYS!`, `NEVER!`, `THEREIS!`, and `SPR!` are
    bound to functions that can be used to collect / append, sum, multiply, count,
    minimize or maximize things respectively.
    
    Mixed usage of COLLECT!/APPEND!/ADJOIN!, `SUM!`, `MULTIPLY!`, `COUNT!`, `MINIMIZE!` and
    `MAXIMIZE!` is not supported.
    
    Examples:
    
    (looping
        (dotimes (i 5)
          (if (oddp i)
            (collect! i))))
      =>
      (1 3)
    
    (looping
        (dotimes (i 5)
          (if (oddp i)
            (sum! i))))
      =>
      4
    
    (looping
        (dotimes (i 5)
          (count! (oddp i))))
      =>
      2
    
      (looping
        (dotimes (i 5)
          (sum! i)
          (count! (oddp i))))
      ;; Signals an `ERROR`([`0`][d162] [`1`][35ba]): Cannot use `COUNT!` together with `SUM!`
      

<a id="x-28MLUTILS-3AM-V-B-20MGL-PAX-3AMACRO-29"></a>

- [macro] **M-V-B** *VARS VALUE-FORM &BODY BODY*

<a id="x-28MLUTILS-3AMAKE-KEYWORD-20FUNCTION-29"></a>

- [function] **MAKE-KEYWORD** *NAME*

    Interns the string designated by `name` in the [`keyword`][077a] package.

<a id="x-28MLUTILS-3AMKLIST-20FUNCTION-29"></a>

- [function] **MKLIST** *OBJ*

    If not already a list, mklist will return a
    new list with its param as element

<a id="x-28MLUTILS-3AONCE-ONLY-20MGL-PAX-3AMACRO-29"></a>

- [macro] **ONCE-ONLY** *SPECS &BODY FORMS*

    Evaluates `forms` with symbols specified in `specs` rebound to temporary
    variables, ensuring that each initform is evaluated only once.
    
    Each of `specs` must either be a symbol naming the variable to be rebound, or of
    the form:
    
        (symbol initform)
    
    Bare symbols in `specs` are equivalent to
    
        (symbol symbol)
    
    Example:
    
        (defmacro cons1 (x) (once-only (x) `(cons ,x ,x)))
          (let ((y 0)) (cons1 (incf y))) => (1 . 1)


<a id="x-28MLUTILS-3APCASE-20MGL-PAX-3AMACRO-29"></a>

- [macro] **PCASE** *PREDICATE DATUM &REST CLAUSES*

    `PCASE` (predicate-case) and `EPCASE` are macros that allow the conditional
    execution of a body of forms in a clause that is selected by matching `datum`
    against the clause key using `predicate`.
    
    Arguments:
    
    predicate - A function of two arguments that compares `datum` with each clause key
    datum     - The value to match against clause keys
    clauses   - List of clauses of the form (key form\*)
    
    Each clause's key is compared to `datum` using predicate. When a match is found,
    the remaining forms in that clause are evaluated and the last value is returned.
    If no clauses match, `PCASE` will return `NIL`, while `EPCASE` will signal a non
    coninuable error.
    
    Examples:
    
        ;; String matching example
        (pcase string= gate
          ("AND" (print 'and-gate))
          ("OR"  (print 'or-gate))
          ("XOR" (print 'xor-gate)))
        
        ;; Sequence prefix matching
        (pcase mismatch command
          ("help"    (show-help))
          ("version" (show-version))
          ("quit"    (quit-application)))
        
        ;; Custom predicate example
        (pcase (lambda (x y) (< (abs (- x y)) 0.001))
           value
           (1.0 "approximately one")
           (2.0 "approximately two"))
    
    Notes:
    - Datum is evaluated exactly once

<a id="x-28MLUTILS-3APLIST-KEYS-20FUNCTION-29"></a>

- [function] **PLIST-KEYS** *PLIST*

    Return all the keys of `plist`.

<a id="x-28MLUTILS-3APLIST-VALUES-20FUNCTION-29"></a>

- [function] **PLIST-VALUES** *PLIST*

    Return all the values of `plist`.

<a id="x-28MLUTILS-3APMX-20MGL-PAX-3AMACRO-29"></a>

- [macro] **PMX** *FORM*

    [`MACROEXPAND-1`][ac48] `form` and then PRETTY-PRINT it.
    
    The macro utlimately expands into `form`; this makes it particularly convenient
    to wrap an expression with this macro, and see what the expression expands to
    without altering the original behavior.

<a id="x-28MLUTILS-3APR-20FUNCTION-29"></a>

- [function] **PR** *&REST ARGS*

    Print `args` to screen. Returns the first arg.

<a id="x-28MLUTILS-3APRN-20FUNCTION-29"></a>

- [function] **PRN** *&REST ARGS*

    Print `args` to screen, separated by a newline. Returns the first arg.

<a id="x-28MLUTILS-3APROG1-LET-20MGL-PAX-3AMACRO-29"></a>

- [macro] **PROG1-LET** *NAME RESULT-FORM &BODY BODY*

    Evaluates `result-form`, binds its value to `name`, executes `body`, and
    finally return `name`.  Similar to [`PROG1`][2053] but maintains the binding of
    the result throughout `body`'s execution.
    
    Example:
    
        (prog1-let x (list 1 2 3)
           (setf (first x) 10)    ; modifies the list
           (print x))             ; prints (10 2 3)
        => (10 2 3)               ; returns the modified list
        
        (prog1-let x (make-hash-table)
           (setf (gethash 'hello x) t)                   ; modifies the hash-table
           (setf (gethash 'world x) t)                   ; modifies it again
        => #<HASH-TABLE :TEST EQL :COUNT 2 {700AB03913}> ; returns the initialized hash-table
    
    Inspired by ActiveSupport's Object#returning from Ruby on Rails:
    https://weblog.jamisbuck.org/2006/10/27/mining-activesupport-object-returning.html

<a id="x-28MLUTILS-3APRS-20FUNCTION-29"></a>

- [function] **PRS** *&REST ARGS*

    Print `args` to screen, separated by a space. Returns the first arg.

<a id="x-28MLUTILS-3APSX-20MGL-PAX-3AMACRO-29"></a>

- [macro] **PSX** *FORM*

    PRETTY-PRINT `form`.
    
    The macro utlimately expands into `form`; this makes it particularly convenient
    to wrap a reader macro expression with this macro, and see what it expands to
    without altering the original behavior.
    
    Examples:
    
    > (psx \[oddp \_\])
    > ; (`LAMBDA`([`0`][e400] [`1`][5c01]) ([`&OPTIONAL`][4336] \_) ([`DECLARE`][1574] ([`IGNORABLE`][b491] \_)) ([`ODDP`][2257] \_))
    
    > # \<`FUNCTION`([`0`][119e] [`1`][81f7]) (`LAMBDA` (`&OPTIONAL` \_)) {B800F9678B}>
    
    > (mapcar (psx \[oddp \_\]) (list 1 2 3))
    > ; (`LAMBDA` (`&OPTIONAL` \_) (`DECLARE` (`IGNORABLE` \_)) (`ODDP` \_))
    > (`T` `NIL` `T`)


<a id="x-28MLUTILS-3ARANGE-20FUNCTION-29"></a>

- [function] **RANGE** *START END &KEY (STEP 1) (KEY 'IDENTITY)*

    Return the list of numbers `n` such that `start <= n < end` and
    `n = start + k*step` for suitable integers `k`. If a function `key` is
    provided, then apply it to each number.

<a id="x-28MLUTILS-3ARECURSIVELY-20MGL-PAX-3AMACRO-29"></a>

- [macro] **RECURSIVELY** *BINDINGS &BODY BODY*

    Execute `body` recursively, like Clojure's [`loop`][30e1]/`recur`.
    
    `bindings` should contain a list of symbols and (optional) starting values.
    
    In `body` the symbol `recur` will be bound to the function for recurring.
    
    Note: `RECURSIVELY` expansion is wrapped inside a `NIL` [`BLOCK`][d2d8], which makes it super
    convinient to break out of the recursion loop with a simple call to [`RETURN`][5b0b].

<a id="x-28MLUTILS-3AREPEAT-20MGL-PAX-3AMACRO-29"></a>

- [macro] **REPEAT** *N &BODY BODY*

    Runs `BODY` `N` times.

<a id="x-28MLUTILS-3ARETRIABLE-20MGL-PAX-3AMACRO-29"></a>

- [macro] **RETRIABLE** *&BODY BODY*

    Wraps `body` in a [`RESTART-CASE`][a458] with a `RETRY` restart. When invoked, the
    restart will re-execute the body forms until they return a non-`NIL` value.
    
    Returns the first non-`NIL` value returned by the body forms.
    
    By default, the message reported by the restart case will be "Retry.".  This
    can be overridden by providing a :report form as the first element of the
    body.
    
    Examples:
    
    ;; Basic usage
      (retriable
        (let ((x (random 10)))
          (when (> x 5)
            x)))
    
      ;; With custom report message
      (retriable
        (:report "Try again to get a number greater than 5")
        (let ((x (random 10)))
          (when (> x 5)
            x)))

<a id="x-28MLUTILS-3ASPLIT-20FUNCTION-29"></a>

- [function] **SPLIT** *DELIMITER SEQUENCE &KEY (START 0) (END NIL) (FROM-END NIL) (COUNT NIL) (REMOVE-EMPTY-SUBSEQS NIL) (TEST \#'EQL) (TEST-NOT NIL) (KEY \#'IDENTITY)*

    Return a list of subsequences in seq delimited by delimiter.
    
    If :remove-empty-subseqs is `NIL`, empty subsequences will be included
    in the result; otherwise they will be discarded.  All other keywords
    work analogously to those for [`CL:SUBSTITUTE`][f365].  In particular, the
    behaviour of :from-end is possibly different from other versions of
    this function; :from-end values of `NIL` and `T` are equivalent unless
    :count is supplied. The second return value is an index suitable as an
    argument to [`CL:SUBSEQ`][4a86] into the sequence indicating where processing
    stopped.

<a id="x-28MLUTILS-3ASPLIT-SEQUENCE-20FUNCTION-29"></a>

- [function] **SPLIT-SEQUENCE** *DELIMITER SEQUENCE &KEY (START 0) (END NIL) (FROM-END NIL) (COUNT NIL) (REMOVE-EMPTY-SUBSEQS NIL) (TEST \#'EQL) (TEST-NOT NIL) (KEY \#'IDENTITY)*

    Return a list of subsequences in seq delimited by delimiter.
    
    If :remove-empty-subseqs is `NIL`, empty subsequences will be included
    in the result; otherwise they will be discarded.  All other keywords
    work analogously to those for [`CL:SUBSTITUTE`][f365].  In particular, the
    behaviour of :from-end is possibly different from other versions of
    this function; :from-end values of `NIL` and `T` are equivalent unless
    :count is supplied. The second return value is an index suitable as an
    argument to [`CL:SUBSEQ`][4a86] into the sequence indicating where processing
    stopped.

<a id="x-28MLUTILS-3ASPR-20FUNCTION-29"></a>

- [function] **SPR** *&REST ARGS*

    Print `args` into a string, and return it.

<a id="x-28MLUTILS-3ASPRN-20FUNCTION-29"></a>

- [function] **SPRN** *&REST ARGS*

    Print `args` into a string, separated by a newline, and return it.

<a id="x-28MLUTILS-3ASPRS-20FUNCTION-29"></a>

- [function] **SPRS** *&REST ARGS*

    Print `args` into a string, separated by a space, and return it.

<a id="x-28MLUTILS-3ASTRING-ENDS-WITH-P-20FUNCTION-29"></a>

- [function] **STRING-ENDS-WITH-P** *SUFFIX S*

    Returns `T` if the last few characters of `s` are equal to `suffix`.

<a id="x-28MLUTILS-3ASTRING-STARTS-WITH-P-20FUNCTION-29"></a>

- [function] **STRING-STARTS-WITH-P** *PREFIX S &KEY (START 0)*

    Returns `T` if the first few characters of `s` starting from `start` (which
    defaults to 0), are equal to `prefix`.

<a id="x-28MLUTILS-3ASUBDIVIDE-20FUNCTION-29"></a>

- [function] **SUBDIVIDE** *SEQUENCE CHUNK-SIZE*

    Split `sequence` into subsequences of size `chunk-size`.

<a id="x-28MLUTILS-3ASYMB-20FUNCTION-29"></a>

- [function] **SYMB** *&REST ARGS*

    Receives any number of objects, concatenates all into one string with `#'mkstr` and converts them to symbol.
    
    Extracted from *On Lisp*, chapter 4.
    
    See also: `symbolicate`

<a id="x-28MLUTILS-3ATAKE-20FUNCTION-29"></a>

- [function] **TAKE** *N SEQUENCE*

    Take the first `n` elements from `sequence`.

<a id="x-28MLUTILS-3AUNDEFCLASS-20MGL-PAX-3AMACRO-29"></a>

- [macro] **UNDEFCLASS** *CLASS DIRECT-SUPERCLASSES DIRECT-SLOTS &REST OPTIONS*

    Removes the association between `class` and its class object.
    
    A mere wrapper around (setf (find-class class) nil), except it has the same
    signature of [`DEFCLASS`][ead6]; this makes it particularly easy to undefine a class by
    simply changing `DEFCLASS` into `UNDEFCLASS`

<a id="x-28MLUTILS-3AUNDEFCONSTANT-20MGL-PAX-3AMACRO-29"></a>

- [macro] **UNDEFCONSTANT** *NAME VALUE &OPTIONAL (DOC NIL)*

    Makes the symbol be unbound, regardless of whether it was previously bound.
    
    Similar to [`MAKUNBOUND`][35b1], except it has the same signature of [`DEFCONSTANT`][8934]; this
    makes it particularly easy to make a symbol unbound by simply changing
    `DEFCONSTANT` into [`UNDEFVAR`][87a5]

<a id="x-28MLUTILS-3AUNDEFMACRO-20MGL-PAX-3AMACRO-29"></a>

- [macro] **UNDEFMACRO** *NAME LAMBDA-LIST &BODY BODY*

    Removes the function or macro definition, if any, of `name` in the global
    environment.
    
    Similar to [`FMAKUNBOUND`][609c], except it has the same signature of [`DEFUN`][f472]; this makes
    it particularly easy to undefine a function or a macro by simply changing `DEFUN`
    into [`UNDEFUN`][0a82] and [`DEFMACRO`][14cb] into `UNDEFMACRO`

<a id="x-28MLUTILS-3AUNDEFMETHOD-20MGL-PAX-3AMACRO-29"></a>

- [macro] **UNDEFMETHOD** *NAME &REST ARGS*

    Removes a method from a generic-function `name`.
    
    This macro's signature matches [`DEFMETHOD`][6832]'s one, and `args` will be used to
    extract the method qualifiers and specializers necessary to find the right
    method to remove; this makes it particularly easy to undefine a method by
    simply changing `DEFMETHOD` into `UNDEFMETHOD`

<a id="x-28MLUTILS-3AUNDEFPACKAGE-20MGL-PAX-3AMACRO-29"></a>

- [macro] **UNDEFPACKAGE** *NAME &REST OPTIONS*

    Deletes [`package`][1d5a] from all system data structures.
    
    Similar to [`DELETE-PACKAGE`][329a], except it has the same signature of [`DEFPACKAGE`][9b43]; this
    makes it particularly easy to delete a package by simply changing `DEFPACKAGE`
    into `UNDEFPACKAGE`

<a id="x-28MLUTILS-3AUNDEFPARAMETER-20MGL-PAX-3AMACRO-29"></a>

- [macro] **UNDEFPARAMETER** *VAR VAL &OPTIONAL (DOC NIL)*

    Makes the symbol be unbound, regardless of whether it was previously bound.
    
    Similar to [`MAKUNBOUND`][35b1], except it has the same signature of [`DEFPARAMETER`][570e]; this
    makes it particularly easy to make a symbol unbound by simply changing
    `DEFPARAMETER` into [`UNDEFVAR`][87a5]

<a id="x-28MLUTILS-3AUNDEFUN-20MGL-PAX-3AMACRO-29"></a>

- [macro] **UNDEFUN** *NAME LAMBDA-LIST &BODY BODY*

    Removes the function or macro definition, if any, of `name` in the global
    environment.
    
    Similar to [`FMAKUNBOUND`][609c], except it has the same signature of [`DEFUN`][f472]; this makes
    it particularly easy to undefine a function or a macro by simply changing `DEFUN`
    into `UNDEFUN` and [`DEFMACRO`][14cb] into [`UNDEFMACRO`][f73d]

<a id="x-28MLUTILS-3AUNDEFVAR-20MGL-PAX-3AMACRO-29"></a>

- [macro] **UNDEFVAR** *VAR &OPTIONAL (VAL NIL) (DOC NIL)*

    Makes the symbol be unbound, regardless of whether it was previously bound.
    
    Similar to [`MAKUNBOUND`][35b1], except it has the same signature of [`DEFVAR`][7334]; this makes
    it particularly easy to make a symbol unbound by simply changing `DEFVAR` into
    `UNDEFVAR`

<a id="x-28MLUTILS-3AUNTIL-20MGL-PAX-3AMACRO-29"></a>

- [macro] **UNTIL** *EXPRESSION &BODY BODY*

    Executes `body` until `expression` is true.

<a id="x-28MLUTILS-3AVALUE-AT-20GENERIC-FUNCTION-29"></a>

- [generic-function] **VALUE-AT** *X PLACE*

    Returns the value of the place `place` inside `x`.  Also [`SETF`][a138]-able.
    
    If `x` is an [`STANDARD-OBJECT`][a843], this method will delegate to [`SLOT-VALUE`][5a85].
    If `x` is a `LIST`([`0`][79d8] [`1`][6d9f]) and `place` is [`NUMBER`][4dee], this method will delegate to [`NTH`][1aa3].
    If `x` is a `LIST` and `place` is `STRING`([`0`][b93c] [`1`][dae6]), this method will delegate to [`ASSOC-VALUE`][cb79].
    If `x` is a `LIST` and `place` is [`SYMBOL`][e5af], this method will delegate to [`GETF`][104a].
    If `x` is a [`HASH-TABLE`][7742], this method will delegate to [`GETHASH`][a6cc].
    If `x` is an [`ARRAY`][1f99], this method will delegate to [`AREF`][e22b].

<a id="x-28MLUTILS-3AW-2FGENSYMS-20MGL-PAX-3AMACRO-29"></a>

- [macro] **W/GENSYMS** *NAMES &BODY FORMS*

    Binds each variable named by a symbol in `names` to a unique symbol around
    `forms`. Each of `names` must either be either a symbol, or of the form:
    
        (symbol string-designator)
    
    Bare symbols appearing in `names` are equivalent to:
    
        (symbol symbol)
    
    The string-designator is used as the argument to [`gensym`][0e59] when constructing the
    unique symbol the named variable will be bound to.

<a id="x-28MLUTILS-3AW-2FSLOTS-20MGL-PAX-3AMACRO-29"></a>

- [macro] **W/SLOTS** *SLOTS INSTANCE &BODY BODY*

<a id="x-28MLUTILS-3AWHEN-LET-20MGL-PAX-3AMACRO-29"></a>

- [macro] **WHEN-LET** *BINDINGS &BODY FORMS*

    Creates new variable bindings, and conditionally executes `FORMS`.
    
    `BINDINGS` must be either single binding of the form:
    
    (variable initial-form)
    
    or a list of bindings of the form:
    
    ((variable-1 initial-form-1)
      (variable-2 initial-form-2)
      ...
      (variable-n initial-form-n))
    
    All initial-forms are executed sequentially in the specified order. Then all
    the variables are bound to the corresponding values.
    
    If all variables were bound to true values, then `FORMS` are executed as an
    implicit [`PROGN`][0cc3].

<a id="x-28MLUTILS-3AWHEN-NOT-20MGL-PAX-3AMACRO-29"></a>

- [macro] **WHEN-NOT** *TEST &BODY BODY*

    Like [`WHEN`][baaf], except `TEST` gets wrapped inside `NOT`([`0`][1013] [`1`][954a]).

<a id="x-28MLUTILS-3AWHILE-20MGL-PAX-3AMACRO-29"></a>

- [macro] **WHILE** *EXPRESSION &BODY BODY*

    Executes `body` while `expression` is true.

<a id="x-28MLUTILS-3AWHILE-NOT-20MGL-PAX-3AMACRO-29"></a>

- [macro] **WHILE-NOT** *EXPRESSION &BODY BODY*

    Executes `body` until `expression` is true.

<a id="x-28MLUTILS-3AWITH-GENSYMS-20MGL-PAX-3AMACRO-29"></a>

- [macro] **WITH-GENSYMS** *NAMES &BODY FORMS*

    Binds each variable named by a symbol in `names` to a unique symbol around
    `forms`. Each of `names` must either be either a symbol, or of the form:
    
        (symbol string-designator)
    
    Bare symbols appearing in `names` are equivalent to:
    
        (symbol symbol)
    
    The string-designator is used as the argument to [`gensym`][0e59] when constructing the
    unique symbol the named variable will be bound to.

<a id="x-28MLUTILS-3AZAPF-20MGL-PAX-3AMACRO-29"></a>

- [macro] **ZAPF** *PLACE FUNCTION*

    Generic place modify macro, like [`PUSH`][2cb9] or [`INCF`][e258], which sets `place`
    equal to (funcall function place).
    
    Here is how `INCF` and `PUSH` can be implemented using `ZAPF`:
    
    (incf x) ≡ (zapf x #'1)
    (incf x 2) ≡ (zapf x (lambda (x) (+ x 2)))
    (push "foo" x) ≡ (zapf x (lambda (x) (cons "foo" 2)))
    
    Additional reading:
    - https://stevelosh.com/blog/2016/08/playing-with-syntax/
    - https://malisper.me/zap/

<a id="x-28MLUTILS-3A-7E-3E-20MGL-PAX-3AMACRO-29"></a>

- [macro] **~>** *X &REST FORMS*

    Threads the expr through the forms, like Clojure's `->`.
    
    While threading, for each element of `forms`:
    
    - if a [`SYMBOL`][e5af], it's converted into a function call with the accumulated value
    as it's first argument
    
    - if a function call already, the accumulated value is **prepended** to the
    list of args unless it contains the placeholder '~ (in which case '~ is
    replaced with the accumulated value)
    
    Examples:
    
    (~> 'Hello
      (list 'World))
    =>
    (HELLO WORLD)
    
    (~> 'Hello
      (list 'World ~))
    =>
    (WORLD HELLO)
    
    (~> 'Hello
      (list 'World ~)
      reverse)
    =>
    (HELLO WORLD)
      

<a id="x-28MLUTILS-3A-7E-3E-3E-20MGL-PAX-3AMACRO-29"></a>

- [macro] **~>>** *X &REST FORMS*

    Threads the expr through the forms, like Clojure's `->>`.
    
    While threading, for each element of `forms`:
    
    - if a [`SYMBOL`][e5af], it's converted into a function call with the accumulated value
    as it's first argument
    
    - if a function call already, the accumulated value is **appended** to the
    list of args unless it contains the placeholder '~ (in which case '~ is
    replaced with the accumulated value)
    
    Examples:
    (~>> 'World
      (list 'Hello))
    =>
    (HELLO WORLD)
    
    (~>> 'World
      (list ~ 'Hello))
    =>
    (HELLO WORLD)
    
    (~>> 'World
      (list ~ 'Hello)
      reverse)
    =>
    (HELLO WORLD)
      

  [02ad]: http://www.lispworks.com/documentation/HyperSpec/Body/s_if.htm "IF (MGL-PAX:CLHS MGL-PAX:MACRO)"
  [077a]: http://www.lispworks.com/documentation/HyperSpec/Body/t_kwd.htm "KEYWORD (MGL-PAX:CLHS TYPE)"
  [091c]: http://www.lispworks.com/documentation/HyperSpec/Body/s_flet_.htm "FLET (MGL-PAX:CLHS MGL-PAX:MACRO)"
  [0a82]: #x-28MLUTILS-3AUNDEFUN-20MGL-PAX-3AMACRO-29 "MLUTILS:UNDEFUN MGL-PAX:MACRO"
  [0b69]: http://www.lispworks.com/documentation/HyperSpec/Body/f_cmp_fi.htm "COMPILE-FILE (MGL-PAX:CLHS FUNCTION)"
  [0cc3]: http://www.lispworks.com/documentation/HyperSpec/Body/s_progn.htm "PROGN (MGL-PAX:CLHS MGL-PAX:MACRO)"
  [0e59]: http://www.lispworks.com/documentation/HyperSpec/Body/f_gensym.htm "GENSYM (MGL-PAX:CLHS FUNCTION)"
  [1013]: http://www.lispworks.com/documentation/HyperSpec/Body/f_not.htm "NOT (MGL-PAX:CLHS FUNCTION)"
  [104a]: http://www.lispworks.com/documentation/HyperSpec/Body/f_getf.htm "GETF (MGL-PAX:CLHS FUNCTION)"
  [119e]: http://www.lispworks.com/documentation/HyperSpec/Body/t_fn.htm "FUNCTION (MGL-PAX:CLHS CLASS)"
  [14cb]: http://www.lispworks.com/documentation/HyperSpec/Body/m_defmac.htm "DEFMACRO (MGL-PAX:CLHS MGL-PAX:MACRO)"
  [1574]: http://www.lispworks.com/documentation/HyperSpec/Body/s_declar.htm "DECLARE (MGL-PAX:CLHS MGL-PAX:MACRO)"
  [1769]: http://www.lispworks.com/documentation/HyperSpec/Body/f_mapc_.htm "MAPL (MGL-PAX:CLHS FUNCTION)"
  [1867]: http://www.lispworks.com/documentation/HyperSpec/Body/r_contin.htm "CONTINUE (MGL-PAX:CLHS RESTART)"
  [1aa3]: http://www.lispworks.com/documentation/HyperSpec/Body/f_nth.htm "NTH (MGL-PAX:CLHS FUNCTION)"
  [1bfd]: http://www.lispworks.com/documentation/HyperSpec/Body/m_dolist.htm "DOLIST (MGL-PAX:CLHS MGL-PAX:MACRO)"
  [1d5a]: http://www.lispworks.com/documentation/HyperSpec/Body/t_pkg.htm "PACKAGE (MGL-PAX:CLHS CLASS)"
  [1f99]: http://www.lispworks.com/documentation/HyperSpec/Body/t_array.htm "ARRAY (MGL-PAX:CLHS CLASS)"
  [2053]: http://www.lispworks.com/documentation/HyperSpec/Body/m_prog1c.htm "PROG1 (MGL-PAX:CLHS MGL-PAX:MACRO)"
  [2257]: http://www.lispworks.com/documentation/HyperSpec/Body/f_evenpc.htm "ODDP (MGL-PAX:CLHS FUNCTION)"
  [2cb9]: http://www.lispworks.com/documentation/HyperSpec/Body/m_push.htm "PUSH (MGL-PAX:CLHS MGL-PAX:MACRO)"
  [30e1]: http://www.lispworks.com/documentation/HyperSpec/Body/m_loop.htm "LOOP (MGL-PAX:CLHS MGL-PAX:MACRO)"
  [329a]: http://www.lispworks.com/documentation/HyperSpec/Body/f_del_pk.htm "DELETE-PACKAGE (MGL-PAX:CLHS FUNCTION)"
  [35b1]: http://www.lispworks.com/documentation/HyperSpec/Body/f_makunb.htm "MAKUNBOUND (MGL-PAX:CLHS FUNCTION)"
  [35ba]: http://www.lispworks.com/documentation/HyperSpec/Body/f_error.htm "ERROR (MGL-PAX:CLHS FUNCTION)"
  [409a]: #x-28MLUTILS-3AOPENING-BRAKET-READER-20FUNCTION-29 "MLUTILS:OPENING-BRAKET-READER FUNCTION"
  [425d]: http://www.lispworks.com/documentation/HyperSpec/Body/m_and.htm "AND (MGL-PAX:CLHS MGL-PAX:MACRO)"
  [4336]: http://www.lispworks.com/documentation/HyperSpec/Body/03_da.htm '"3.4.1" (MGL-PAX:CLHS MGL-PAX:SECTION)'
  [44b5]: #x-28MLUTILS-3A-40MLUTILS-REFERENCE-20MGL-PAX-3ASECTION-29 "Reference"
  [4853]: http://www.lispworks.com/documentation/HyperSpec/Body/s_let_l.htm "LET (MGL-PAX:CLHS MGL-PAX:MACRO)"
  [49f5]: http://www.lispworks.com/documentation/HyperSpec/Body/s_let_l.htm "LET* (MGL-PAX:CLHS MGL-PAX:MACRO)"
  [4a86]: http://www.lispworks.com/documentation/HyperSpec/Body/f_subseq.htm "SUBSEQ (MGL-PAX:CLHS FUNCTION)"
  [4dee]: http://www.lispworks.com/documentation/HyperSpec/Body/t_number.htm "NUMBER (MGL-PAX:CLHS CLASS)"
  [570e]: http://www.lispworks.com/documentation/HyperSpec/Body/m_defpar.htm "DEFPARAMETER (MGL-PAX:CLHS MGL-PAX:MACRO)"
  [5854]: http://www.lispworks.com/documentation/HyperSpec/Body/m_cond.htm "COND (MGL-PAX:CLHS MGL-PAX:MACRO)"
  [5a85]: http://www.lispworks.com/documentation/HyperSpec/Body/f_slt_va.htm "SLOT-VALUE (MGL-PAX:CLHS FUNCTION)"
  [5b0b]: http://www.lispworks.com/documentation/HyperSpec/Body/m_return.htm "RETURN (MGL-PAX:CLHS MGL-PAX:MACRO)"
  [5c01]: http://www.lispworks.com/documentation/HyperSpec/Body/m_lambda.htm "LAMBDA (MGL-PAX:CLHS MGL-PAX:MACRO)"
  [609c]: http://www.lispworks.com/documentation/HyperSpec/Body/f_fmakun.htm "FMAKUNBOUND (MGL-PAX:CLHS FUNCTION)"
  [625d]: http://www.lispworks.com/documentation/HyperSpec/Body/m_multip.htm "MULTIPLE-VALUE-BIND (MGL-PAX:CLHS MGL-PAX:MACRO)"
  [6428]: #x-28MLUTILS-3ADORANGE-20MGL-PAX-3AMACRO-29 "MLUTILS:DORANGE MGL-PAX:MACRO"
  [6832]: http://www.lispworks.com/documentation/HyperSpec/Body/m_defmet.htm "DEFMETHOD (MGL-PAX:CLHS MGL-PAX:MACRO)"
  [6d9f]: http://www.lispworks.com/documentation/HyperSpec/Body/f_list_.htm "LIST (MGL-PAX:CLHS FUNCTION)"
  [7334]: http://www.lispworks.com/documentation/HyperSpec/Body/m_defpar.htm "DEFVAR (MGL-PAX:CLHS MGL-PAX:MACRO)"
  [7742]: http://www.lispworks.com/documentation/HyperSpec/Body/t_hash_t.htm "HASH-TABLE (MGL-PAX:CLHS CLASS)"
  [79d8]: http://www.lispworks.com/documentation/HyperSpec/Body/t_list.htm "LIST (MGL-PAX:CLHS CLASS)"
  [7de6]: http://www.lispworks.com/documentation/HyperSpec/Body/m_w_slts.htm "WITH-SLOTS (MGL-PAX:CLHS MGL-PAX:MACRO)"
  [81f7]: http://www.lispworks.com/documentation/HyperSpec/Body/s_fn.htm "FUNCTION (MGL-PAX:CLHS MGL-PAX:MACRO)"
  [821b]: #x-28-3AMLUTILS-SYNTAX-20READTABLE-29 ":MLUTILS-SYNTAX READTABLE"
  [87a5]: #x-28MLUTILS-3AUNDEFVAR-20MGL-PAX-3AMACRO-29 "MLUTILS:UNDEFVAR MGL-PAX:MACRO"
  [8934]: http://www.lispworks.com/documentation/HyperSpec/Body/m_defcon.htm "DEFCONSTANT (MGL-PAX:CLHS MGL-PAX:MACRO)"
  [8b4f]: #x-28MLUTILS-3ASHARP-SEMICOLON-READER-20FUNCTION-29 "MLUTILS:SHARP-SEMICOLON-READER FUNCTION"
  [8b63]: #x-28MLUTILS-3ALET1-20MGL-PAX-3AMACRO-29 "MLUTILS:LET1 MGL-PAX:MACRO"
  [91d4]: #x-28MLUTILS-3A-7E-3E-3E-20MGL-PAX-3AMACRO-29 "MLUTILS:~>> MGL-PAX:MACRO"
  [954a]: http://www.lispworks.com/documentation/HyperSpec/Body/t_not.htm "NOT (MGL-PAX:CLHS TYPE)"
  [9b43]: http://www.lispworks.com/documentation/HyperSpec/Body/m_defpkg.htm "DEFPACKAGE (MGL-PAX:CLHS MGL-PAX:MACRO)"
  [a138]: http://www.lispworks.com/documentation/HyperSpec/Body/m_setf_.htm "SETF (MGL-PAX:CLHS MGL-PAX:MACRO)"
  [a344]: #x-28MLUTILS-3ATILDE-READER-20FUNCTION-29 "MLUTILS:TILDE-READER FUNCTION"
  [a458]: http://www.lispworks.com/documentation/HyperSpec/Body/m_rst_ca.htm "RESTART-CASE (MGL-PAX:CLHS MGL-PAX:MACRO)"
  [a6cc]: http://www.lispworks.com/documentation/HyperSpec/Body/f_gethas.htm "GETHASH (MGL-PAX:CLHS FUNCTION)"
  [a843]: http://www.lispworks.com/documentation/HyperSpec/Body/t_std_ob.htm "STANDARD-OBJECT (MGL-PAX:CLHS CLASS)"
  [ac48]: http://www.lispworks.com/documentation/HyperSpec/Body/f_mexp_.htm "MACROEXPAND-1 (MGL-PAX:CLHS FUNCTION)"
  [b105]: http://www.lispworks.com/documentation/HyperSpec/Body/m_destru.htm "DESTRUCTURING-BIND (MGL-PAX:CLHS MGL-PAX:MACRO)"
  [b23d]: http://www.lispworks.com/documentation/HyperSpec/Body/m_case_.htm "CASE (MGL-PAX:CLHS MGL-PAX:MACRO)"
  [b3b3]: #x-28MLUTILS-3A-40MLUTILS-SYNTAX-20MGL-PAX-3ASECTION-29 "Syntax"
  [b491]: http://www.lispworks.com/documentation/HyperSpec/Body/d_ignore.htm "IGNORABLE (MGL-PAX:CLHS DECLARATION)"
  [b5ec]: http://www.lispworks.com/documentation/HyperSpec/Body/f_load.htm "LOAD (MGL-PAX:CLHS FUNCTION)"
  [b93c]: http://www.lispworks.com/documentation/HyperSpec/Body/t_string.htm "STRING (MGL-PAX:CLHS CLASS)"
  [baaf]: http://www.lispworks.com/documentation/HyperSpec/Body/m_when_.htm "WHEN (MGL-PAX:CLHS MGL-PAX:MACRO)"
  [c036]: http://www.lispworks.com/documentation/HyperSpec/Body/m_case_.htm "ECASE (MGL-PAX:CLHS MGL-PAX:MACRO)"
  [c2ef]: http://www.lispworks.com/documentation/HyperSpec/Body/s_flet_.htm "LABELS (MGL-PAX:CLHS MGL-PAX:MACRO)"
  [cb79]: #x-28MLUTILS-3AASSOC-VALUE-20FUNCTION-29 "MLUTILS:ASSOC-VALUE FUNCTION"
  [d162]: http://www.lispworks.com/documentation/HyperSpec/Body/e_error.htm "ERROR (MGL-PAX:CLHS CONDITION)"
  [d2d8]: http://www.lispworks.com/documentation/HyperSpec/Body/s_block.htm "BLOCK (MGL-PAX:CLHS MGL-PAX:MACRO)"
  [d5a2]: http://www.lispworks.com/documentation/HyperSpec/Body/f_car_c.htm "CAR (MGL-PAX:CLHS FUNCTION)"
  [d675]: http://www.lispworks.com/documentation/HyperSpec/Body/f_append.htm "APPEND (MGL-PAX:CLHS FUNCTION)"
  [d6a5]: #x-28MLUTILS-3ADOSEQ-20MGL-PAX-3AMACRO-29 "MLUTILS:DOSEQ MGL-PAX:MACRO"
  [d813]: http://www.lispworks.com/documentation/HyperSpec/Body/f_rd_fro.htm "READ-FROM-STRING (MGL-PAX:CLHS FUNCTION)"
  [dae6]: http://www.lispworks.com/documentation/HyperSpec/Body/f_string.htm "STRING (MGL-PAX:CLHS FUNCTION)"
  [dd55]: http://www.lispworks.com/documentation/HyperSpec/Body/t_and.htm "AND (MGL-PAX:CLHS TYPE)"
  [e22b]: http://www.lispworks.com/documentation/HyperSpec/Body/f_aref.htm "AREF (MGL-PAX:CLHS FUNCTION)"
  [e258]: http://www.lispworks.com/documentation/HyperSpec/Body/m_incf_.htm "INCF (MGL-PAX:CLHS MGL-PAX:MACRO)"
  [e400]: http://www.lispworks.com/documentation/HyperSpec/Body/s_lambda.htm '"s_lambda" (MGL-PAX:CLHS MGL-PAX:SECTION)'
  [e5af]: http://www.lispworks.com/documentation/HyperSpec/Body/t_symbol.htm "SYMBOL (MGL-PAX:CLHS CLASS)"
  [e5fc]: http://www.lispworks.com/documentation/HyperSpec/Body/f_assocc.htm "ASSOC (MGL-PAX:CLHS FUNCTION)"
  [ead6]: http://www.lispworks.com/documentation/HyperSpec/Body/m_defcla.htm "DEFCLASS (MGL-PAX:CLHS MGL-PAX:MACRO)"
  [eef3]: http://www.lispworks.com/documentation/HyperSpec/Body/t_values.htm "VALUES (MGL-PAX:CLHS TYPE)"
  [f029]: #x-28MLUTILS-3ABND-2A-20MGL-PAX-3AMACRO-29 "MLUTILS:BND* MGL-PAX:MACRO"
  [f365]: http://www.lispworks.com/documentation/HyperSpec/Body/f_sbs_s.htm "SUBSTITUTE (MGL-PAX:CLHS FUNCTION)"
  [f472]: http://www.lispworks.com/documentation/HyperSpec/Body/m_defun.htm "DEFUN (MGL-PAX:CLHS MGL-PAX:MACRO)"
  [f73d]: #x-28MLUTILS-3AUNDEFMACRO-20MGL-PAX-3AMACRO-29 "MLUTILS:UNDEFMACRO MGL-PAX:MACRO"
  [fc69]: http://www.lispworks.com/documentation/HyperSpec/Body/f_values.htm "VALUES (MGL-PAX:CLHS FUNCTION)"
  [fd16]: #x-28MLUTILS-3A-7E-3E-20MGL-PAX-3AMACRO-29 "MLUTILS:~> MGL-PAX:MACRO"
  [fe09]: http://www.lispworks.com/documentation/HyperSpec/Body/e_end_of.htm "END-OF-FILE (MGL-PAX:CLHS CONDITION)"

* * *
###### \[generated by [MGL-PAX](https://github.com/melisgl/mgl-pax)\]
