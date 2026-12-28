;; macro expander

;; backquote expansion

(define splat-token '(__splat__))

(define (bq-expand-arglist lst d)
  (let loop ((lst lst)
             (out '()))
    (if (null? lst)
        (reverse! out)
        (let ((nxt (julia-bq-expand- (car lst) d)))
          (if (and (pair? nxt) (eq? (car nxt) splat-token))
              (loop (cdr lst) (revappend (cdr nxt) out))
              (loop (cdr lst) (cons nxt out)))))))

(define (julia-bq-expand- x d)
  (cond ((or (symbol? x) (ssavalue? x))     (list 'inert x))
        ((atom? x)  x)
        ((memq (car x) '(true false)) x)
        ((and (= d 0) (eq? (car x) '$))
         (if (length= x 2)
             (if (vararg? (cadr x))
                 ;; splice expr ($ (... x))
                 `(... ,(cadr (cadr x)))
                 ;; otherwise normal interpolation
                 (cadr x))
             ;; in e.g. `quote quote $$(x...) end end` multiple expressions can be
             ;; spliced into `$`, which then need to be spliced into the enclosing
             ;; expression in the next stage.
             (cons splat-token (cdr x))))
        ((not (contains (lambda (e) (and (pair? e) (eq? (car e) '$))) x))
         (if (eq? (car x) 'line)
             `(inert ,x)
             `(copyast (inert ,x))))
        (else
         (case (car x)
           ((inert) `(call (core QuoteNode)      ,@(bq-expand-arglist (cdr x) d)))
           ((line)  `(call (core LineNumberNode) ,@(bq-expand-arglist (cdr x) d)))
           ((quote) `(call (core _expr)          ,@(bq-expand-arglist x (+ d 1))))
           (($)     `(call (core _expr)          ,@(bq-expand-arglist x (- d 1))))
           (else    `(call (core _expr)          ,@(bq-expand-arglist x d)))))))

(define (julia-bq-expand x d)
  (let ((e (julia-bq-expand- x d)))
    (if (and (pair? e) (eq? (car e) splat-token))
        '(error "\"...\" expression outside call")
        e)))

;; hygiene

;; return the names of vars introduced by forms, instead of their transformations.
(define vars-introduced-by-patterns
  (pattern-set
   ;; function with static parameters
   (pattern-lambda
    (function (call (curly name . sparams) . argl) body)
    (cons 'varlist (append (safe-llist-args (fix-arglist argl))
                           (typevar-names sparams))))

   ;; function definition
   (pattern-lambda (function (-$ (call name . argl) (|::| (call name . argl) _t)) body)
                   (cons 'varlist (safe-llist-args (fix-arglist (append (self-argname name) argl)))))
   (pattern-lambda (function (where callspec . wheres) body)
                   (let ((others (pattern-expand1 vars-introduced-by-patterns `(function ,callspec ,body))))
                     (cons 'varlist (append (if (and (pair? others) (eq? (car others) 'varlist))
                                                (cdr others)
                                                '())
                                            (typevar-names wheres)))))

   (pattern-lambda (function (tuple . args) body)
                   (cons 'varlist (safe-llist-args (fix-arglist args))))
   (pattern-lambda (function (... arg) body)
                   `(function (tuple (... ,arg)) ,body))

   ;; expression form function definition
   (pattern-lambda (= (call (curly name . sparams) . argl) body)
                   `(function (call (curly ,name . ,sparams) . ,argl) ,body))
   (pattern-lambda (= (-$ (call name . argl) (|::| (call name . argl) _t)) body)
                   `(function ,(cadr __) ,body))
   (pattern-lambda (= (where callspec . wheres) body)
                   (cons 'function (cdr __)))

   ;; anonymous function
   (pattern-lambda (-> a b)
                   (let ((sig (tuple-wrap-arrow-sig a)))
                     (if (eq? (car sig) 'escape)
                         '(varlist) ; only the variables of the body
                         `(function ,sig ,b))))

   ;; where
   (pattern-lambda (where ex . vars)
                   (cons 'varlist (typevar-names vars)))
   (pattern-lambda (= (curly ex . vars) rhs)
                   (cons 'varlist (typevar-names vars)))

   ;; let
   (pattern-lambda (let binds ex)
                   (cons 'varlist (apply append (map let-bound-vars (let-binds __)))))

   ;; for/generator
   (pattern-lambda (for assgn body)
                   (if (eq? (car assgn) 'block)
                    `(varlist ,@(map cadr (cdr assgn)))
                     (cons 'varlist (cadr assgn))))
   (pattern-lambda (generator body (filter filt . assgn))
                    (cons 'varlist (map (lambda (x) (cadr x)) assgn)))
   (pattern-lambda (generator body . assgn)
                    (cons 'varlist (map (lambda (x) (cadr x)) assgn)))

   ;; macro definition
   (pattern-lambda (macro (call name . argl) body)
                   `(-> (tuple ,@argl) ,body))

   (pattern-lambda (try tryb var catchb finalb elseb)
                   (if var (list 'varlist var) '()))
   (pattern-lambda (try tryb var catchb finalb)
                   (if var (list 'varlist var) '()))
   (pattern-lambda (try tryb var catchb)
                   (if var (list 'varlist var) '()))

   ;; type definition
   (pattern-lambda (struct mut spec body)
                   (let ((tn (typedef-expr-name spec))
                         (tv (typedef-expr-tvars spec)))
                     (list* 'varlist (cons (unescape tn) (unescape tn)) '(new . new)
                            (typevar-names tv))))
   (pattern-lambda (abstract spec)
                   (let ((tn (typedef-expr-name spec))
                         (tv (typedef-expr-tvars spec)))
                     (list* 'varlist (cons (unescape tn) (unescape tn))
                            (typevar-names tv))))
   (pattern-lambda (primitive spec nb)
                   (let ((tn (typedef-expr-name spec))
                         (tv (typedef-expr-tvars spec)))
                     (list* 'varlist (cons (unescape tn) (unescape tn))
                            (typevar-names tv))))

   )) ; vars-introduced-by-patterns

(define keywords-introduced-by-patterns
  (pattern-set
   (pattern-lambda (function (call (curly name . sparams) . argl) body)
                   (cons 'varlist (safe-llist-escaped-args (fix-arglist argl))))

   (pattern-lambda (function (-$ (call name . argl) (|::| (call name . argl) _t)) body)
                   (cons 'varlist (safe-llist-escaped-args (fix-arglist argl))))
   (pattern-lambda (function (where callspec . wheres) body)
                   `(function ,callspec ,body))

   (pattern-lambda (= (call (curly name . sparams) . argl) body)
                   `(function (call (curly ,name . ,sparams) . ,argl) ,body))
   (pattern-lambda (= (-$ (call name . argl) (|::| (call name . argl) _t)) body)
                   `(function (call ,name ,@argl) ,body))
   (pattern-lambda (= (where callspec . wheres) body)
                   (cons 'function (cdr __)))
   ))

(define (pair-with-gensyms v)
  (map (lambda (s)
         (if (pair? s)
             s
             (cons s (named-gensy s))))
       v))

(define (unescape e)
  (if (and (pair? e) (eq? (car e) 'escape))
      (unescape (cadr e))
      e))

(define (unescape-global-lhs e env m lno parent-scope inarg)
  (cond ((not (pair? e)) e)
        ((eq? (car e) 'escape) (unescape-global-lhs (cadr e) env m lno parent-scope inarg))
        ((memq (car e) '(parameters tuple |...|))
         (list* (car e) (map (lambda (e)
                          (unescape-global-lhs e env m lno parent-scope inarg))
                        (cdr e))))
        ((and (memq (car e) '(|::| kw)) (length= e 3))
         (list (car e) (unescape-global-lhs (cadr e) env m lno parent-scope inarg)
                       (resolve-expansion-vars-with-new-env (caddr e) env m lno parent-scope inarg)))
        (else
         (resolve-expansion-vars-with-new-env e env m lno parent-scope inarg))))

(define (typedef-expr-name e)
  (cond ((atom? e) e)
        ((or (eq? (car e) 'curly) (eq? (car e) '<:)) (typedef-expr-name (cadr e)))
        (else e)))

(define (typedef-expr-tvars e)
  (cond ((atom? e) '())
        ((eq? (car e) '<:) (typedef-expr-tvars (cadr e)))
        ((eq? (car e) 'curly) (cddr e))
        (else '())))

(define (typevar-expr-name e) (unescape (car (analyze-typevar e))))

;; get the list of names from a list of `where` variable expressions
(define (typevar-names lst)
  (apply nconc
         (map (lambda (v) (trycatch
                           (list (typevar-expr-name v))
                           (lambda (e) '())))
              lst)))

;; get the name from a function formal argument expression, allowing `(escape x)`
(define (try-arg-name v (escaped #f))
  (cond ((symbol? v) (if escaped '() (list v)))
        ((atom? v) '())
        (else
         (case (car v)
           ((|::|) (if (length= v 2) '() (try-arg-name (cadr v) escaped)))
           ((... kw =) (try-arg-name (cadr v) escaped))
           ((escape) (if escaped (list (cadr v)) '()))
           ((hygienic-scope) (try-arg-name (cadr v) escaped))
           ((tuple) (apply nconc (map (lambda (e) (try-arg-name e escaped)) (cdr v))))
           ((meta)  ;; allow certain per-argument annotations
            (if (nospecialize-meta? v #t)
                (try-arg-name (caddr v) escaped)
                '()))
           (else '())))))

;; get names from a formal argument list, specifying whether to include escaped ones
(define (safe-arg-names lst (escaped #f))
  (apply nconc
         (map (lambda (v) (try-arg-name v escaped)) lst)))

;; arg names, looking only at positional args
(define (safe-llist-positional-args lst (escaped #f))
  (receive
   (params normal) (separate (lambda (a) (and (pair? a)
                                              (eq? (car a) 'parameters)))
                             lst)
   (safe-arg-names
    (append normal
            ;; rest keywords name is not a keyword
            (apply append (map (lambda (a) (filter vararg? a))
                               params)))
    escaped)))

;; keyword arguments in a formal argument list; rest keywords name is not a keyword
(define (llist-keyword-args lst)
  (filter (lambda (x) (not (vararg? x)))
          (apply append
                 (map cdr
                      (filter (lambda (a) (and (pair? a) (eq? (car a) 'parameters)))
                              lst)))))

;; vars introduced by a formal argument list. Those of keyword arguments are `(name . name)`: they
;; keep their names, which are part of the interface, even if the function assigns to them.
(define (safe-llist-args lst)
  (append (safe-llist-positional-args lst)
          (map (lambda (k) (cons k k)) (safe-arg-names (llist-keyword-args lst)))))

;; escaped arg names: count these as "keywords" to prevent renaming
(define (safe-llist-escaped-args lst)
  (append (safe-arg-names (llist-keyword-args lst) #t)
          (safe-llist-positional-args lst #t)))

;; argument name for the function itself given `function (f::T)(...)`, otherwise ()
(define (self-argname name)
  (if (and (length= name 3) (eq? (car name) '|::|))
      (list (cadr name))
      '()))

;; extend `outerenv` with those of the variables `names` that `env` has
(define (add-to-outerenv names env outerenv)
  (append (filter pair? (map (lambda (name) (assq name env)) names))
          outerenv))

;; Resolve the signature of a function, or the left side of an assignment. `e` in general might be e.g.
;; `(f{T}(x)::T) where T`. `env` has all variables of the function, but only its body and return type see
;; them. Other types and default values are evaluated outside of the function, with `outerenv`.
(define (resolve-in-lhs e env outerenv m lno parent-scope inarg)
  (define (recur x outerenv) (resolve-in-lhs x env outerenv m lno parent-scope inarg))
  (define (other x env) (resolve-expansion-vars-with-new-env x env m lno parent-scope inarg))
  (define (args lst outerenv) (resolve-arglist lst env outerenv m lno parent-scope))
  (define (with-typevars lst) (add-to-outerenv (typevar-names lst) env outerenv))
  (case (and (pair? e) (car e))
    ((where) (let ((outerenv (with-typevars (cddr e))))
               `(where ,(recur (cadr e) outerenv) ,@(map (lambda (x) (other x outerenv)) (cddr e)))))
    ((|::|)  `(|::| ,(recur (cadr e) outerenv) ,(other (caddr e) env)))
    ((call)  (let ((name (cadr e)))
               (case (and (pair? name) (car name))
                 ;; in `(f::T)(x)`, `f` is the first argument
                 ((|::|) `(call ,@(args (cdr e) outerenv)))
                 ((curly) `(call ,(other name env) ,@(args (cddr e) (with-typevars (cddr name)))))
                 (else   `(call ,(other name env) ,@(args (cddr e) outerenv))))))
    ((tuple) `(tuple ,@(args (cdr e) outerenv)))
    (else (other e env))))

;; Resolve a formal argument list. The type of an argument sees none of the arguments. Its default value
;; sees those before it, but not the variables that one of them is destructured into.
(define (resolve-arglist lst env outerenv m lno parent-scope)
  (define (resolve x env inarg (outermost #f))
    (resolve-expansion-vars-with-new-env x env m lno parent-scope inarg outermost))
  (define (destructured? x)
    (and (length> x 1)
         (or (eq? (car x) 'tuple)
             (and (memq (car x) '(kw = |::| ...)) (destructured? (cadr x))))))
  ;; as in the body, an escaped name counts as well, but not if another argument has the same name
  (define (escaped-names x)
    (filter (lambda (name) (let ((v (assq name env))) (and v (eq? (cdr v) name))))
            (safe-arg-names (list x) #t)))
  (define (add-arg x defaultenv)
    (if (destructured? x)
        defaultenv
        (add-to-outerenv (append (safe-arg-names (list x)) (escaped-names x)) env defaultenv)))
  (define (resolve-name x keyword)
    (cond ((and (pair? x) (eq? (car x) '|::|))
           `(|::| ,@(map (lambda (x) (resolve-name x keyword)) (butlast (cdr x)))
                  ,(resolve (last x) outerenv #f)))
          ;; don't transform the names of keyword arguments
          (keyword (unescape x))
          (else    (resolve x env #t))))
  (define (resolve-arg x defaultenv keyword)
    (cond ((and (length= x 3) (memq (car x) '(kw =)))
           `(,(car x) ,(resolve-name (cadr x) keyword) ,(resolve (caddr x) defaultenv #f #t)))
          ((and (length= x 2) (eq? (car x) '...))
           `(... ,(resolve-name (cadr x) #f)))
          ((and (pair? x) (eq? (car x) '|::|))
           (resolve-name x #f))
          (else (resolve x env (not keyword)))))
  (let loop ((lst        lst)
             (defaultenv outerenv)
             (keyword    #f))
    (cond ((null? lst) '())
          ((and (pair? (car lst)) (eq? (caar lst) 'parameters))
           ;; keyword arguments are first in the list, but see all positional ones
           (cons `(parameters ,@(loop (cdar lst) (foldl add-arg defaultenv (cdr lst)) #t))
                 (loop (cdr lst) defaultenv keyword)))
          (else
           (cons (resolve-arg (car lst) defaultenv keyword)
                 (loop (cdr lst) (add-arg (car lst) defaultenv) keyword))))))

;; Turn property destructuring of an argument, `function f((; a, b)) body end`, into
;; `function f(x) local a = x.a; local b = x.b; body end`, since the variables get new names, but not the
;; properties. `var?` is false for an escaped name that is a global variable where it comes from.
(define (lower-property-args e var?)
  (define stmts '())
  (define (property-destructuring? x)
    (and (length= x 2) (pair? (cadr x)) (eq? (caadr x) 'parameters)
         (every (lambda (x) (or (symbol? x) (and (symbol? (unescape x)) (var? x)))) (cdadr x))))
  (define (lower-arg x)
    (case (and (length> x 1) (car x))
      ((tuple)
       (if (property-destructuring? x)
           (let ((arg (gensy)))
             (for-each (lambda (v)
                         (set! stmts (cons `(local (= ,v (|.| ,arg (inert ,(unescape v))))) stmts)))
                       (cdadr x))
             arg)
           (cons 'tuple (map lower-arg (cdr x)))))
      ((kw = |::| ...) `(,(car x) ,(lower-arg (cadr x)) ,@(cddr x)))
      (else x)))
  (define (lower-sig x)
    (case (and (pair? x) (car x))
      ((where |::|) `(,(car x) ,(lower-sig (cadr x)) ,@(cddr x)))
      ((call)       `(call ,(cadr x) ,@(map lower-arg (cddr x))))
      ((tuple)      (cons 'tuple (map lower-arg (cdr x))))
      (else x)))
  (if (not (length= e 3))
      e
      (let ((sig  (lower-sig (if (eq? (car e) '->) (tuple-wrap-arrow-sig (cadr e)) (cadr e))))
            (body (caddr e)))
        (if (null? stmts)
            e
            (list (car e) sig
                  (insert-after-meta (if (and (pair? body) (eq? (car body) 'block)) body `(block ,body))
                                     ;; a function without a body returns `nothing`
                                     (reverse! (cons '(null) stmts))))))))

;; given the LHS of e.g. `x::Int -> y`, wrap the signature in `tuple` to normalize
(define (tuple-wrap-arrow-sig e)
  (cond ((atom? e)             `(tuple ,e))
        ;; `(x; y = 1) -> z`
        ((eq? (car e) 'block)  `(tuple ,@(tuple-to-arglist (filter (lambda (x) (not (linenum? x))) e))))
        ((eq? (car e) 'where)  `(where ,(tuple-wrap-arrow-sig (cadr e)) ,@(cddr e)))
        ((eq? (car e) 'tuple)  e)
        ((eq? (car e) 'escape) `(escape ,(tuple-wrap-arrow-sig (cadr e))))
        (else                  `(tuple ,e))))

(define (new-expansion-env-for x env (outermost #f))
  (let ((introduced (pattern-expand1 vars-introduced-by-patterns x)))
    (if (or (atom? x)
            (and (not outermost)
                 (not (and (pair? introduced) (eq? (car introduced) 'varlist)))))
        env
        (let ((globals (find-declared-vars-in-expansion x 'global))
              (vlist (if (and (pair? introduced) (eq? (car introduced) 'varlist))
                         (cdr introduced)
                         '())))
          (receive
           (pairs vnames) (separate pair? vlist)
           (let ((v (diff (delete-duplicates
                           (append! (find-declared-vars-in-expansion x 'local)
                                    (find-assigned-vars-in-expansion x)
                                    vnames))
                          (append (map car pairs) globals))))
             (append!
              pairs
              (filter (lambda (v) (not (assq (car v) env)))
                      (pair-with-gensyms v))
              (map (lambda (v) (cons v v))
                   (keywords-introduced-by x))
              env)))))))

(define (function-or-macro-def? e)
  (or (function-def? e) (and (pair? e) (eq? (car e) 'macro))))

(define (resolve-expansion-vars-with-new-env x env m lno parent-scope inarg (outermost #f))
  (cond ((and (pair? x) (eq? (car x) 'let))
         ;; let is strange in that it needs both old and new envs within
         ;; the same expression
         (resolve-let x env m lno parent-scope inarg outermost))
        ((function-or-macro-def? x)
         (let ((x (lower-property-args
                   x (lambda (v) (symbol? (resolve-expansion-vars- v '() m lno parent-scope #t))))))
           (resolve-expansion-vars-
            x (new-expansion-env-for x env outermost) m lno parent-scope inarg env)))
        (else
         (resolve-expansion-vars-
          x (new-expansion-env-for x env outermost) m lno parent-scope inarg))))

(define (reescape ux x)
  (if (and (pair? x) (eq? (car x) 'escape))
    (reescape `(escape ,ux) (cadr x))
    ux))

;; type has special behavior: identifiers inside are
;; field names, not expressions.
(define (resolve-struct-field-expansion x env m lno parent-scope inarg)
  (let ((ux (unescape x)))
    (cond
        ((atom? ux) ux)
        ((and (pair? ux) (eq? (car ux) '|::|))
         `(|::| ,(unescape (cadr ux))
           ,(resolve-expansion-vars- (reescape (caddr ux) x) env m lno parent-scope inarg)))
        ((and (pair? ux) (memq (car ux) '(const atomic)))
         `(,(car ux) ,(resolve-struct-field-expansion (reescape (cadr ux) x) env m lno parent-scope inarg)))
        (else
         (resolve-expansion-vars-with-new-env x env m lno parent-scope inarg)))))

(define (resolve-letlike-assign bind env newenv m lno parent-scope inarg)
  (if (and (assignment? bind) (not (function-def? bind))) ; `f(x) = y` is not an assignment
    (make-assignment
      ;; expand binds in newenv with dummy RHS
      (cadr (resolve-expansion-vars- (make-assignment (cadr bind) 0)
                                    newenv m lno parent-scope inarg))
      ;; expand initial values in old env
      (resolve-expansion-vars-with-new-env (caddr bind) env m lno parent-scope inarg))
    ;; Just expand everything else that's not an assignment. N.B.: This includes
    ;; assignments inside escapes, which probably need special handling (TODO).
    (resolve-expansion-vars-with-new-env bind newenv m lno parent-scope inarg)))

;; `x = value`, but not `f(x) = body`
(define (value-binding? bind)
  (and (assignment? bind) (not (function-def? bind))))

;; Get the names that the value of a `let` binding declares or assigns in the scope around the `let`.
;; This leaves out the names in inner scopes, which get their own env: outside of such a scope, the same
;; name can be a global variable.
(define (find-vars-in-let-value e)
  (define (without-inner-scopes e nblocks)
    (define (recur x) (without-inner-scopes x nblocks))
    (define (only-values binds) ; these are outside of the scope that `binds` belong to
      `(block ,@(map (lambda (b) (recur (caddr b))) (filter value-binding? binds))))
    (cond ((or (not (pair? e)) (quoted? e)) e)
          ((eq? (car e) 'hygienic-scope)
           `(hygienic-scope ,(without-inner-scopes (cadr e) (+ nblocks 1)) ,@(cddr e)))
          ((eq? (car e) 'escape)
           (if (= nblocks 0) e `(escape ,(without-inner-scopes (cadr e) (- nblocks 1)))))
          (else
           (case (and (= nblocks 0) (car e))
             ((-> try) '(null))
             ((let) (only-values (let-binds e)))
             ((for) (only-values (for-ranges-list (cadr e))))
             ((generator)
              (only-values (if (eq? (car (caddr e)) 'filter) (cddr (caddr e)) (cddr e))))
             (else  (cons (car e) (map recur (cdr e))))))))
  (let ((e (without-inner-scopes e 0)))
    (append (find-declared-vars-in-expansion e 'local #f)
            (find-assigned-vars-in-expansion e #f))))

;; The bindings are nested scopes: `let a = x, b = y; z; end` is `let a = x; let b = y; z; end; end`. So the
;; value of each binding is outside of the scope of its variable, but in the scope of those before it.
(define (resolve-let e env m lno parent-scope inarg (outermost #f))
  (let ((newenv (new-expansion-env-for e env)))
    (define (add-to-env names env)
      (append (filter (lambda (v) (and (memq (car v) names) (not (assq (car v) env)))) newenv)
              env))
    ;; get the env for the scope that has the given bindings, and then the body, in it
    (define (env-for-rest binds env)
      (cond ((null? binds) newenv)
            ;; If the `let` is the outermost expression, no env around it has the variables that the
            ;; values themselves introduce.
            ((and outermost (value-binding? (car binds)))
             (add-to-env (find-vars-in-let-value (caddr (car binds))) env))
            (else env)))
    (let loop ((binds (let-binds e))
               (env   (env-for-rest (let-binds e) env))
               (out   '()))
      (if (null? binds)
          `(let (block ,@(reverse! out))
             ,(resolve-expansion-vars- (caddr e) env m lno parent-scope inarg))
          (let* ((bind (car binds))
                 (next (env-for-rest (cdr binds) (add-to-env (let-bound-vars bind) env))))
            (loop (cdr binds)
                  next
                  (cons (if (function-def? bind) ; `f(x) = y` is all in the new scope
                            (resolve-expansion-vars-with-new-env bind next m lno parent-scope inarg)
                            (resolve-letlike-assign bind env newenv m lno parent-scope inarg))
                        out)))))))

(define (for-ranges-list ranges)
  (if (eq? (car ranges) 'escape)
    (map (lambda (range) `(escape ,range)) (for-ranges-list (cadr ranges)))
    (if (eq? (car ranges) 'block)
      (cdr ranges)
      (list ranges))))

;; strip the escapes and nested-macro scopes around a keyword symbol
(define (unescape-keyword e)
  (if (and (pair? e) (memq (car e) '(escape hygienic-scope)))
      (unescape-keyword (cadr e))
      e))

;; resolve a `(call ccall name cconv ...)` with `resolve`, keeping the calling
;; convention as a bare keyword; #f if `e` is not such a call
(define (resolve-ccall-cconv e resolve)
  (let ((cconv (and (length> e 3)
                    (eq? (unescape-keyword (cadr e)) 'ccall)
                    (unescape-keyword (cadddr e)))))
    (and (memq cconv '(cdecl stdcall fastcall thiscall llvmcall))
         `(call ccall ,(resolve (caddr e)) ,cconv ,@(map resolve (cddddr e))))))

(define (just-line? ex)
  (and (pair? ex) (eq? (car ex) 'line) (atom? (cadr ex)) (or (atom? (caddr ex)) (nothing? (caddr ex)))))

;; If `e` defines a function, `env` has its variables, and `outerenv` those around it.
(define (resolve-expansion-vars- e env m lno parent-scope inarg (outerenv env))
  (cond ((or (eq? e 'begin) (eq? e 'end) (eq? e 'ccall) (eq? e 'cglobal) (underscore-symbol? e))
         e)
        ((symbol? e)
         (let ((a (assq e env)))
           (if a (cdr a)
               (if m `(globalref ,m ,e)
                   e))))
        ((or (not (pair? e)) (quoted? e))
         e)
        (else
         (case (car e)
           ((ssavalue) e)
           ((escape) (if (null? parent-scope)
              (julia-expand-macroscopes- (cadr e))
              (let* ((scope (car parent-scope))
                     (env (car scope))
                     (m (cadr scope))
                     (parent-scope (cdr parent-scope)))
                (resolve-expansion-vars-with-new-env (cadr e) env m lno parent-scope inarg))))
           ((global)
            `(global
               ,@(map (lambda (arg)
                       (if (assignment? arg)
                           `(= ,(unescape-global-lhs (cadr arg) env m lno parent-scope inarg)
                               ,(resolve-expansion-vars-with-new-env (caddr arg) env m lno parent-scope inarg))
                           (unescape-global-lhs arg env m lno parent-scope inarg)))
                      (cdr e))))
           ((toplevel) ; re-wrap Expr(:toplevel) in the current hygienic-scope(s)
            `(toplevel
               ,@(map (lambda (arg)
                       ;; Minor optimization: A lot of toplevel exprs have just bare line numbers in them.
                       ;; don't bother with the full rewrapping in that case (even though
                       ;; this would be semantically legal) - lowering won't touch them anyways.
                       (if (just-line? arg) arg
                        (let loop ((parent-scope parent-scope) (m m) (lno lno) (arg arg))
                          (let ((wrapped `(hygienic-scope ,arg ,m ,@lno)))
                            (if (null? parent-scope) wrapped
                              (loop (cdr parent-scope) (cadar parent-scope) (caddar parent-scope) wrapped))))))
                        (cdr e))))
           ((using import export meta line inbounds boundscheck loopinfo inline noinline purity) (map unescape e))
           ((macrocall) e) ; invalid syntax anyways, so just act like it's quoted.
           ((symboliclabel) e)
           ((symbolicgoto continue) e)
           ((symbolicblock)
            ;; recursively expand the body of a symbolic block
            `(symbolicblock ,(cadr e) ,(resolve-expansion-vars- (caddr e) env m lno parent-scope inarg)))
           ((break)
            ;; (break), (break label) or (break label value)
            (if (length> e 2)
                `(break ,(cadr e) ,(resolve-expansion-vars-with-new-env (caddr e) env m lno parent-scope inarg))
                e))
           ((struct)
            `(struct ,(cadr e) ,(resolve-expansion-vars- (caddr e) env m lno parent-scope inarg)
                     ,(map (lambda (x)
                            (resolve-struct-field-expansion x env m lno parent-scope inarg))
                           (cadddr e))))

           ((parameters)
            (cons 'parameters
                  (map (lambda (x)
                         ;; `x` by itself after ; means `x=x`
                         (let* ((ux (unescape x))
                                (x (if (and (not inarg) (symbol? ux))
                                       `(kw ,ux ,x)
                                       x)))
                           (resolve-expansion-vars- x env m lno parent-scope #f)))
                       (cdr e))))

           ((->)
            `(-> ,(resolve-in-lhs (tuple-wrap-arrow-sig (cadr e)) env outerenv m lno parent-scope inarg)
                 ,(resolve-expansion-vars-with-new-env (caddr e) env m lno parent-scope inarg)))

           ((= function macro)
             `(,(car e) ,(resolve-in-lhs (cadr e) env outerenv m lno parent-scope inarg)
                        ,@(map (lambda (x)
                                   (resolve-expansion-vars-with-new-env x env m lno parent-scope inarg))
                                 (cddr e))))

           ((kw)
            (cond
             ((not (length> e 2)) e)
             ((and (pair? (cadr e))
                   (eq? (caadr e) '|::|))
              (let* ((type-decl (cadr e)) ;; [argname]::type
                     (argname   (and (length> type-decl 2) (cadr type-decl)))
                     (type      (if argname (caddr type-decl) (cadr type-decl))))
                `(kw (|::|
                      ,@(if argname
                            (list (if inarg
                                      (resolve-expansion-vars- argname env m lno parent-scope inarg)
                                      ;; in keyword arg A=B, don't transform "A"
                                      (unescape argname)))
                            '())
                      ,(resolve-expansion-vars- type env m lno parent-scope inarg))
                     ,(resolve-expansion-vars-with-new-env (caddr e) env m lno parent-scope inarg))))
             (else
              `(kw ,(if inarg
                        (resolve-expansion-vars- (cadr e) env m lno parent-scope inarg)
                        (unescape (cadr e)))
                   ,(resolve-expansion-vars-with-new-env (caddr e) env m lno parent-scope inarg)))))

           ((let) (resolve-let e env m lno parent-scope inarg))
           ((for)
            (let* ((newenv (new-expansion-env-for e env))
                   (body   (resolve-expansion-vars- (caddr e) newenv m lno parent-scope inarg))
                   (expanded-ranges (map (lambda (range)
                      (resolve-letlike-assign range env newenv m lno parent-scope inarg)) (for-ranges-list (cadr e)))))
              (if (length= expanded-ranges 1)
                `(for ,@expanded-ranges ,body))
                `(for (block ,@expanded-ranges) ,body)))
           ((generator)
            (let* ((newenv (new-expansion-env-for e env))
                   (body   (resolve-expansion-vars-with-new-env (cadr e) newenv m lno parent-scope inarg))
                   (filt? (eq? (car (caddr e)) 'filter))
                   (range-exprs (if filt? (cddr (caddr e)) (cddr e)))
                   (filt (if filt? (resolve-expansion-vars- (cadr (caddr e)) newenv m lno parent-scope inarg)))
                   (expanded-ranges (map (lambda (range)
                      (resolve-letlike-assign range env newenv m lno parent-scope inarg)) range-exprs)))
              (if filt?
                `(generator ,body (filter ,filt ,@expanded-ranges))
                `(generator ,body ,@expanded-ranges))))
           ((hygienic-scope) ; TODO: move this lowering to resolve-scopes, instead of reimplementing it here badly
             (let ((parent-scope (cons (list env m lno) parent-scope))
                   (body (cadr e))
                   (m (caddr e))
                   (lno  (cdddr e)))
              (resolve-expansion-vars-with-new-env body '() m lno parent-scope inarg #t)))
           ((tuple)
            (cons (car e)
                  (map (lambda (x)
                         (if (assignment? x)
                             `(= ,(unescape (cadr x))
                                 ,(resolve-expansion-vars-with-new-env (caddr x) env m lno parent-scope inarg))
                             (resolve-expansion-vars-with-new-env x env m lno parent-scope inarg)))
                       (cdr e))))

           ((call)
            (let ((resolve (lambda (x) (resolve-expansion-vars-with-new-env x env m lno parent-scope inarg))))
              (or (resolve-ccall-cconv e resolve)
                  (cons 'call (map resolve (cdr e))))))

           ;; todo: trycatch
           (else
            (cons (car e)
                  (map (lambda (x)
                         (resolve-expansion-vars-with-new-env x env m lno parent-scope inarg))
                       (cdr e))))))))

;; decl-var that also identifies f in f()=...
(define (decl-var* e)
  (if (pair? e)
      (case (car e)
        ((hygienic-scope) '())
        ((escape) '())
        ((call)   (decl-var* (cadr e)))
        ((=)      (decl-var* (cadr e)))
        ((curly)  (decl-var* (cadr e)))
        ((|::|)   (if (length= e 2) '() (decl-var* (cadr e))))
        ((where)  (decl-var* (cadr e)))
        (else     e))
      e))

(define (decl-vars* e)
  (if (and (pair? e) (eq? (car e) 'tuple))
      (apply append (map decl-vars* (cdr e)))
      (list (decl-var* e))))

;; the variables that a binding of `let` introduces for its body and for the bindings after it
(define (let-bound-vars bind)
  (let ((lhs (if (assignment? bind) (cadr bind) bind)))
    (cond ((or (symdecl? lhs) (eventually-call? lhs))
           (list (decl-var* lhs)))
          ((and (pair? lhs) (eq? (car lhs) 'tuple))
           (map decl-var* (lhs-vars lhs)))
          (else '())))) ; for example an escaped assignment

;; count hygienic / escape pairs
;; and fold together a list resulting from applying the function to
;; any block at the same hygienic scope
(define (resume-on-escape lam e nblocks)
  (if (or (not (pair? e)) (quoted? e))
      '()
      (cond ((memq (car e) '(lambda module toplevel))
             '())
            ((eq? (car e) 'hygienic-scope)
             (resume-on-escape lam (cadr e) (+ nblocks 1)))
            ((eq? (car e) 'escape)
             (if (= nblocks 0)
                 (lam (cadr e))
                 (resume-on-escape lam (cadr e) (- nblocks 1))))
            (else
             (foldl (lambda (a l) (append! l (resume-on-escape lam a nblocks)))
                    '()
                    (cdr e))))))

(define (find-declared-vars-in-expansion e decl (outer #t))
  (cond ((or (not (pair? e)) (quoted? e)) '())
        ((eq? (car e) 'escape)  '())
        ((eq? (car e) 'hygienic-scope)
         (resume-on-escape (lambda (e) (find-declared-vars-in-expansion e decl outer)) (cadr e) 0))
        ((eq? (car e) decl)     (map decl-var* (cdr e)))
        ((and (not outer) (function-def? e)) '())
        (else
         (apply append! (map (lambda (x)
                               (find-declared-vars-in-expansion x decl #f))
                             e)))))

(define (find-assigned-vars-in-expansion e (outer #t))
  (cond ((or (not (pair? e)) (quoted? e))  '())
        ((eq? (car e) 'escape)  '())
        ((eq? (car e) 'hygienic-scope)
         (resume-on-escape (lambda (e) (find-assigned-vars-in-expansion e outer)) (cadr e) 0))
        ;; N.B. the `(not outer)` check means function defs not nested in any
        ;; (non-hygienic-scope) expression are missed, and resolved to the
        ;; macro-definition-module global (#32026).
        ((and (not outer) (function-def? e))
         ;; pick up only function name
         (let ((fname (cond ((eq? (car e) '=) (decl-var* (cadr e)))
                            ((eq? (car e) 'function)
                             (cond ((atom? (cadr e))             (cadr e))
                                   ((eq? (car (cadr e)) 'tuple)  #f)
                                   (else                         (decl-var* (cadr e)))))
                            (else #f))))
           (if (symbol? fname)
               (list fname)
               '())))
        ((and (eq? (car e) '=) (not (function-def? e)))
         (append! (filter symbol? (decl-vars* (cadr e)))
                  (find-assigned-vars-in-expansion (caddr e) #f)))
        ((eq? (car e) 'tuple)
         (apply append! (map (lambda (x)
                               (find-assigned-vars-in-expansion (if (assignment? x)
                                                                    (caddr x)
                                                                    x)
                                                                #f))
                             (cdr e))))
        (else
         (apply append! (map (lambda (x)
                               (find-assigned-vars-in-expansion x #f))
                             (cdr e))))))

(define (keywords-introduced-by e)
  (let ((v (pattern-expand1 keywords-introduced-by-patterns e)))
    (if (and (pair? v) (eq? (car v) 'varlist))
        (cdr v)
        '())))

(define (resolve-expansion-vars e m lno)
  ;; expand binding form patterns
  ;; keep track of environment, rename locals to gensyms
  ;; and wrap globals in (globalref module var) for macro's home module
  (resolve-expansion-vars-with-new-env e '() m lno '() #f #t))

(define (julia-expand-quotes e)
  (cond ((not (pair? e)) e)
        ((eq? (car e) 'inert) e)
        ((eq? (car e) 'module) e)
        ((eq? (car e) 'quote)
         (julia-expand-quotes (julia-bq-macro (cadr e))))
        ((not (contains (lambda (e) (and (pair? e) (eq? (car e) 'quote))) (cdr e))) e)
        (else
         (cons (car e) (map julia-expand-quotes (cdr e))))))

(define (julia-expand-macroscopes- e)
  (cond ((not (pair? e)) e)
        ((eq? (car e) 'inert) e)
        ((eq? (car e) 'module) e)
        ((eq? (car e) 'toplevel) e)
        ((eq? (car e) 'hygienic-scope)
         (let ((form (cadr e)) ;; form is the expression returned from expand-macros
               (modu (caddr e)) ;; m is the macro's def module
               (lno  (cdddr e))) ;; lno is (optionally) the line number node
           (resolve-expansion-vars form modu lno)))
        ((eq? (car e) 'call)
         (or (resolve-ccall-cconv e julia-expand-macroscopes-)
             (map julia-expand-macroscopes- e)))
        (else
         (map julia-expand-macroscopes- e))))

;; Check if a symbol is a default-scope label that should not be renamed.
;; `loop-exit` is the default break scope, `loop-cont` is the default continue scope.
;; Anonymous `@label` blocks use `loop-exit` so they participate in the default scope.
(define (default-scope-label? s)
  (and (symbol? s)
       (or (eq? s 'loop-exit)
           (eq? s 'loop-cont))))

;; rename the label of a `break` or `continue`, which may be escaped
(define (rename-exit-label s relabels parent-scope)
  (cond ((and (pair? s) (eq? (car s) 'escape))
         (if (null? parent-scope)
             (rename-exit-label (cadr s) relabels parent-scope)
             (apply rename-exit-label (cadr s) parent-scope)))
        ((or (null? parent-scope) (not (symbol? s))) s)
        (else (get relabels s s))))

(define (rename-symbolic-labels- e relabels parent-scope)
  (cond
   ((or (not (pair? e)) (quoted? e)) e)
   ((eq? (car e) 'hygienic-scope)
    (let ((parent-scope (list relabels parent-scope))
          (body (cadr e))
          (m (caddr e))
          (lno (cdddr e)))
      `(hygienic-scope ,(rename-symbolic-labels- (cadr e) (table) parent-scope) ,m ,@lno)))
   ((and (eq? (car e) 'escape) (not (null? parent-scope)))
    `(escape ,(apply rename-symbolic-labels- (cadr e) parent-scope)))
   ((or (eq? (car e) 'symbolicgoto) (eq? (car e) 'symboliclabel))
    (let* ((s (cadr e))
           (havelabel (if (or (null? parent-scope) (not (symbol? s))) s (get relabels s #f)))
           (newlabel (if havelabel havelabel (named-gensy s))))
      (if (not havelabel) (put! relabels s newlabel))
      `(,(car e) ,newlabel)))
   ((eq? (car e) 'symbolicblock)
    ;; rename label and recurse into body
    ;; Skip renaming for default-scope labels (`_`)
    (let* ((s (cadr e)))
      (if (default-scope-label? s)
          `(symbolicblock ,s ,(rename-symbolic-labels- (caddr e) relabels parent-scope))
          (let* ((havelabel (if (or (null? parent-scope) (not (symbol? s))) s (get relabels s #f)))
                 (newlabel (if havelabel havelabel (named-gensy s))))
            (if (not havelabel)
                (begin (put! relabels s newlabel)
                       ;; `continue s` leaves the block `s#cont` in a loop
                       (put! relabels (symbol (string s "#cont")) (symbol (string newlabel "#cont")))))
            `(symbolicblock ,newlabel ,(rename-symbolic-labels- (caddr e) relabels parent-scope))))))
   ((and (memq (car e) '(break continue)) (pair? (cdr e)))
    `(,(car e) ,(rename-exit-label (cadr e) relabels parent-scope)
      ,@(map (lambda (x) (rename-symbolic-labels- x relabels parent-scope)) (cddr e))))
   (else
    (cons (car e)
          (map (lambda (x) (rename-symbolic-labels- x relabels parent-scope))
               (cdr e))))))

(define (rename-symbolic-labels e)
  (rename-symbolic-labels- e (table) '()))

;; The parser makes the iteration specification `(= x itr)`, but `x in itr` quoted on its own
;; is `(call in x itr)`. Rewrite the call to the assignment where a specification is expected.
(define (iterspec-call-to-assignment e)
  (cond ((atom? e) e)
        ((and (eq? (car e) 'call) (length= e 4) (memq (cadr e) '(in ∈)))
         `(= ,@(cddr e)))
        ((atom? (cdr e)) e)
        ((memq (car e) '(escape hygienic-scope))
         (list* (car e) (iterspec-call-to-assignment (cadr e)) (cddr e)))
        ((eq? (car e) 'block)  ;; several specifications in a `for`
         (cons (car e) (map iterspec-call-to-assignment (cdr e))))
        ((eq? (car e) 'filter) ;; `(filter cond spec...)` in a `generator`
         (list* (car e) (cadr e) (map iterspec-call-to-assignment (cddr e))))
        (else e)))

;; Skip what is still to be expanded, like the arguments of a `macrocall` that is left over
;; from a `macroexpand` with `recursive=false`.
(define (expand-iterspec-calls e)
  (if (or (atom? e) (memq (car e) '(quote inert macrocall module toplevel)))
      e
      (let ((e (cond ((and (eq? (car e) 'for) (length= e 3))
                      `(for ,(iterspec-call-to-assignment (cadr e)) ,(caddr e)))
                     ((and (eq? (car e) 'generator) (length> e 2))
                      (list* (car e) (cadr e) (map iterspec-call-to-assignment (cddr e))))
                     (else e))))
        (cons (car e) (map expand-iterspec-calls (cdr e))))))

;; macro expander entry point

;; TODO: delete this file and fold this operation into resolve-scopes
(define (julia-expand-macroscope e)
  (julia-expand-macroscopes-
   (rename-symbolic-labels
    (expand-iterspec-calls
     (julia-expand-quotes e)))))

(define (julia-bq-macro x)
  (julia-bq-expand x 0))
