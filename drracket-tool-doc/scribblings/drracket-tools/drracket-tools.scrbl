#lang scribble/manual
@(require scribble/eval
          (for-label drracket/check-syntax
                     drracket/get-module-path
                     drracket/find-module-path-completions
                     framework
                     setup/path-to-relative
                     racket
                     racket/phase+space))
@(define syncheck-example-eval (make-base-eval))
@(begin 
   (syncheck-example-eval
    '(require drracket/check-syntax racket/class
              setup/path-to-relative)))
               

@title{DrRacket Tools}
@author{Robert Bruce Findler}

This manual describes portions of DrRacket's functionality
that are exposed via Racket APIs to be used with other editors.

@table-of-contents[]

@section{Accessing Check Syntax Programmatically}

@defmodule[drracket/check-syntax]

@defproc[(show-content [file-or-stx (or/c path-string?
                                          (and/c syntax?
                                                 (λ (x) (path-string? (syntax-source x)))))]
                       [#:fully-expanded? fully-expanded? boolean? #f]
                       [#:namespace namespace (or/c #f namespace?) #f])
         (listof vector?)]{

 This procedure provides a simplified interface to the rest
 of the library, as shown in the example below. The list it
 returns has one vector for each call that would be made to
 the object in @racket[current-annotations]. Each vector's
 first element is a symbol naming a method in
 @racket[syncheck-annotations<%>] and the other elements of
 the vector are the arguments passed to the method.
 (Note that this procedure does not account for the callback
 procedures present in
 @method[syncheck-annotations<%> syncheck:add-arrow/name-dup/pxpy].)

 The @racket[file-or-stx] argument gives the input program
 and @racket[fully-expanded?] indicates if the
 @racket[file-or-stx] argument has already been fully
 expanded (it is ignored if @racket[file-or-stx] is not
 syntax). The @racket[namespace] argument is installed as the
 @racket[current-namespace] or, if @racket[namespace] is
 @racket[#f], then a new namespace is created, using
 @racket[(make-base-namespace)].
 
See @racket[annotations-mixin] for some example code to use the other parts of this library.

Note that the paths in the example below have been replaced via @racket[make-paths-be-module-paths]
in order to make the results be platform independent.

  @interaction[#:eval
               syncheck-example-eval
               
               (define (make-paths-be-module-paths x)
                 (let loop ([x x])
                   (cond
                     [(pair? x) (cons (loop (car x)) (loop (cdr x)))]
                     [(vector? x) (for/vector ([x (in-vector x)])
                                    (loop x))]
                     [(path? x) (path->relative-string/library x)]
                     [else x])))
               
               (let ([example-module
                      '(module m racket (λ (x) x))])
                 (make-paths-be-module-paths
                  (show-content 
                   (read-syntax
                    (build-path (current-directory) "dummy-file.rkt")
                    (open-input-string (format "~s" example-module))))))]

 @history[#:changed "1.2" @list{Added the @racket[#:fully-expanded] and @racket[#:namespace] arguments.}]

}

@defproc[(make-traversal [namespace namespace?]
                         [path (or/c #f path-string?)])
         (values (->* (syntax?)
                      ((-> any/c void?))
                      void?)
                 (-> void?))]{
  This function creates some local state about a traversal of syntax objects
  and returns two functions. The first one should be called with each of the
  (fully expanded) syntax objects that make up a program (there will be only
  one if the program is a module) and then the second one should be called to
  indicate there are no more. 
  
  The optional argument to the first function is ignored.
  It is left there for historical reasons. In the past it
  was called for each sequence
  of binding identifiers encountered in @racket[define-values], @racket[define-syntaxes],
  and @racket[define-values-for-syntax].
  
  During the dynamic extent of the call to the two result functions, the value
  of the @racket[current-annotations] parameter is consulted and various
  methods are invoked in the corresponding object (if any), to indicate
  what has been found in the syntax object. These methods will only be called
  if the syntax objects have source locations.

  The @racket[path] argument indicates a directory whose traversal should operate on.
  When @racket[path] is @racket[#f], it defaults to @racket[(current-directory)].
  Otherwise, the path is simplified via @racket[simple-form-path] before it's used.
}

@defparam[current-annotations ca (or/c #f (is-a?/c syncheck-annotations<%>))]{
  The methods of the value of this parameter are invoked by the functions returned
  from @racket[make-traversal]. 
}

@defparam[current-max-to-send-at-once m (or/c +inf.0 (and/c exact-integer? (>=/c 2)))]{
 No longer used.
}

@definterface[syncheck-annotations<%> ()]{

  Classes implementing this interface are
  acceptors of information about a traversal
  of syntax objects. See @racket[make-traversal].
  
  Do not implement this interface directly, as it
  is liable to change without warning. Instead, use
  the @racket[annotations-mixin] and override
  the methods you're interested in. The
  @racket[annotations-mixin] will keep in sync
  with this interface, providing methods that 
  ignore their arguments or forward them to older
  methods to maintain backwards compatibility.

  @defmethod[(syncheck:find-source-object [stx syntax?]) (or/c #f (not/c #f))]{
    This should return @racket[#f] if the source of this syntax object is
    uninteresting for annotations (if, for example, the only interesting
    annotations are those in the original file and this is a syntax object
    introduced by a macro and thus has a source location from some other file).
    
  Otherwise, it should return some (non-@racket[#f]) value
  that will then be passed to one of the other methods below
  as a @racket[_source-obj] argument. Also, the result of this
  method is used as a key in an @racket[equal?]-based
  @tech[#:doc '(lib "scribblings/reference/reference.scrbl")]{hash},
  so two source objects should refer to the same original source
  if and only if they are @racket[equal?].
  }
  
 @defmethod[(syncheck:add-text-type [source-obj (not/c #f)]
                                    [start exact-nonnegative-integer?]
                                    [end exact-nonnegative-integer?]
                                    [text-type (or/c 'matching-identifiers
                                                     'unused-identifier
                                                     'document-identifier)])
            void?]{
   Called to indicate that the color associated with the text type @racket[text-type]
   should be drawn on the background of the given range in the editor,
   when the mouse moves over it.

   This method is usually called by Check Syntax to add background colors to an
   identifier based on its lexical information. The types @racket['matching-identifiers],
   @racket['unused-identifier] and @racket['document-identifier] correspond to
   the color @racket['drracket:syncheck:matching-identifiers],
   @racket['drracket:syncheck:unused-identifier] and @racket['drracket:syncheck:document-identifier]
   in color scheme specifications, respectively.
   See @secref["color-scheme" #:doc '(lib "scribblings/drracket/drracket.scrbl")].

   See @method[syncheck-annotations<%> syncheck:add-require-open-menu] for information
   about the @racket[start] and @racket[end] arguments.

   @history[#:added "1.8"]
 }
 @defmethod[(syncheck:add-background-color [source-obj (not/c #f)] 
                                           [start exact-nonnegative-integer?]
                                           [end exact-nonnegative-integer?]
                                           [color string?])
            void?]{
   Called to indicate that the color @racket[color] should be drawn on the background of 
   the given range in the editor, when the mouse moves over it.

   This method is not directly called by Check Syntax anymore. Instead see
   @method[syncheck-annotations<%> syncheck:add-text-type].
 }
 @defmethod[(syncheck:add-require-open-menu [source-obj (not/c #f)]
                                            [start exact-nonnegative-integer?]
                                            [end exact-nonnegative-integer?]
                                            [file path-string?])
            void?]{
  Called to indicate that there is a @racket[require] at the location from
  @racket[start] to @racket[end], and that it corresponds to @racket[file].

  The @racket[start] and @racket[end] coordinates typically
  come from a syntax object in the file that was processed
  (although they can be completely synthesized by macros in
  some situations). The @racket[start] coordinate is one less
  than that syntax object's @racket[syntax-position] field,
  and the @racket[end] is the @racket[start] plus that
  syntax-object's @racket[syntax-span] field. Thus, it is always
  the case that @racket[(<= start end)] is true. In some situations,
  it may be that @racket[start] can equal @racket[end].

  Check Syntax adds a popup menu.
 }

 @defmethod[(syncheck:add-docs-menu [source-obj (not/c #f)]
                                    [start exact-nonnegative-integer?]
                                    [end exact-nonnegative-integer?]
                                    [id symbol?]
                                    [label any/c]
                                    [definition-tag definition-tag?]
                                    [path any/c]
                                    [tag any/c])
            void?]{
   Called to indicate that there is something that has documentation between the range
   @racket[start] and @racket[end]. The documented identifier's name is given by @racket[id]
   and the docs are found in the html file @racket[path] at the html tag @racket[tag].
   The @racket[definition-tag] argument matches the documented definition.
   The @racket[label] argument describes the binding for use in the menu item (although it may
   be longer than 200 characters).

   See @method[syncheck-annotations<%> syncheck:add-require-open-menu] for information
   about the coordinates @racket[start] and @racket[end].
 }
                  
 @defmethod[(syncheck:add-id-set [all-ids (listof (list/c (not/c #f) 
                                                          exact-nonnegative-integer?
                                                          exact-nonnegative-integer?))]
                                 [new-name-interferes? (-> symbol boolean?)])
            void?]{This method is no longer called by Check Syntax. It is here
                   for backwards compatibility only. The information it provided
                   must now be synthesized from the information supplied to
                   @method[syncheck-annotations<%> syncheck:add-arrow/name-dup/pxpy].}
           
 @defmethod[(syncheck:add-arrow [start-source-obj (not/c #f)]
                                [start-left exact-nonnegative-integer?]
                                [start-right exact-nonnegative-integer?]
                                [end-source-obj (not/c #f)]
                                [end-left exact-nonnegative-integer?]
                                [end-right exact-nonnegative-integer?]
                                [actual? boolean?]
                                [phase-level (or/c exact-nonnegative-integer? #f)])
            void?]{
    This function is not called directly anymore by Check Syntax. Instead
    @method[syncheck-annotations<%> syncheck:add-arrow/name-dup/pxpy] is.
    
    This method is invoked by the default implementation of 
    @racket[_syncheck:add-arrow/name-dup] in 
    @racket[annotations-mixin].

   See @method[syncheck-annotations<%> syncheck:add-require-open-menu] for information
   about the coordinates; @racket[start-left] and @racket[start-right] are a pair
   like @method[syncheck-annotations<%> syncheck:add-require-open-menu]'s @racket[_start]
   and @racket[_end], as are @racket[end-left] and @racket[end-right].

 }
 @defmethod[(syncheck:add-arrow/name-dup [start-source-obj (not/c #f)]
                                         [start-left exact-nonnegative-integer?]
                                         [start-right exact-nonnegative-integer?]
                                         [end-source-obj (not/c #f)]
                                         [end-left exact-nonnegative-integer?]
                                         [end-right exact-nonnegative-integer?]
                                         [actual? boolean?]
                                         [phase-level (or/c exact-nonnegative-integer? #f)]
                                         [require-arrow? boolean?]
                                         [name-dup? (-> string? boolean?)])
            void?]{
    This function is not called directly anymore by Check Syntax. Instead
    @method[syncheck-annotations<%> syncheck:add-arrow/name-dup/pxpy] is.

    The default implementation of @method[syncheck-annotations<%> syncheck:add-arrow/name-dup/pxpy]
    discards the @racket[_start-px] @racket[_start-py] @racket[_end-px] @racket[_end-py]
    arguments and calls this method.

   See @method[syncheck-annotations<%> syncheck:add-require-open-menu] for information
   about the coordinates; @racket[start-left] and @racket[start-right] are a pair
   like @method[syncheck-annotations<%> syncheck:add-require-open-menu]'s @racket[_start]
   and @racket[_end], as are @racket[end-left] and @racket[end-right].
 }
 @defmethod[(syncheck:add-arrow/name-dup/pxpy [start-source-obj (not/c #f)]
                                              [start-left exact-nonnegative-integer?]
                                              [start-right exact-nonnegative-integer?]
                                              [start-px (real-in 0 1)]
                                              [start-py (real-in 0 1)]
                                              [end-source-obj (not/c #f)]
                                              [end-left exact-nonnegative-integer?]
                                              [end-right exact-nonnegative-integer?]
                                              [end-px (real-in 0 1)]
                                              [end-py (real-in 0 1)]
                                              [actual? boolean?]
                                              [phase-level (or/c exact-nonnegative-integer? #f)]
                                              [require-arrow (or/c boolean? 'module-lang)]
                                              [name-dup? (-> string? boolean?)])
            void?]{
   Called to indicate that there should be an arrow between the locations described by the first 
   ten arguments. The @racket[start-px] and @racket[start-py] indicate how far along the diagonal
   between the upper-left coordinate of the editor position @racket[start-left] and the bottom-right
   of the editor position @racket[start-right] to draw the foot of the arrow. The @racket[end-px]
   and @racket[end-py] indicate the same things for the head of the arrow.
   
   The @racket[phase-level] argument indicates the phase of the binding and the 
   @racket[actual?] argument indicates if the binding is a real one, or a predicted one from
   a syntax template (predicted bindings are drawn with question marks in Check Syntax). 
   
   The @racket[require-arrow] argument indicates if this arrow points from
   an imported identifier to its corresponding @racket[require]. Any true value means
   that it points to an import via @racket[require]; @racket[#t] means it was a normal
   @racket[require] and @racket['module-lang] means it comes from the implicit require
   that a module language provides.
   
   The @racket[name-dup?] predicate returns @racket[#t]
   in case that this variable (either the start or end), when replaced with the given string, would
   shadow some other binding (or otherwise interfere with the binding structure of the program at
   the time the program was expanded).

   See @method[syncheck-annotations<%> syncheck:add-require-open-menu] for information
   about the coordinates; @racket[start-left] and @racket[start-right] are a pair
   like @method[syncheck-annotations<%> syncheck:add-require-open-menu]'s @racket[_start]
   and @racket[_end], as are @racket[end-left] and @racket[end-right].

   @history[#:changed "1.1" @list{Changed @racket[require-arrow] to sometimes
               be @racket['module-lang].}]
   
 }
 @defmethod[(syncheck:add-tail-arrow [from-source-obj (not/c #f)]
                                     [from-pos exact-nonnegative-integer?]
                                     [to-source-obj (not/c #f)]
                                     [to-pos exact-nonnegative-integer?])
            void?]{
   Called to indicate that there are two expressions, beginning at 
   @racket[from-pos] and @racket[to-pos]
   that are in tail position with respect to each other.
 }
 @defmethod[(syncheck:add-mouse-over-status [source-obj (not/c #f)]
                                            [start exact-nonnegative-integer?]
                                            [end exact-nonnegative-integer?]
                                            [str string?])
            void?]{
   Called to indicate that the message in @racket[str] should be shown when the mouse 
  passes over a position in the given range between @racket[start] and @racket[end].

  See @method[syncheck-annotations<%> syncheck:add-require-open-menu] for information
  about the coordinates @racket[start] and @racket[end].
 }

 @defmethod[(syncheck:add-prefixed-require-reference
             [req-src (not/c #f)]
             [req-pos-left exact-nonnegative-integer?]
             [req-pos-right exact-nonnegative-integer?]
             [prefix symbol?]
             [prefix-src any/c]
             [prefix-left (or/c #f exact-nonnegative-integer?)]
             [prefix-right (or/c #f exact-nonnegative-integer?)])
           void?]{
  This method is called for each @racket[require] in the program that
  has a @racket[_prefix] or @racket[_prefix-all-except] around it in
  fully expanded form (i.e., it seems to come from a @racket[prefix-in]
  or a similar form).

  The method is passed the location of the @racket[require]
  in the original program, as well as the prefix (as a symbol)
  and the source locations of the prefix (if they are
  available).

  See @method[syncheck-annotations<%> syncheck:add-require-open-menu] for information
  about the coordinates; @racket[req-pos-left] and @racket[req-pos-right] are a pair
   like @method[syncheck-annotations<%> syncheck:add-require-open-menu]'s @racket[_start]
   and @racket[_end], as are @racket[prefix-left] and @racket[prefix-right].

 }

 @defmethod[(syncheck:add-unused-require
             [req-src (not/c #f)]
             [start exact-nonnegative-integer?]
             [end exact-nonnegative-integer?])
            void?]{
  This method is called for each @racket[require] that Check Syntax
  determines to be unused. The method is passed the location of the
  name of the required module in the original program.

  See @method[syncheck-annotations<%> syncheck:add-require-open-menu] for information
  about the coordinates @racket[start] and @racket[end].
 }
                  
 @defmethod[(syncheck:add-jump-to-definition [source-obj (not/c #f)] 
                                             [start exact-nonnegative-integer?]
                                             [end exact-nonnegative-integer?]
                                             [id any/c]
                                             [filename path-string?]
                                             [submods (listof symbol?)])
            void?]{

  This function is not called directly anymore by Check Syntax. Instead
  @method[syncheck-annotations<%> syncheck:add-jump-to-definition/phase-level+space] is.

  The default implementation of @method[syncheck-annotations<%> syncheck:add-jump-to-definition/phase-level+space]
  discards the @racket[_phase-level] argument and calls this method.
}

 @defmethod[(syncheck:add-jump-to-definition/phase-level+space [source-obj (not/c #f)]
                                                               [start exact-nonnegative-integer?]
                                                               [end exact-nonnegative-integer?]
                                                               [id any/c]
                                                               [filename path-string?]
                                                               [submods (listof symbol?)]
                                                               [phase-level+space phase+space-shift?])
            void?]{

   Called to indicate that there is some identifier at the given location (named @racket[id]) that
   is defined in the @racket[submods] of the file @racket[filename] (where an empty list in
   @racket[submods] means that the identifier is defined at the top-level module), at the
  @tech[#:doc '(lib "scribblings/reference/reference.scrbl")]{phase level} @racket[phase-level].

   See @method[syncheck-annotations<%> syncheck:add-require-open-menu] for information
   about the coordinates @racket[start] and @racket[end].

  @history[#:added "1.2"]
}
                  
 @defmethod[(syncheck:add-definition-target [source-obj (not/c #f)]
                                            [start exact-nonnegative-integer?]
                                            [finish exact-nonnegative-integer?]
                                            [id symbol?]
                                            [mods (listof symbol?)])
            void?]{
  This function is not called directly anymore by Check Syntax. Instead
  @method[syncheck-annotations<%> syncheck:add-definition-target/phase-level+space] is.

  The default implementation of @method[syncheck-annotations<%> syncheck:add-definition-target/phase-level+space]
  discards the @racket[_phase-level] argument and calls this method.

 }
 @defmethod[(syncheck:add-definition-target/phase-level+space [source-obj (not/c #f)]
                                                              [start exact-nonnegative-integer?]
                                                              [finish exact-nonnegative-integer?]
                                                              [id symbol?]
                                                              [mods (listof symbol?)]
                                                              [phase-level phase+space-shift?])
            void?]{
  Called to indicate a top-level definition at the location spanned by @racket[start]
  and @racket[finish]. The @racket[id] argument is the name of the defined variable
  and the @racket[mods] are the submodules enclosing the definition, which will be empty
  if the definition is in the top-level module. The @racket[phase-level] argument indicates the
  @tech[#:doc '(lib "scribblings/reference/reference.scrbl")]{phase level}.

  See @method[syncheck-annotations<%> syncheck:add-require-open-menu] for information
  about the coordinates @racket[start] and @racket[end].

  @history[#:added "1.2"]
  }

 @defmethod[(syncheck:unused-binders [binders (set/c (list/c (not/c #f)
                                                             exact-nonnegative-integer?
                                                             exact-nonnegative-integer?))])
            void?]{

  Called to indicate that there are some binders with no
  references in @racket[source-obj] at the location spanned
  the two integers in the lists. If the binder appears only
  once in the source program, then the argument set will just
  be a singleton. If there are multiple occurrences of the
  same binder (all with no references), then the set will
  contain one element for each occurrence of the binder.

  @history[#:added "1.6"]
 }

 @defmethod[(syncheck:unused-binder [source-obj (not/c #f)]
                                    [left exact-nonnegative-integer?]
                                    [right exact-nonnegative-integer?])
            void?]{
  Called to indicate that there is a binder with no
  references in @racket[source-obj] at the location spanned by
  @racket[left] and @racket[right].

  This method is not called directly anymore; if @method[syncheck-annotations<%> syncheck:unused-binders]
  is not supplied, then the default implementation calls this method for each
  of the elements of its argument set.

  @history[#:added "1.4"
           #:changed "1.6" @list{Superseded by @method[syncheck-annotations<%> syncheck:unused-binders]}]
 }

 @defmethod[(syncheck:color-range [source-obj (not/c #f)]
                                  [start exact-nonnegative-integer?]
                                  [end exact-nonnegative-integer?]
                                  [style-name any/c])
            void?]{
   Called to indicate that the given location should be colored according to the
   style @racket[style-name].

  See @method[syncheck-annotations<%> syncheck:add-require-open-menu] for information
  about the coordinates @racket[start] and @racket[end].

 }
 @defmethod[(syncheck:add-rename-menu [id symbol?]
                                      [all-ids (listof (list/c (not/c #f) 
                                                               exact-nonnegative-integer?
                                                               exact-nonnegative-integer?))]
                                      [new-name-interferes? (-> symbol boolean?)])
            void?]{
    This method is listed only for backwards compatibility. It is not called
    by Check Syntax anymore.
  }
}

@defmixin[annotations-mixin () (syncheck-annotations<%>)]{
  Supplies all of the methods in @racket[syncheck-annotations<%>]
  with default behavior. Be sure to use this mixin to future-proof
  your code and then override the methods you're interested in.
  
  By default:
  @itemlist[@item{The @method[syncheck-annotations<%> syncheck:find-source-object] 
                      method ignores its arguments and returns @racket[#f];}
            @item{the @method[syncheck-annotations<%> syncheck:add-arrow/name-dup] method drops the
                      @racket[_require-arrow?] and @racket[_name-dup?] arguments and calls
                      @method[syncheck-annotations<%> syncheck:add-arrow];}
            @item{the @method[syncheck-annotations<%> syncheck:add-arrow/name-dup/pxpy]
                      method drops the @racket[_from-px], @racket[_from-py], @racket[_to-px],
                      and @racket[_to-py] arguments and calls
                      @method[syncheck-annotations<%> syncheck:add-arrow/name-dup]; and}
            @item{all of the other methods ignore their arguments and return @racket[(void)].}]
    
  Here is an example showing how use this library to extract all
  of the arrows that Check Syntax would draw from various
  expressions. One subtle point: arrows are only included when
  the corresponding identifiers are @racket[syntax-original?];
  the code below manages this by copying the properties from
  an identifier that is @racket[syntax-original?] in the
  call to @racket[datum->syntax].
  @interaction[#:eval
               syncheck-example-eval
               (define arrows-collector%
                 (class (annotations-mixin object%)
                   (super-new)
                   (define/override (syncheck:find-source-object stx)
                     stx)
                   (define/override (syncheck:add-arrow/name-dup/pxpy
                                     start-source-obj start-left start-right start-px start-py
                                     end-source-obj end-left end-right end-px end-py
                                     actual? phase-level require-arrow? name-dup?)
                     (set! arrows
                           (cons (list start-source-obj end-source-obj)
                                 arrows)))
                   (define arrows '())
                   (define/public (get-collected-arrows) arrows)))
               (define (arrows form)
                 (define base-namespace (make-base-namespace))
                 (define-values (add-syntax done)
                   (make-traversal base-namespace #f))
                 (define collector (new arrows-collector%))
                 (parameterize ([current-annotations collector]
                                [current-namespace base-namespace])
                   (add-syntax (expand form))
                   (done))
                 (send collector get-collected-arrows))
               (define (make-id name pos orig?)
                 (datum->syntax
                  #f
                  name
                  (list #f #f #f pos (string-length (symbol->string name)))
                  (and orig? #'is-orig)))
               (arrows `(λ (,(make-id 'x 1 #t)) ,(make-id 'x 2 #t)))
               (arrows `(λ (x) x))
               (arrows `(λ (,(make-id 'x 1 #f)) ,(make-id 'x 2 #t)))
               (arrows `(λ (,(make-id 'x 1 #t)) x))]
}

@(define-syntax-rule 
   (syncheck-method-id x ...)
   (begin @defidform[x]{
 Bound to an identifier created with
 @racket[define-local-member-name]
 that is used as the @method[syncheck-annotations<%> x] method
 of @racket[syncheck-annotations<%>].} ...))
@syncheck-method-id[syncheck:find-source-object
                    syncheck:add-text-type
                    syncheck:add-background-color
                    syncheck:add-require-open-menu
                    syncheck:add-docs-menu
                    syncheck:add-rename-menu
                    syncheck:add-arrow
                    syncheck:add-arrow/name-dup
                    syncheck:add-arrow/name-dup/pxpy
                    syncheck:add-tail-arrow
                    syncheck:add-mouse-over-status
                    syncheck:add-jump-to-definition
                    syncheck:add-jump-to-definition/phase-level+space
                    syncheck:add-definition-target
                    syncheck:add-definition-target/phase-level+space
                    syncheck:unused-binder
                    syncheck:add-id-set 
                    syncheck:color-range
                    syncheck:add-prefixed-require-reference
                    syncheck:add-unused-require]

@section{Module Browser}

@defmodule[drracket/module-browser]

@defproc[(module-browser [path path-string?]) void?]{
  Opens a window containing the module browser for @racket[path].
}

@section{Module Path Selection}

DrRacket provides two APIs for prompting the user to select a module path. 
One that uses the @racketmodname[racket/gui]
library with a dialog box and one, lower-level, for use with another UI that
provides just the information needed for completions.

@subsection{GUI Module Path Selection}

@defmodule[drracket/get-module-path]{}

@defproc[(get-module-path-from-user
          [#:init init string? ""]
          [#:pref pref (or/c symbol? #f) #f]
          [#:dir? dir? boolean? #f]
          [#:current-directory current-directory (or/c path-string? #f)])
         (if dir?
             (or/c (listof path?) #f)
             (or/c path? #f))]{
   Opens a dialog box that facilitates choosing a path in the file system 
   accessible via a module. 
   
   The user types a partial require path into the dialog and is shown 
   completions of the require path and which paths they correspond to.
   (The initial content of the field where the user types is @racket[init].)
   Selecting one of the completions causes this function to return with the path of the
   selected one. If the @racket[dir?] argument is @racket[#t], then
   the require path might not be complete, in which case the result is
   a list of directory paths corresponding to the directories where
   the partial require paths points. If the result is @racket[#f],
   then the user canceled the dialog.
   
   The dialog also has an optional field where the path to some different
   racket binary than the one currently running. If that is filled
   in, then the dialog shows completions corresponding to how @racket[require]
   would behave in that other racket binary. When that text field is edited,
   the @racket[pref] is used with @racket[preferences:set] and 
   @racket[preferences:get] to record
   its value so it persists across calls to @racket[get-module-path-from-user].
}
@subsection{Module Path Selection Completion Computation}

@defmodule[drracket/find-module-path-completions]{}

@defproc[(find-module-path-completions [dir path-string?])
         (-> string? (listof (list/c string? path?)))]{
  This is the completion computing function for @racket[get-module-path-from-user].
                                                
  The @racket[dir] argument specifies a directory for relative require paths.
  
  The result is a function that closes over some local state that is used
  to cache information to speed up repeated queries. (This cache should not
  be used across interactions with the user as it captures details about
  the current file system's directory and file layout.)
  
  The result function's argument is the string the user has typed and the
  the result function's result is a new set of completions. Each element
  of the list corresponds to a completion. The @racket[string?] portion
  of each element is the complete require and the @racket[path?]
  portion is the path it matches in the filesystem. The @racket[get-module-path-from-user]
  function shows the strings to the user and uses the paths to decide
  how to handle ``return'' keystrokes (and clicking on the ``OK'' button). 
  If the path is a directory, then a ``return'' keystroke with descend into
  that directory (replacing the place where the user typed with the 
  string portion of that element). If the path is not a directory, then return
  closes the dialog and returns the path.
  
  Use @racket[path->relative-string/library] to turn the paths into strings 
  to show the user as potential completions.
}

@defproc[(find-module-path-completions/explicit-cache
          [str string?]
          [dir path-string?]
          [#:pkg-dirs-cache pkg-dirs-cache (box/c (or/c #f pkg-dirs-info/c))]
          [#:alternate-racket alternate-racket
                              (or/c #f 
                                    path-string?
                                    (list/c 
                                     current-library-collection-links-info/c 
                                     current-library-collection-paths-info/c
                                     pkg-dirs-info/c))
                              #f])
         (listof (list/c string? path?))]{
  This is a version of @racket[find-module-path-completions] that explicates
  the @racket[pkg-dirs-cache] argument and supports using a different racket
  binary (as discussed in @racket[get-module-path-from-user]).
  
  The @racket[pkg-dirs-cache] argument should initially be @racket[(box #f)];
  it is filled in with the cached information and then the filled in box can
  be used on subsequent calls.
  
  Use @racket[alternate-racket-clcl/clcp] to get the values for the @racket[alternate-racket]
  argument in the case that an alternate racket is used. Pass @racket[#f] for the current
  racket.
}

@defproc[(alternate-racket-clcl/clcp [alternate-racket path-string?]
                                     [pkg-dirs-cache (box/c (or/c #f pkg-dirs-info/c))])
         (values current-library-collection-links-info/c 
                 current-library-collection-paths-info/c
                 pkg-dirs-info/c)]{
  Computes the information needed for completions by calling out to
  the external racket binary @racket[alternate-racket]. Use the same
  @racket[pkg-dirs-cache] argument as with @racket[find-module-path-completions/explicit-cache].
}

@defthing[current-library-collection-links-info/c contract?]{
  A contract specifying what information used by this library relevant
  to the current library links.
}
@defthing[current-library-collection-paths-info/c contract?]{
  A contract specifying what information used by this library relevant
  to the current library collections.
}
@defthing[pkg-dirs-info/c contract?]{
  A contract specifying what information used by this library relevant
  to the pkg directories.
}

@(close-eval syncheck-example-eval)
