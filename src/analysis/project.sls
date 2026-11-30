(library (analysis project)
  (export
    ;; layouts
    compute-project-layout project-layout? project-layout-config project-layout-root
    project-layout-source project-layout-library-directories project-layout-library-extensions
    project-layout-library-files project-layout-ambiguous project-layout-notes
    project-layout-stamps project-layout-absent project-layout-current? project-layout-same?
    project-layout-same-for-analysis?
    layout-source layout-source-set
    ;; library files
    library-file? library-file-path library-file-name library-file-root library-file-start
    library-file-end
    ;; the files of a project
    project-layout-source-files project-layout-projects project-includes? project-source-files
    ;; reporting
    library-candidates unresolved-import-note project-layout->json project-layout->lines)
  (import (chezscheme) (analysis config) (analysis reader) (analysis path)
          (analysis posix) (analysis text))

  (define-enumeration layout-source (explicit akku inferred) layout-source-set)

  ;; root is #f when the path does not end in the name, so Chez can never
  ;; find the file under that name.
  (define-record-type library-file
    (nongenerative) (sealed #t)
    (fields path name root start end))

  ;; The library headers of one file, kept with the stamp they were read at,
  ;; so a later computation reads only the files that changed.
  (define-record-type reading
    (nongenerative) (sealed #t)
    (fields path stamp headers))

  (define-record-type header
    (nongenerative) (sealed #t)
    (fields name start end))

  (define-record-type project-layout
    (nongenerative) (sealed #t)
    (fields config source library-directories library-extensions library-files ambiguous notes
            stamps absent readings source-files projects))

  (define (project-layout-root layout) (config-root (project-layout-config layout)))

  (define akku-directory ".akku/lib")

  ;; Without .git or .cz the project is a directory the user happens
  ;; to be in, which may be a home directory.
  (define fallback-entry-limit 20000)

  (define (in-directory dir name)
    (if (string=? dir "/") (string-append "/" name) (string-append dir "/" name)))

  (define (string-suffix? suffix s)
    (let ([n (string-length suffix)] [m (string-length s)])
      (and (fx<= n m) (string=? suffix (substring s (fx- m n) m)))))

  (define (library-path name)
    (fold-left (lambda (acc part) (string-append acc "/" part)) (car name) (cdr name)))

  (define (inside? path dir) (and (path-relative-to path dir) #t))

  (define (read-bytes path)
    (let ([bv (call-with-port (open-file-input-port path) get-bytevector-all)])
      (if (eof-object? bv) (make-bytevector 0) bv)))

  (define (condition-text c)
    (if (and (condition? c) (message-condition? c)) (condition-message c) (format "~s" c)))

  (define (read-headers path)
    (let ([c (read-cst (make-text (decode-source-bytes (read-bytes path)))
               (make-reader-mode (syntax-mode r6rs) (fold-mode no-fold)))])
      (filter values
        (map (lambda (f)
               (let ([h (cst-library-header c (top-level-form-node f))])
                 (and h
                      (let ([x (library-header-name-node h)])
                        (make-header (library-header-name h)
                          (if (token? x) (token-start x) (node-start x))
                          (if (token? x) (token-end x) (node-end x)))))))
             (vector->list (cst-top-level-forms c))))))

  ;; The inverse of Chez's search: a file found under ROOT/a/b/c.EXT names
  ;; (a b c), so a file whose path, less one of the extensions, ends in its
  ;; header's name has the rest of the path as its root, and any other file
  ;; cannot be found by name at all.
  (define (library-root path name extensions)
    (let ([tail (string-append "/" (library-path name))])
      (let loop ([extensions extensions])
        (cond
          [(null? extensions) #f]
          [(and (string-suffix? (car extensions) path)
                (let ([stem (substring path 0 (fx- (string-length path) (string-length (car extensions))))])
                  (and (string-suffix? tail stem)
                       (let ([root (substring stem 0 (fx- (string-length stem) (string-length tail)))])
                         (if (string=? root "") "/" root)))))]
          [else (loop (cdr extensions))]))))

  (define (library-file<? a b)
    (or (string<? (library-file-path a) (library-file-path b))
        (and (string=? (library-file-path a) (library-file-path b))
             (fx< (library-file-start a) (library-file-start b)))))

  (define (enclosing-repository dir)
    (let loop ([dir dir])
      (cond
        [(file-exists? (in-directory dir ".git")) dir]
        [(string=? dir "/") #f]
        [else (loop (path-parent dir))])))

  ;; The layout walk, the language server's index and the tools that list a
  ;; project's files all decide which paths belong to a project by
  ;; scope-entry, so they agree.

  (define-record-type ignore-rule
    (nongenerative) (sealed #t)
    (fields base components negated? directory-only?))

  (define (read-lines file)
    (guard (c [(i/o-error? c) '()])
      (call-with-input-file file
        (lambda (in)
          (let loop ([lines '()])
            (let ([line (get-line in)])
              (if (eof-object? line) (reverse lines) (loop (cons line lines)))))))))

  (define (string-index s c)
    (let loop ([i 0])
      (cond
        [(fx= i (string-length s)) #f]
        [(char=? (string-ref s i) c) i]
        [else (loop (fx+ i 1))])))

  ;; git drops trailing spaces unless the last is escaped.
  (define (trim-ignore-line line)
    (let loop ([end (string-length line)])
      (cond
        [(and (fx> end 0) (char=? (string-ref line (fx- end 1)) #\return)) (loop (fx- end 1))]
        [(and (fx> end 0) (char=? (string-ref line (fx- end 1)) #\space)
              (not (and (fx> end 1) (char=? (string-ref line (fx- end 2)) #\\))))
         (loop (fx- end 1))]
        [else (substring line 0 end)])))

  ;; A pattern with a slash before its end is relative to the directory of
  ;; its file; one without matches a name at any depth below it.
  (define (line->ignore-rule base line)
    (let* ([line (trim-ignore-line line)]
           [negated? (and (fx> (string-length line) 0) (char=? (string-ref line 0) #\!))]
           [line (if negated? (substring line 1 (string-length line)) line)]
           [line (if (and (fx> (string-length line) 1) (char=? (string-ref line 0) #\\)
                          (memv (string-ref line 1) '(#\# #\!)))
                     (substring line 1 (string-length line))
                     line)]
           [n (string-length line)]
           [directory-only? (and (fx> n 0) (char=? (string-ref line (fx- n 1)) #\/))]
           [line (if directory-only? (substring line 0 (fx- n 1)) line)]
           [parts (path-components line)])
      (and (pair? parts)
           (make-ignore-rule base (if (string-index line #\/) parts (cons "**" parts)) negated? directory-only?))))

  ;; A .gitignore created later changes its directory's stamp, which the
  ;; caller keeps; the files outside the project are noted when absent too.
  (define (read-ignore-file file base note-stamp! note-absent?)
    (let ([stamp (path-stamp file)])
      (when (or stamp note-absent?) (note-stamp! file stamp))
      (if (and stamp (file-regular? file))
          (filter values
            (map (lambda (line)
                   (and (not (string=? line "")) (not (char=? (string-ref line 0) #\#))
                        (line->ignore-rule base line)))
                 (read-lines file)))
          '())))

  (define (class-match pattern i c)
    (let* ([n (string-length pattern)]
           [negated? (and (fx< i n) (memv (string-ref pattern i) '(#\! #\^)))]
           [start (if negated? (fx+ i 1) i)])
      (let loop ([j start] [found? #f])
        (cond
          [(fx>= j n) (values #f #f)]
          [(and (char=? (string-ref pattern j) #\]) (fx> j start))
           (values (if negated? (not found?) found?) (fx+ j 1))]
          [(and (fx< (fx+ j 2) n) (char=? (string-ref pattern (fx+ j 1)) #\-)
                (not (char=? (string-ref pattern (fx+ j 2)) #\])))
           (loop (fx+ j 3) (or found? (char<=? (string-ref pattern j) c (string-ref pattern (fx+ j 2)))))]
          [else (loop (fx+ j 1) (or found? (char=? (string-ref pattern j) c)))]))))

  (define (name-match? pattern name)
    (let ([n (string-length pattern)] [m (string-length name)])
      (let loop ([i 0] [j 0])
        (cond
          [(fx= i n) (fx= j m)]
          [(char=? (string-ref pattern i) #\*)
           (let try ([k j]) (or (loop (fx+ i 1) k) (and (fx< k m) (try (fx+ k 1)))))]
          [(fx= j m) #f]
          [(char=? (string-ref pattern i) #\?) (loop (fx+ i 1) (fx+ j 1))]
          [(char=? (string-ref pattern i) #\[)
           (let-values ([(ok? next) (class-match pattern (fx+ i 1) (string-ref name j))])
             (if next
                 (and ok? (loop next (fx+ j 1)))
                 (and (char=? (string-ref name j) #\[) (loop (fx+ i 1) (fx+ j 1)))))]
          [(and (char=? (string-ref pattern i) #\\) (fx< (fx+ i 1) n))
           (and (char=? (string-ref pattern (fx+ i 1)) (string-ref name j)) (loop (fx+ i 2) (fx+ j 1)))]
          [else (and (char=? (string-ref pattern i) (string-ref name j)) (loop (fx+ i 1) (fx+ j 1)))]))))

  ;; A trailing ** matches what is inside a directory, not the directory.
  (define (components-match? patterns names)
    (cond
      [(null? patterns) (null? names)]
      [(and (string=? (car patterns) "**") (null? (cdr patterns))) (pair? names)]
      [(string=? (car patterns) "**")
       (or (components-match? (cdr patterns) names)
           (and (pair? names) (components-match? patterns (cdr names))))]
      [(null? names) #f]
      [else (and (name-match? (car patterns) (car names)) (components-match? (cdr patterns) (cdr names)))]))

  ;; Both paths are built from the walk's own directory names, so a prefix
  ;; test is enough.
  (define (names-below path base)
    (let ([n (string-length base)])
      (if (string=? base "/")
          (path-components path)
          (and (fx> (string-length path) (fx+ n 1)) (string=? (substring path 0 n) base)
               (char=? (string-ref path n) #\/)
               (path-components (substring path (fx+ n 1) (string-length path)))))))

  ;; The last rule that matches decides, as in git.
  (define (ignored? rules path directory?)
    (let loop ([rules rules] [ignored #f])
      (if (null? rules)
          ignored
          (let* ([r (car rules)]
                 [names (and (or directory? (not (ignore-rule-directory-only? r)))
                             (names-below path (ignore-rule-base r)))])
            (loop (cdr rules)
              (if (and names (components-match? (ignore-rule-components r) names))
                  (not (ignore-rule-negated? r))
                  ignored))))))

  (define (expand-home path)
    (let ([home (getenv "HOME")])
      (if (and home (fx> (string-length path) 1) (string=? (substring path 0 2) "~/"))
          (string-append home (substring path 1 (string-length path)))
          path)))

  (define (git-configuration-home)
    (let ([xdg (getenv "XDG_CONFIG_HOME")] [home (getenv "HOME")])
      (cond
        [(and xdg (not (string=? xdg ""))) xdg]
        [home (in-directory home ".config")]
        [else #f])))

  (define (string-trim s)
    (let loop ([start 0] [end (string-length s)])
      (cond
        [(and (fx< start end) (char-whitespace? (string-ref s start))) (loop (fx+ start 1) end)]
        [(and (fx< start end) (char-whitespace? (string-ref s (fx- end 1)))) (loop start (fx- end 1))]
        [else (substring s start end)])))

  (define (excludes-file-setting file)
    (let loop ([lines (read-lines file)] [section #f] [found #f])
      (if (null? lines)
          found
          (let* ([line (string-trim (car lines))] [equals (string-index line #\=)])
            (cond
              [(and (fx> (string-length line) 0) (char=? (string-ref line 0) #\[))
               (loop (cdr lines) (string-downcase line) found)]
              [(and (equal? section "[core]") equals
                    (string=? (string-downcase (string-trim (substring line 0 equals))) "excludesfile"))
               (loop (cdr lines) section
                 (expand-home (string-trim (substring line (fx+ equals 1) (string-length line)))))]
              [else (loop (cdr lines) section found)])))))

  ;; git reads the user's two configuration files in this order, the later
  ;; setting winning; included files are not followed.
  (define (global-ignore-file note-stamp!)
    (let* ([config-home (git-configuration-home)] [home (getenv "HOME")]
           [files (filter values (list (and config-home (in-directory config-home "git/config"))
                                       (and home (in-directory home ".gitconfig"))))])
      (or (fold-left
            (lambda (found file)
              (let ([stamp (path-stamp file)])
                (note-stamp! file stamp)
                (or (and stamp (file-regular? file) (excludes-file-setting file)) found)))
            #f files)
          (and config-home (in-directory config-home "git/ignore")))))

  (define (first-line file)
    (let ([lines (read-lines file)]) (if (null? lines) "" (string-trim (car lines)))))

  (define (relative-to dir named) (if (path-absolute? named) named (in-directory dir named)))

  ;; A submodule's or a worktree's .git is a file naming its git directory,
  ;; and a worktree's shares info/exclude with its main checkout.
  (define (git-directory repository)
    (let ([dot-git (in-directory repository ".git")])
      (if (file-directory? dot-git)
          dot-git
          (let ([line (first-line dot-git)])
            (and (fx> (string-length line) 7) (string=? (substring line 0 7) "gitdir:")
                 (let* ([dir (relative-to repository (string-trim (substring line 7 (string-length line))))]
                        [common (in-directory dir "commondir")])
                   (if (file-regular? common) (relative-to dir (first-line common)) dir)))))))

  ;; git's ignore files apply only inside a repository: the global file and
  ;; the repository's info/exclude, then each .gitignore from its top down,
  ;; each later one taking precedence.
  (define (repository-ignore-rules repository note-stamp! note-absent?)
    (let ([global (global-ignore-file note-stamp!)] [git-dir (git-directory repository)])
      (append
        (if global (read-ignore-file global repository note-stamp! #t) '())
        (if git-dir (read-ignore-file (in-directory git-dir "info/exclude") repository note-stamp! #t) '())
        (read-ignore-file (in-directory repository ".gitignore") repository note-stamp! note-absent?))))

  (define-enumeration entry-kind (file directory project outside unreadable) entry-kinds)

  (define-record-type scope
    (nongenerative) (sealed #t)
    (fields config real-root repository rules))

  (define (project-scope config note-stamp!)
    (let* ([root (config-root config)]
           [real-root (or (guard (c [(posix-error? c) #f]) (real-path root)) root)]
           [repository (enclosing-repository root)])
      (make-scope config real-root repository
        (and repository
             ;; The walk keeps the stamps of the root and the directories
             ;; below it, which a .gitignore created in them changes, but not
             ;; of those above it.
             (let loop ([dir root] [below '()])
               (if (string=? dir repository)
                   (apply append (repository-ignore-rules repository note-stamp! (not (string=? repository root)))
                     (map (lambda (d) (read-ignore-file (in-directory d ".gitignore") d note-stamp! (not (string=? d root))))
                          below))
                   (loop (path-parent dir) (cons dir below))))))))

  ;; A nested repository belongs to the project only as a submodule that
  ;; the project's configuration search takes in.
  (define (member-repository? config p)
    (guard (c [(config-error? c) #f])
      (string=? (config-root (find-project-config (in-directory p ".") (config-root config))) (config-root config))))

  (define (scope-entry s dir name note-stamp!)
    (let* ([p (in-directory dir name)] [config (scope-config s)]
           [link? (file-symbolic-link? p)]
           [real (and link? (guard (c [(posix-error? c) #f]) (real-path p)))])
      (cond
        ;; Hidden directories hold version control, Akku's installed copies
        ;; and tools' state, not the project's own files.
        [(char=? (string-ref name 0) #\.) (values (entry-kind outside) #f)]
        [(config-excluded? config p) (values (entry-kind outside) #f)]
        [(and link? (not (and real (inside? real (scope-real-root s))))) (values (entry-kind outside) #f)]
        ;; The walk lists a directory reached directly under that path
        ;; alone, so a link to it is no second way in, which also ends a
        ;; link's cycle. A link to a file stays: it can be what makes Chez
        ;; find a library under a directory.
        [(and link? (file-directory? p)
              (project-includes? config (in-directory* (config-root config) (path-relative-to real (scope-real-root s)))))
         (values (entry-kind outside) #f)]
        [(file-directory? p)
         ;; The directory's own stamp changes when a file is created in it,
         ;; so only a file that exists needs one.
         (let* ([config-file (in-directory p config-file-name)] [stamp (path-stamp config-file)])
           (when stamp (note-stamp! config-file stamp))
           (cond
             [(and (scope-rules s) (ignored? (scope-rules s) p #t)) (values (entry-kind outside) #f)]
             [(unreadable-stamp? stamp) (values (entry-kind unreadable) stamp)]
             [(and stamp (config-file-root? config-file)) (values (entry-kind project) #f)]
             [(repository? p)
              (let ([gitmodules (in-directory (or (scope-repository s) dir) ".gitmodules")])
                (note-stamp! gitmodules (path-stamp gitmodules)))
              (if (member-repository? config p)
                  (values (entry-kind directory)
                    (make-scope config (scope-real-root s) p (repository-ignore-rules p note-stamp! #f)))
                  (values (entry-kind outside) #f))]
             [else
              (values (entry-kind directory)
                (if (scope-rules s)
                    (make-scope config (scope-real-root s) (scope-repository s)
                      (append (scope-rules s) (read-ignore-file (in-directory p ".gitignore") p note-stamp! #f)))
                    s))]))]
        [(and (scope-rules s) (ignored? (scope-rules s) p #f)) (values (entry-kind outside) #f)]
        [else (values (entry-kind file) #f)])))

  (define (discard-stamp p stamp) (void))

  ;; The scope in force inside dir, a directory below the project's root,
  ;; and whether dir and every directory above it belong to the project.
  (define (scope-at config dir)
    (let ([relative (path-relative-to dir (config-root config))])
      (let loop ([s (project-scope config discard-stamp)] [at (config-root config)]
                 [names (if (and relative (not (string=? relative "."))) (path-components relative) '())] [member? #t])
        (if (null? names)
            (values s member?)
            (let-values ([(kind inner) (scope-entry s at (car names) discard-stamp)])
              (if (eq? kind (entry-kind directory))
                  (loop inner (in-directory at (car names)) (cdr names) member?)
                  (loop s (in-directory at (car names)) (cdr names) #f)))))))

  (define (project-includes? config path)
    (unless (config? config) (assertion-violationf 'project-includes? "~s is not a configuration" config))
    (unless (string? path) (assertion-violationf 'project-includes? "~s is not a path" path))
    (let ([relative (path-relative-to path (config-root config))])
      (and relative
           (or (string=? relative ".")
               (let ([dir (path-parent path)])
                 (let-values ([(s member?) (scope-at config dir)])
                   (and member?
                        (let-values ([(kind inner) (scope-entry s dir (path-last path) discard-stamp)])
                          (or (eq? kind (entry-kind file)) (eq? kind (entry-kind directory)))))))))))

  (define (in-directory* dir relative) (if (string=? relative ".") dir (in-directory dir relative)))

  (define (source-file? config p)
    (member (string-append "." (or (path-extension p) "")) (config-source-extensions config)))

  ;; The files of the project below dir, which is listed whether or not it
  ;; belongs, as a tool names it to be.
  (define (project-source-files config dir)
    (unless (config? config) (assertion-violationf 'project-source-files "~s is not a configuration" config))
    (unless (string? dir) (assertion-violationf 'project-source-files "~s is not a directory" dir))
    (let ([visited (make-hashtable string-hash string=?)] [files '()])
      (let walk ([s (let-values ([(s member?) (scope-at config dir)]) s)] [dir dir] [top? #t])
        (let ([real (if (file-symbolic-link? dir) (or (guard (c [(posix-error? c) #f]) (real-path dir)) dir) dir)])
          (unless (hashtable-contains? visited real)
            (hashtable-set! visited real #t)
            (for-each
              (lambda (name)
                (let-values ([(kind inner) (scope-entry s dir name discard-stamp)])
                  (let ([p (in-directory dir name)])
                    (cond
                      [(eq? kind (entry-kind directory)) (walk inner p #f)]
                      [(and (eq? kind (entry-kind file)) (source-file? config p)) (set! files (cons p files))]))))
              (list-sort string<? (if top? (directory-list dir) (guard (e [(i/o-error? e) '()]) (directory-list dir))))))))
      (reverse files)))

  (define (compute-project-layout config previous)
    (unless (config? config) (assertion-violationf 'compute-project-layout "~s is not a configuration" config))
    (unless (or (not previous) (project-layout? previous))
      (assertion-violationf 'compute-project-layout "~s is not a project layout" previous))
    (let* ([root (config-root config)]
           [extensions (config-library-extensions config)]
           [earlier (let ([table (make-hashtable string-hash string=?)])
                      (when previous
                        (for-each (lambda (r) (hashtable-set! table (reading-path r) r)) (project-layout-readings previous)))
                      table)]
           [stamps '()] [absent '()] [notes '()] [readings '()] [source-files '()] [projects '()]
           [visited (make-hashtable string-hash string=?)]
           [entry-limit (and (eq? (config-root-marker config) 'fallback) fallback-entry-limit)]
           [entries 0])
      (define (note! fmt . args) (set! notes (cons (apply format fmt args) notes)))
      (define (note-stamp! p stamp)
        (if stamp (set! stamps (cons (cons p stamp) stamps)) (set! absent (cons p absent))))
      (define (read-file! p stamp)
        (let ([old (hashtable-ref earlier p #f)])
          (if (and old (file-stamp=? (reading-stamp old) stamp))
              (set! readings (cons old readings))
              (guard (c [(or (i/o-error? c) (posix-error? c))
                         (note! "~a could not be read: ~a" p (condition-text c))])
                (set! readings (cons (make-reading p stamp (read-headers p)) readings))))))
      (define (stopped?) (and entry-limit (fx>= entries entry-limit)))
      (define (walk! dir s)
        (let ([real (if (file-symbolic-link? dir) (or (guard (c [(posix-error? c) #f]) (real-path dir)) dir) dir)])
          (when (and (not (hashtable-contains? visited real)) (not (stopped?)))
            (hashtable-set! visited real #t)
            (note-stamp! dir (path-stamp dir))
            (let ([names (guard (c [(i/o-error? c) (note! "~a could not be listed: ~a" dir (condition-text c)) #f])
                           (list-sort string<? (directory-list dir)))])
              (when names
                (for-each
                  (lambda (name)
                    (let ([p (in-directory dir name)] [skip? (stopped?)])
                      (unless skip? (set! entries (fx+ entries 1)))
                      (unless skip?
                        (let-values ([(kind inner) (scope-entry s dir name note-stamp!)])
                          (cond
                            [(eq? kind (entry-kind directory)) (walk! p inner)]
                            [(eq? kind (entry-kind project)) (set! projects (cons p projects))]
                            ;; Chez could not load a library from a
                            ;; directory that cannot be read either.
                            [(eq? kind (entry-kind unreadable))
                             (note! "~a could not be read (~a); libraries under it are not inferred"
                               p (unreadable-stamp-reason inner))]
                            [(eq? kind (entry-kind file))
                             (when (source-file? config p) (set! source-files (cons p source-files)))
                             (when (exists (lambda (ext) (string-suffix? ext name)) extensions)
                               (let ([stamp (path-stamp p)])
                                 (note-stamp! p stamp)
                                 (cond
                                   [(unreadable-stamp? stamp)
                                    (note! "~a could not be read (~a)" p (unreadable-stamp-reason stamp))]
                                   [stamp (read-file! p stamp)])))])))))
                  names))))))
      (for-each (lambda (f) (note-stamp! (car f) (cdr f))) (config-files config))
      (for-each (lambda (p) (note-stamp! p #f)) (config-absent-files config))
      (for-each (lambda (n) (note! "~a" n)) (config-notes config))
      (walk! root (project-scope config note-stamp!))
      (when (stopped?)
        (note! "~a has no .git or .cz; library inference stopped after ~a files and directories; add a .cz with (root)"
          root entries))
      (let* ([files (list-sort library-file<?
                      (apply append
                        (map (lambda (r)
                               (map (lambda (h)
                                      (make-library-file (reading-path r) (header-name h)
                                        (library-root (reading-path r) (header-name h) extensions)
                                        (header-start h) (header-end h)))
                                    (reading-headers r)))
                             readings)))]
             [akku (in-directory root akku-directory)]
             [source (cond
                       [(config-library-directories config) (layout-source explicit)]
                       [(file-directory? akku) (layout-source akku)]
                       [else (layout-source inferred)])]
             [project-files (filter (lambda (f) (and (library-file-root f) (inside? (library-file-root f) root))) files)]
             [directories (case source
                            [(explicit) (config-library-directories config)]
                            [(akku) (list akku)]
                            [else (list-sort string<? (unique (map library-file-root project-files)))])]
             [ambiguous (if (eq? source (layout-source inferred)) (ambiguous-names project-files) '())])
        (when (eq? source (layout-source inferred)) (note-stamp! akku #f))
        (when (eq? source (layout-source akku))
          (note-stamp! akku (path-stamp akku))
          (check-akku-installs! files akku extensions note! note-stamp!))
        (let ([libdirs (getenv "CHEZSCHEMELIBDIRS")])
          (when (and libdirs (not (string=? libdirs "")) (not (assoc "CHEZSCHEMELIBDIRS" (config-environment config))))
            (note! "CHEZSCHEMELIBDIRS is set to ~a and ignored; to use it, write (environment-variable \"CHEZSCHEMELIBDIRS\") in library-directories"
              libdirs)))
        (make-project-layout config source directories extensions files ambiguous (reverse notes)
          (reverse stamps) (reverse absent) readings (reverse source-files) (reverse projects)))))

  (define (unique strings)
    (let loop ([strings strings] [acc '()])
      (cond
        [(null? strings) (reverse acc)]
        [(member (car strings) acc) (loop (cdr strings) acc)]
        [else (loop (cdr strings) (cons (car strings) acc))])))

  ;; Two paths are one file when their real paths are equal, as Akku's
  ;; links to a project's files are; that is the only use of resolved links.
  (define (distinct-files files)
    (let loop ([files files] [seen '()] [acc '()])
      (if (null? files)
          (reverse acc)
          (let* ([path (library-file-path (car files))]
                 [real (or (guard (c [(posix-error? c) #f]) (real-path path)) path)])
            (if (member real seen)
                (loop (cdr files) seen acc)
                (loop (cdr files) (cons real seen) (cons (car files) acc)))))))

  (define (ambiguous-names files)
    (let ([by-name (make-hashtable equal-hash equal?)])
      (for-each (lambda (f) (hashtable-update! by-name (library-file-name f) (lambda (fs) (cons f fs)) '())) files)
      (list-sort (lambda (a b) (string<? (library-path (car a)) (library-path (car b))))
        (filter values
          (map (lambda (name)
                 (let ([candidates (reverse (hashtable-ref by-name name '()))])
                   (and (pair? (cdr candidates))
                        (let ([distinct (distinct-files candidates)])
                          (and (fx> (length (unique (map library-file-root distinct))) 1)
                               (cons name distinct))))))
               (vector->list (hashtable-keys by-name)))))))

  ;; Akku installs each library of the project under .akku/lib by its name,
  ;; as a link to the file or as a copy; a missing or different entry means
  ;; scheme run in the project would not see the file as it is now.
  (define (check-akku-installs! files akku extensions note! note-stamp!)
    (for-each
      (lambda (f)
        (when (and (library-file-root f) (not (inside? (library-file-path f) akku)))
          (let* ([base (in-directory akku (library-path (library-file-name f)))]
                 [installed (find (lambda (p) (file-exists? p)) (map (lambda (ext) (string-append base ext)) extensions))])
            (for-each (lambda (ext) (let ([p (string-append base ext)]) (note-stamp! p (path-stamp p)))) extensions)
            (cond
              [(not installed)
               (note! "(~{~a~^ ~}) is defined in ~a but is not installed in ~a; run akku install"
                 (library-file-name f) (library-file-path f) akku)]
              [(guard (c [(or (i/o-error? c) (posix-error? c)) #f])
                 (and (not (equal? (real-path installed) (real-path (library-file-path f))))
                      (not (bytevector=? (read-bytes installed) (read-bytes (library-file-path f))))))
               (note! "Akku's copy of (~{~a~^ ~}), ~a, is out of date with ~a; run akku install"
                 (library-file-name f) installed (library-file-path f))]))))
      files))

  (define (project-layout-current? layout)
    (unless (project-layout? layout) (assertion-violationf 'project-layout-current? "~s is not a project layout" layout))
    (and (for-all (lambda (s) (path-stamp=? (path-stamp (car s)) (cdr s))) (project-layout-stamps layout))
         (for-all (lambda (p) (not (path-stamp p))) (project-layout-absent layout))))

  ;; Two layouts that report the same are interchangeable for workers and
  ;; for the client, whatever files were read to compute them.
  (define (project-layout-same? a b)
    (and (project-layout? a) (project-layout? b)
         (equal? (project-layout->lines a) (project-layout->lines b))))

  ;; The notes do not change what an analysis does, and a project whose
  ;; notes vary on every computation would otherwise be analysed without end.
  (define (project-layout-same-for-analysis? a b)
    (define (file-fields f)
      (list (library-file-path f) (library-file-name f) (library-file-root f) (library-file-start f) (library-file-end f)))
    (and (project-layout? a) (project-layout? b)
         (eq? (project-layout-source a) (project-layout-source b))
         (equal? (project-layout-library-directories a) (project-layout-library-directories b))
         (equal? (project-layout-library-extensions a) (project-layout-library-extensions b))
         (equal? (map file-fields (project-layout-library-files a)) (map file-fields (project-layout-library-files b)))
         (equal? (map (lambda (entry) (cons (car entry) (map file-fields (cdr entry)))) (project-layout-ambiguous a))
                 (map (lambda (entry) (cons (car entry) (map file-fields (cdr entry)))) (project-layout-ambiguous b)))))

  (define (library-name->string name) (format "(~{~a~^ ~})" name))

  ;; Spelt as the worker spells the paths its search tried, so that the two
  ;; can be compared.
  (define (library-candidates layout name)
    (unless (project-layout? layout) (assertion-violationf 'library-candidates "~s is not a project layout" layout))
    (let ([tail (library-path name)])
      (apply append
        (map (lambda (dir)
               (map (lambda (ext) (string-append dir "/" tail ext)) (project-layout-library-extensions layout)))
             (project-layout-library-directories layout)))))

  (define (unresolved-import-note layout name)
    (unless (project-layout? layout) (assertion-violationf 'unresolved-import-note "~s is not a project layout" layout))
    (let* ([root (project-layout-root layout)]
           [files (filter (lambda (f) (equal? (library-file-name f) name)) (project-layout-library-files layout))]
           [directories (project-layout-library-directories layout)]
           [akku? (eq? (project-layout-source layout) (layout-source akku))])
      (cond
        [(find (lambda (f) (and (library-file-root f) (inside? (library-file-root f) root)
                                (not (member (library-file-root f) directories))))
               files)
         => (lambda (f)
              (values
                (if akku?
                    (format "~a is defined in ~a but is not installed in ~a; run akku install"
                      (library-name->string name) (library-file-path f) (car directories))
                    (format "~a is defined in ~a, which Chez finds only with ~a as a library directory; add it to library-directories"
                      (library-name->string name) (library-file-path f) (library-file-root f)))
                f))]
        [(find library-file-root files)
         => (lambda (f)
              (values
                (format "~a is defined in ~a, which Chez finds only with ~a, outside the project, as a library directory; add it to library-directories or use Akku"
                  (library-name->string name) (library-file-path f) (library-file-root f))
                f))]
        [(and (pair? files) (car files))
         => (lambda (f)
              (values
                (format "~a is defined in ~a, whose path does not end in ~a with a library extension, so Chez cannot find it by name"
                  (library-name->string name) (library-file-path f) (library-path name))
                f))]
        [else (values #f #f)])))

  (define (project-layout->lines layout)
    (unless (project-layout? layout) (assertion-violationf 'project-layout->lines "~s is not a project layout" layout))
    (let ([config (project-layout-config layout)])
      (append
        (list (format "project ~a (found by ~a)" (config-root config)
                (case (config-root-marker config)
                  [(configuration) "its .cz file"]
                  [(git) "its git repository"]
                  [else "the fallback directory"]))
              (format "library directories (~a): ~{~a~^ ~}"
                (case (project-layout-source layout)
                  [(explicit) "from library-directories"]
                  [(akku) "Akku's"]
                  [else "inferred from library headers"])
                (project-layout-library-directories layout))
              (format "library extensions: ~{~a~^ ~}" (project-layout-library-extensions layout)))
        (map (lambda (entry)
               (format "ambiguous ~a: ~{~a~^, ~}" (library-name->string (car entry))
                 (map (lambda (f) (format "~a in root ~a" (library-file-path f) (library-file-root f))) (cdr entry))))
             (project-layout-ambiguous layout))
        (map (lambda (n) (string-append "note: " n)) (project-layout-notes layout)))))

  (define (project-layout->json layout)
    (unless (project-layout? layout) (assertion-violationf 'project-layout->json "~s is not a project layout" layout))
    (let ([config (project-layout-config layout)])
      (list (cons 'root (config-root config))
            (cons 'rootMarker (symbol->string (config-root-marker config)))
            (cons 'source (symbol->string (project-layout-source layout)))
            (cons 'libraryDirectories (list->vector (project-layout-library-directories layout)))
            (cons 'libraryExtensions (list->vector (project-layout-library-extensions layout)))
            (cons 'ambiguous
              (list->vector
                (map (lambda (entry)
                       (list (cons 'library (list->vector (car entry)))
                             (cons 'files
                               (list->vector
                                 (map (lambda (f) (list (cons 'path (library-file-path f)) (cons 'root (library-file-root f))))
                                      (cdr entry))))))
                     (project-layout-ambiguous layout))))
            (cons 'notes (list->vector (project-layout-notes layout)))))))
