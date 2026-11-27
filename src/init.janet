(put root-env :lint-warn :none)
(import ./util)
(import ./help)
(import ./param-parser)
(import ./arg-parser)
(import ./bridge)

(setdyn :doc 
     ```
     `cmd` is a Janet library for parsing command-line arguments. 
        
     = DSL Reference
     
     [TBD]
     ```)

(defn print-help
  "Prints the help for a command."
  [spec]
  (if (spec :commands)
    (help/group spec)
    (help/simple spec)))

(defn- print-group-help-and-error
  "Prints group help and exits with an error if messages are provided."
  [spec & messages]
  (unless (empty? messages)
    (eprintf ;messages))
  (help/group spec)
  (os/exit 1))

(defn- potential-docstring?
  "Checks if a node could be a potential docstring."
  [node]
  (case (util/type+ node)
    :tuple-parens true
    :string true
    :table true
    :struct true
    false))

# TODO: the representation of having the :help
# function is a little odd. we could just represent
# the command as the fully-parsed spec, and have
# cmd/run do the same check as cmd/print-help
(defmacro- simple-command [& args]
  (def [spec body]
    (case (length args)
      0 (error "not enough arguments")
      1 [(first args) []]
      (let [[first second & rest] args]
        (if (potential-docstring? first)
          [(tuple/brackets first ;second) rest]
          [first [second ;rest]]))))

  (unless (util/has? util/type+ spec :tuple-brackets)
    (errorf "expected bracketed list of parameters, got %q" spec))
  (def spec (param-parser/parse-specification spec))
  (with-syms [$args $spec]
    ~(let [,$spec ,(bridge/bake-spec spec)]
      {:fn (fn [,$args]
        ,(arg-parser/assignment spec $spec $args)
        ,;body)
       :doc (,$spec :doc)
       :help (fn [] (,help/simple ,$spec))})))

(defn- extend-subcommand-path
  "Extends the current subcommand path with a new command."
  [command]
  [;(dyn bridge/*subcommand-path* []) command])

(defn- rewrite-last-subcommand-entry
  "Rewrites the last entry in the subcommand path."
  [new]
  (def current-path (dyn bridge/*subcommand-path* []))
  (def but-last (tuple/slice current-path 0 (- (length current-path) 1)))
  [;but-last new])

(def- help-command (simple-command "explain a subcommand"
  [command (optional ["COMMAND" :string])]
  (def spec (dyn bridge/*spec*))
  (if command
    (if-let [subcommand ((spec :commands) command)]
      (with-dyns [bridge/*subcommand-path* (rewrite-last-subcommand-entry command)]
        ((subcommand :help)))
      (print-group-help-and-error spec "unknown subcommand %s" command))
    (help/group spec))))

(defmacro spec 
  ``
  Returns a spec as a first-class value.

  For DSL details, run `(doc cmd)`.``
  [& s]
  (bridge/bake-spec (param-parser/parse-specification s)))

(def args 
  "Returns `(dyn *args*)`, normalized according to the `cmd` module's standard rules. See the `cmd` README for details."
  arg-parser/args)
(def parse 
  "Parses the provided arguments according to the spec, and returns a table of _keywords_, not symbols. Note that this might have side effects if you supply an `(effect)` argument (like `--help`)."
  parse)

(defn run
  "Runs a command returned by `(cmd/fn)` or `(cmd/group)` with the provided arguments."
  [command args]
  (def f (util/assertf (command :fn) "invalid command %q" command))
  (f args))

(defmacro group 
  ``
  Returns a command made up of subcommands created from `(cmd/fn)` or `(cmd/group)`.
  ``
  [& spec]
  (def [docstring spec]
    (if (potential-docstring? (first spec))
      [(first spec) (drop 1 spec)]
      [nil spec]))

  (if (odd? (length spec))
    (errorf "subcommand %q has no implementation" (last spec)))

  (def commands
    (tabseq [[name command] :in (partition 2 spec)]
      (string name) command))

  (unless (commands "help")
    (put commands "help" help-command))

  # TODO: we could also accumulate flag-looking arguments and pass
  # them to the command, so that `foo --verbose bar` meant the same
  # thing as `foo bar --verbose`.
  (with-syms [$commands $spec]
    ~(let [,$commands ,commands
           ,$spec {:doc ,docstring :commands ,$commands}]
      {:fn (fn [args]
        (match args
          [first & rest]
            (if-let [command (,$commands first)]
              (with-dyns [,bridge/*spec* ,$spec
                          ,bridge/*subcommand-path* (,extend-subcommand-path first)]
                (,run command rest))
              (,print-group-help-and-error ,$spec "unknown subcommand %s" first))
          [] (,print-group-help-and-error ,$spec)))
       :doc (,$spec :doc)
       :help (fn [] (,help/group ,$spec))})))

(defmacro defgroup 
  ``
  Equivalent to `(def name (cmd/group s...))`.
  ``
  [name & s]
  ~(def ,name (as-macro ,group ,;s)))

(defmacro main [command]
  ~(defn main [&] (,run ,command (,args))))

(defn peg
  "Returns an argument parser that uses the provided PEG, raising if the PEG fails to parse or if it does not produe exactly one capture. You can use this to easily create custom types."
  [name peg-dsl]
  (def peg
    (case (type peg-dsl)
      :core/peg peg-dsl
      (peg/compile peg-dsl)))
  [name
   (fn [str]
     (def matches (peg/match peg str))
     (if (and (not (nil? matches)) (util/has? length matches 1))
       (first matches)
       (errorf "unable to parse %q" str)))])

(def fn :macro
  ``
  Returns a simple command, which you can use in a `(cmd/group)` or `(cmd/main)`.

  For DSL details, run `(doc cmd)`.
  ``
  simple-command)

(defmacro defn 
  "Equivalent to `(def name (cmd/fn args...))`.
   
   For DSL details, run `(doc cmd)`."
  [name & args]
  ~(def ,name (as-macro ,fn ,;args)))

(defmacro def
  ``
  Parses `(cmd/args)` immediately and puts the results in the current scope. You can use this to quickly parse arguments in scripts.

  For DSL details, run `(doc cmd)`.
  ``
  [& spec]
  (def spec (param-parser/parse-specification spec))
  (arg-parser/assignment spec nil ~(,args)))

(put root-env :lint-warn nil)
