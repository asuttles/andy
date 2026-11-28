(defpackage :andy.parser
  (:use :cl :andy.ast :andy.runtime :parse-float)
  (:export :parse)
  (:import-from :andy.lexer
   :token-type :token-lexeme
   :token-line :token-column))

(in-package :andy.parser)


;;; Parser Data Structure and Token Operations ────────────────────────

(defstruct parser
  tokens				; Token Stream
  (pos 0))				; Index

(defun current-token (parser)
  "Return the Token from PARSER at position POS"
  (nth (parser-pos parser) (parser-tokens parser)))

(defun next-token (parser)
  "Return the Token from PARSER at position POS + 1"
  (nth (1+ (parser-pos parser)) (parser-tokens parser)))

(defun advance-token (parser)
  "Advance the index to the next token"
  (incf (parser-pos parser)))

(defun match-token (parser type)
  "Returns T if the current token in PARSER matches TYPE"
  (eq (token-type (current-token parser)) type))

(defun expect-token (parser type)
  "Returns current token, if it matches TYPE"
  (let ((tok (current-token parser)))
    (if (eq (token-type tok) type)
        (prog1 tok (advance-token parser))
        (error "Parse Error: Expected ~A, got ~A at line ~A, Column ~A~%"
	       type (token-type tok) (token-line tok) (token-column tok)))))

;;; Token Value Getters  ──────────────────────────────────────────────

(defun get-ident-token (parser)
  "Consume an identifier token and return its name as a string"
  (let ((tok (expect-token parser :ident)))
    (token-lexeme tok)))

(defun get-integer-token (parser)
  "Consume a number token and return its value as an integer"
  (let ((tok (expect-token parser :int)))
    (parse-integer (token-lexeme tok))))

(defun get-float-token (parser)
  "Consume a number token and return its value as a float"
  (let ((tok (expect-token parser :float)))
    (parse-float:parse-float (token-lexeme tok))))

;;; String Literals ───────────────────────────────────────────────────

;;; Collection of all string literals found in source file
(defvar *string-literals* '())


;;; ─── Parse Statements  ────────────────────────────────────────────

;;; Assignment Statement
(defun parse-assignment (parser)
  (let ((var-name (get-ident-token parser))
	(var-index nil))
    ;; Parse Array
    (when (eq (token-type (current-token parser)) :lbracket)
      (progn
	  (advance-token parser)	; consumme [
	  (setf var-index (parse-expression parser))
	(advance-token parser)))	; consumme ]
    ;; Make AST Leaf - Variable or Array
    (let ((var-node (make-instance 'identifier
				   :symbol var-name
				   :index var-index)))
      (expect-token parser :assign)
      (let ((expr (parse-expression parser)))
	(expect-token parser :semicolon)
	(make-instance 'assign-statement :var var-node :expr expr)))))

;;; Parse Identity (assignment or function call)
(defun parse-identity (parser)
  (let ((next (next-token parser)))    
    (case (token-type next)
      (:assign   (parse-assignment parser))     ; Variable Assignment
      (:lparen   (prog1 (parse-funcall parser)	; Function Call 
                   (expect-token parser :semicolon)))
      (:lbracket (parse-assignment parser))     ; Array Assignment
      (t (error "Parse Error: Unexpected token ~A at line ~A, column ~A.~%"
		(token-lexeme next) (token-line next) (token-column next))))))

;;; Call Statement
(defun parse-call (parser)
  (expect-token parser :call)
  (let ((name (get-ident-token parser)))
    (expect-token parser :semicolon)
    (make-instance 'call-statement :name name)))

;;; Return Statement
(defun parse-return (parser)
  (expect-token parser :return)
  (let ((expr (parse-expression parser)))
    (expect-token parser :semicolon)
    (make-instance 'return-statement :expr expr)))

;;; Block of Statements
(defun parse-begin-block (parser)
  (expect-token parser :begin)
  (let ((stmnts '()))
    (loop
      do (push (parse-statements parser) stmnts)
      until (eq (token-type (current-token parser)) :end))
    (expect-token parser :end)
    (make-instance 'compound-statement :stmnts (nreverse stmnts))))


;;; Generate a const declaration and identifier
;;;   reference for a literal string.
(defun make-string-literal (tok parser)
  (let* ((sym (gensym)))
    (push 
     (make-instance 'constant-declaration
		    :symbol sym
		    :value (token-lexeme tok)
		    :type :string) *string-literals*)
    (advance-token parser)
    (make-instance 'identifier
		   :symbol sym
		   :type :string)))

;;; Write Statement
(defun parse-write (parser)
  (expect-token parser :write)
  (let* ((tok (current-token parser))
	 (expr 
	   (if (eq (token-type tok) :string)
	       (make-string-literal tok parser)
	       (parse-expression parser))))
    (expect-token parser :semicolon)
    (make-instance 'write-statement :expr expr)))


;;; Write a Newline to the Console
(defun parse-writeNL (parser)
  (expect-token parser :writeNL)
  (expect-token parser :semicolon)
  (make-instance 'write-statement :expr nil :nl t))

;;; Read User Input from Console
(defun parse-read (parser)
  (expect-token parser :read)
  (let ((name (get-ident-token parser)))
    (expect-token parser :semicolon)
    (make-instance 'read-statement :var
		   (make-instance 'identifier
				  :symbol name))))

;;; If Statement
(defun parse-if (parser)
  "Parse an if statement from PARSER,
of the form if <condition> then <body> [else <body>]"
  (expect-token parser :if)
  (let ((condition (parse-condition parser)))
    (expect-token parser :then)
    (let ((body (parse-statements parser))
	  (else (if (eq (token-type (current-token parser)) :else)
		    (progn
		      (advance-token parser) ;Consumme :else
		      (parse-statements parser))
		    nil)))
      (make-instance 'if-statement
		     :cond condition
		     :conseq body
		     :else   else))))

;;; While Statement
(defun parse-while (parser)
  "Parse a while statement from PARSER,
of the form while <condition> do <body>"
  (expect-token parser :while)
  (let ((condition (parse-condition parser)))
    (expect-token parser :do)
    (let ((body (parse-statements parser)))
      (make-instance 'while-statement
		     :cond condition
		     :body body))))

;;; For Statement
(defun parse-for (parser)
  "Parse a for loop statement from PARSER"
  (expect-token parser :for)
  (let ((init (parse-assignment parser))
	(cont (prog1 (parse-condition parser)
		(expect-token parser :semicolon)))
	(iter (parse-assignment parser)))
    (expect-token parser :do)
    (make-instance 'for-statement
		   :init init
		   :cont cont
		   :iter iter
		   :body (parse-statements parser))))

;;; Break Statement
(defun parse-break (parser)
  "Parse a break statement from PARSER"
  (expect-token parser :break)
  (expect-token parser :semicolon)
  (make-instance 'break-statement))

;;; Case Statement
(defun parse-cases (parser)
  "Parse a case statement from PARSER,
of the form case integer: <statements>"
  (let ((case-list '()))
    (loop while
	  (eq (token-type (current-token parser)) :case)
	  do
	     (advance-token parser)
	     (let ((lbl (get-integer-token parser))
		   (body (progn (expect-token parser :colon)
				(parse-statements parser))))
	       (push (make-instance 'case-statement
				    :label lbl
				    :body  body) case-list)))
    (nreverse case-list)))

;;; Default Case Statement
(defun parse-default (parser)
  "Parse the default case statement,
if it exists."
  (if (eq (token-type (current-token parser)) :default)
      (progn
	(expect-token parser :default)
	(expect-token parser :colon)
	(parse-statements parser))
      nil))
  
;;; Switch Statement
(defun parse-switch (parser)
  "Parse a switch statement from PARSER,
of the form switch (ident) case 1: <statement> case 2: <statement>
default: <statement>"
  (expect-token parser :switch)
  (expect-token parser :lparen)
  (let ((sel (parse-expression parser))
	(cases (progn
		 (expect-token parser :rparen)
		 (parse-cases parser)))
	(default (parse-default parser)))
    (expect-token parser :end)
    (expect-token parser :semicolon)    
    (make-instance 'switch-statement
		   :selector sel
		   :cases cases
		   :default default)))

;;; Statements
(defun parse-statements (parser)
  (let ((tok (current-token parser)))
    (case (token-type tok)
      (:ident   (parse-identity parser))
      (:call    (parse-call parser))
      (:return  (parse-return parser))
      (:begin   (parse-begin-block parser))
      (:read    (parse-read parser))
      (:write   (parse-write parser))
      (:writeNL (parse-writeNL parser))
      (:if      (parse-if parser))
      (:while   (parse-while parser))
      (:for     (parse-for parser))
      (:break   (parse-break parser))
      (:switch  (parse-switch parser))
      (t (error "Parse Error: Unexpected token ~A at line ~A, Column ~A.~%"
		(token-lexeme tok) (token-line tok) (token-column tok))))))

;;; ─── Parse Expressions ────────────────────────────────────────────

;;; Expression Funcalls
(defun parse-funcall (parser)
  (let ((symbol (get-ident-token parser)))
    (expect-token parser :lparen)
    (let ((args '()))
      (loop until (match-token parser :rparen)
	    do
	       (push (parse-expression parser) args)
	       (unless (match-token parser :rparen)
		 (expect-token parser :comma)))
      (expect-token parser :rparen)
      (make-instance 'function-call
		     :symbol symbol
		     :args (if args
			       (nreverse args)
			       '(:void))))))

;;; Expression Factors
(defun parse-factor (parser)
  "Parse the factor (variable, number, or expression) from PARSER"
  (let ((tok (current-token parser)))
    (case (token-type tok)
      (:plus				; +<Factor>
       (advance-token parser)
       (make-instance 'unary-expression
		      :op :plus
		      :expr (parse-factor parser)))
      (:minus				; -<Factor>
       (advance-token parser)
       (make-instance 'unary-expression
		      :op :minus
		      :expr (parse-factor parser)))
      (:ident				; Variable or Funcall 
       (cond
	 ;; ident - Function Call 
	 ((eq (token-type (next-token parser)) :lparen)
	  (parse-funcall parser))
	 ;; ident - Array Reference 
	 ((eq (token-type (next-token parser)) :lbracket)
	  (make-instance 'identifier
			 :symbol (get-ident-token parser)
			 :index (prog2
				    (advance-token parser)
				    (parse-expression parser)
				  (advance-token parser))))
	 ;; ident - Variable Reference 
	 (t (make-instance 'identifier
			   :symbol (get-ident-token parser)))))
      (:int				; Integer Literal
       (make-instance 'number-literal
		      :value (get-integer-token parser)
		      :type  :int))
      (:float				; Float Literal
       (make-instance 'number-literal
		      :value (get-float-token parser)
		      :type  :float))
      (:lparen				; ( expr )
       (advance-token parser) 
       (let ((expr (parse-expression parser)))
         (expect-token parser :rparen)
         expr))
      (t (error "Parse Error: Unexpected token type ~A at line ~A, Column ~A.~%"
		(token-type tok) (token-line tok) (token-column tok))))))

;;; Term Factors
(defun parse-term (parser)
  "Parse a term from the PARSER token stream,
where term = 'factor binary-op factor'"
  ;; AST-NODE is an AST subtree that accumulates structure
  ;; as additional rhs sub-tree gets folded in.
  ;; AST-NODE <- (binary op AST-NODE rhs)
  ;; The AST-NODE, effectively, represents the lhs of the
  ;; expression at each binary-op token.
  (let ((AST-NODE (parse-factor parser)))
    (loop while (member (token-type (current-token parser)) '(:times :divide :modulo))
          do (let ((op (token-type
			(prog1
			  (current-token parser)			  
			  (advance-token parser))))
                   (rhs (parse-factor parser)))
               (setf AST-NODE (make-instance 'binary-expression
                                             :lhs AST-NODE
                                             :op op
                                             :rhs rhs))))
    AST-NODE))


;;; Conditional Expressions


;;; ORIGINAL Conditional Expression Parser
;;; -> did not allow for logical operators
;;; -> now subordinate to logical operator parsing
(defun parse-comparison (parser)
 "Parse a logical comparison expression in PARSER,
where the expression is formed by 'lhs binary-op rhs'
and the binary-op is member of '(=, #, <, <=, >, >=)."
 (let* ((lhs (parse-expression parser))
	 (tok (current-token parser))
	 (op (token-type tok)))
   (unless (member op '(:eql :neq :lss :leq :gtr :geq))
     (error "Parse Error: Unexpected binary-op token ~A at line ~A, Column ~A.~%"
	     op (token-line tok) (token-column tok)))
   (advance-token parser)
   (let ((rhs (parse-expression parser)))
     (make-instance 'conditional-expression
		     :lhs lhs :op op :rhs rhs))))


;;; AND/XOR -> Second Level of Precedence for Logic Ops
(defun parse-logic-and/xor (parser)
 "Parse a logical comparison expression in PARSER,
where the expression is formed by 'lhs binary-op rhs'
and the binary-op is member of '(and, xor)."
  ;; AST-NODE is an AST subtree that accumulates structure
  ;; as additional rhs sub-tree gets folded in.
  ;; AST-NODE <- (binary op AST-NODE rhs)
  ;; The AST-NODE, effectively, represents the lhs of the
  ;; expression at each binary-op token.
  (let ((AST-NODE (parse-comparison parser)))
    (loop while (member (token-type (current-token parser)) '(:and :xor))
          do (let ((op (token-type (current-token parser))))
               (advance-token parser)
               (setf AST-NODE (make-instance 'conditional-expression
                                         :lhs AST-NODE
                                         :op op
                                         :rhs (parse-comparison parser)))))
    AST-NODE))

;;; OR -> Highest Precedence for Logic Operations
(defun parse-logic-or (parser)
 "Parse a logical comparison expression in PARSER,
where the expression is formed by 'lhs OR rhs'."
  ;; AST-NODE is an AST subtree that accumulates structure
  ;; as additional rhs sub-tree gets folded in.
  ;; AST-NODE <- (binary op AST-NODE rhs)
  ;; The AST-NODE, effectively, represents the lhs of the
  ;; expression at each binary-op token.
  (let ((AST-NODE (parse-logic-and/xor parser)))
    (loop while (member (token-type (current-token parser)) '(:or))
          do (let ((op (token-type (current-token parser))))
               (advance-token parser)
               (setf AST-NODE (make-instance 'conditional-expression
                                         :lhs AST-NODE
                                         :op op
                                         :rhs (parse-logic-and/xor parser)))))
    AST-NODE))

;;; Driver for Conditional Expression Parsing
(defun parse-condition (parser)
  (parse-logic-or parser))


;;; Expressions
(defun parse-expression (parser)
  "Parse an expression: term { (+|-) term }."
  ;; AST-NODE is an AST subtree that accumulates structure
  ;; as additional rhs sub-tree gets folded in.
  ;; AST-NODE <- (binary op AST-NODE rhs)
  ;; The AST-NODE, effectively, represents the lhs of the
  ;; expression at each binary-op token.
  (let ((AST-NODE (parse-term parser)))  ;; term handles *, / and unary +/- via parse-factor
    (loop
      for tok = (token-type (current-token parser))
      while (member tok '(:plus :minus))
      do (let ((op (prog1 tok (advance-token parser)))
               (rhs (parse-term parser)))
           (setf AST-NODE (make-instance 'binary-expression
                                         :lhs AST-NODE
                                         :op op
                                         :rhs rhs))))
    AST-NODE))

;;; ─── Parse Declarations ───────────────────────────────────────────

;;; Block - Constants
(defun parse-constant-declarations (parser)
  (when (eq (token-type (current-token parser)) :const)
    (advance-token parser)
    (let ((consts nil))
      (loop
	    (let* ((this-token (current-token parser))
		   (type (token-type this-token)))
	      (unless (member type '(:int :float :string))
		(error "Parse Error: Unknown type ~A at line ~A, Column ~A~%"
		       type (token-line this-token) (token-column this-token)))
	      (advance-token parser)
              (let ((name (get-ident-token parser)))
		(expect-token parser :eql)
		(let ((val
			(case type
			  (:int (get-integer-token parser))
			  (:float (get-float-token parser))
			  (:string (prog1
				       (token-lexeme (current-token parser))
				     (advance-token parser))))))
		  (push (make-instance 'andy.ast:constant-declaration
				       :symbol name
				       :value val
				       :type type)
			consts))))
        (if (match-token parser :comma)
	    (advance-token parser)
	    (return (progn
		      (expect-token parser :semicolon)
		      (nreverse consts))))))))

;;; Block - Variables - Integers or Floats
(defun parse-variable-declarations (parser)
  (let ((type (token-type (current-token parser))))
  (when (member type '(:int :float))
    (advance-token parser)
    (let ((vars nil))
      (loop
	;; Process Arrays
	(let ((kind :scalar)
	      (size 1)
	      (addr nil)
	      (symbol (get-ident-token parser)))
	  (if (eq (token-type (current-token parser)) :lbracket)
	      (progn
		(advance-token parser)
		(setf size (get-integer-token parser))
		(setf kind :array)
		(setf addr (allocate-heap-memory (* 4 size)))
		(expect-token parser :rbracket)))
	  ;; Make ID Object 
	  (push (make-instance 'variable-declaration
			       :symbol symbol
			       :type type
			       :kind kind
			       :size size
			       :addr addr) vars)
	  ;; Advance to Next ID
	  (if (match-token parser :comma)
	      (advance-token parser)
	      (return (progn
			(expect-token parser :semicolon)
			(nreverse vars))))))))))

;;; Block - Procedures
(defun parse-procedure-declarations (parser)
 (let ((procs nil))
   (loop while (eq (token-type (current-token parser)) :procedure)
         do (progn
              (advance-token parser)
              (let ((name (get-ident-token parser)))
                (expect-token parser :semicolon)
                (let ((body (parse-block parser)))
                  (expect-token parser :semicolon)
		  (push (make-instance 'procedure-declaration
				       :symbol name
				       :body body)
			procs)))))
   (nreverse procs)))

;;; Block - Function Parameters
(defun parse-function-params (parser)
  (let ((params nil))
    (loop until (eq (token-type (current-token parser)) :rparen)
      do (let ((type (prog1
			 (token-type (current-token parser))
		       (advance-token parser)))
	       (id (get-ident-token parser)))
	   (unless (member type '(:int :float))
	     (error "Parse Error: param ~A has invalid type: ~A~%" id type))
	   (push (make-instance 'identifier
				:symbol id
				:type type)
		 params))
	 (let* ((tok (current-token parser))
		(typ (token-type tok)))
	   (unless (member typ '(:comma :rparen))
	     (error "Parse Error: Expected comma or paren and received a ~A~%."
		    (token-lexeme tok)))
	   (if (eq typ :comma)
	       (advance-token parser))))
    (if params 
	(nreverse params)
	(list (make-instance 'andy.ast:identifier
			     :symbol "param" :type :void)))))
			 

;;; Block - Functions
(defun parse-function-declarations (parser)
  (let ((funcs nil))
    (loop while (eq (token-type (current-token parser)) :function)
	  do (progn
	       (advance-token parser)
	       (let ((symbol (prog1 (get-ident-token parser)
			       (expect-token parser :lparen)))
		     (params (parse-function-params parser))
		     (type (progn
			     (expect-token parser :rparen)
			     (expect-token parser :colon)
			     (token-type (current-token parser)))))
		 (advance-token parser)
		 (push (make-instance 'function-declaration
				      :symbol symbol
				      :params params
				      :type type
				      :body (parse-block parser))
		       funcs))))
    (nreverse funcs)))


;;; ─── Parse Program ────────────────────────────────────────────────

;;; Program/Procedure Blocks
(defun parse-block (parser)
  (let ((consts (parse-constant-declarations parser))
        (ints   (parse-variable-declarations parser))
	(flts   (parse-variable-declarations parser))
        (procs  (parse-procedure-declarations parser))
	(funcs  (parse-function-declarations parser))
        (body   (parse-statements parser)))
    (make-instance 'program-block
                   :consts consts
                   :vars (append ints flts)
                   :procs procs
		   :funcs funcs
                   :body body)))

;;; Program
(defun parse-program (parser)
  (let ((type (token-type (current-token parser))))
    (when (not (member type '(:program :module)))
      (error "Parse Error: Source file must be program or module"))
    (advance-token parser)
    (let ((name (token-lexeme (expect-token parser :ident))))
      (let ((block (parse-block parser)))
	(unless (eq (token-type (current-token parser)) :period)
	  (error "Parse Error: Expected '.' at end of program"))
	(advance-token parser)
	;; Append program string literals to constants list
	(setf (block-consts block) (append *string-literals* (block-consts block)))
	(make-instance 'program :type type :block block :name name)))))

;;; Parse the token stream...
(defun parse (tokens)
  "Create parser data struct from TOKENS stream, and begin parsing"
  (format t "Parsing token stream...~%")
  (initialize-runtime)
  (setf *string-literals* '())
  (let ((parser (make-parser :tokens tokens)))
    (parse-program parser)))

