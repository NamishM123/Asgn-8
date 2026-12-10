# (struct NumC ([n : Real]) #:transparent)
# (struct IdC ([s : Symbol]) #:transparent)
# (struct StrC ([s : String]) #:transparent)
# (struct IfC ([test : ExprC]
#              [then : ExprC]
#              [else : ExprC]) #:transparent)
# (struct LamC ([params : (Listof Symbol)]
#               [body : ExprC]) #:transparent)
# (struct AppC ([fun : ExprC]
#               [args : (Listof ExprC)]) #:transparent)

# (define-type ExprC (U NumC IdC StrC IfC LamC AppC))

#AST

#Numbers
NumC <- function(num) 
    {
        list(type = "NumC", value = num)
    }

#NumC tests
stopifnot(
    identical(NumC(5), list(type = "NumC", value = 5))
)

#Strings
StrC <- function(str)
    {
        list(type = "StrC", string = str)
    }

#StrC tests
stopifnot(
    identical(StrC("HeLlO"), list(type = "StrC", string = "HeLlO"))
)

#Symbols/Identifier/Reference
IdC <- function(sym)
    {
        list(type = "IdC", identifier = sym)
    }

#IdC tests
stopifnot(
    identical(IdC("x"), list(type = "IdC", identifier = "x"))
)

#If expression, test, then/else branches (conditionals)
IfC <- function(test, then_branch, else_branch)
    {
        list(type = "IfC", test = test, then_branch = then_branch, else_branch = else_branch)
    }

#IfC tests

stopifnot(
  identical(
    IfC(IdC("x"), NumC(1), NumC(0)),
    list(
      type = "IfC",
      test = list(type = "IdC", identifier = "x"),
      then_branch = list(type = "NumC", value = 1),
      else_branch = list(type = "NumC", value = 0)
    )
  )
)

#Function expressions
LamC <- function(params, body) 
    {
        list(type = "LamC", params = params, body = body)
    }

#LamC tests

#lambda x: x
stopifnot(
    identical(
        LamC(c("x"), IdC("x")), 
        list(type = "LamC", params = c("x"), body = IdC("x"))
    )
)

AppC <- function(fun, args)
    {
        list(type = "AppC", fun = fun, args = args)
    }

#AppC test

#+ 1 2
stopifnot(
    identical(AppC(IdC("+"), list(NumC(1), NumC(2))),
    list(type = "AppC", fun = IdC("+"), args = list(NumC(1), NumC(2)))
    )
)

# ; These structures represent the values produced by the interpreter.
# (struct NumV ([n : Real]) #:transparent)
# (struct BoolV ([b : Boolean]) #:transparent)
# (struct StringV ([s : String]) #:transparent)
# (struct ClosureV ([params : (Listof Symbol)]
#                   [body : ExprC]
#                   [env : Env]) #:transparent)
# (struct PrimOpV ([name : Symbol]
#                  [arity : Natural]) #:transparent)

# (define-type Value (U NumV BoolV StringV ClosureV PrimOpV))
# (define-type Env (Listof (Pairof Symbol Value)))

NumV <- function(num)
    {
        list(type = "NumV", value = num)
    }

#NumV tests

#5
stopifnot(
    identical(
        NumV(5),
        list(type = "NumV", value = 5)
    )
)


BoolV <- function(bool)
    {
        list(type = "BoolV", bool = bool)
    }

#BoolV tests

#true

stopifnot(
    identical(
        BoolV(TRUE),
        list(type = "BoolV", bool = TRUE)
    )
)

#false
stopifnot(
    identical(
        BoolV(FALSE),
        list(type = "BoolV", bool = FALSE)
    )
)

StringV <- function(str)
    {
        list(type = "StringV", str = str)
    }

#StringV Tests

#HELlo

stopifnot(
    identical(
        StringV("HELlo"),
        list(type = "StringV", str = "HELlo")
    )
)


ClosureV <- function(params, body, env)
    {
        list(type = "ClosureV", params = params, body = body, env = env)
    }


#ClosV Tests

stopifnot(
    identical(
        ClosureV(c("x"), IdC("x"), list()),
        list(
            type = "ClosureV",
            params = c("x"),
            body = IdC("x"),
            env = list()
        )
    )
)

PrimOpV <- function(name, arity)
    {
        list(type = "PrimOpV", name = name, arity = arity)
    }

#PrimOpV Tests

stopifnot(
    identical(
        PrimOpV("+", 2),
        list(type = "PrimOpV", name = "+", arity = 2)
    )
)


#Binder that connects name to value

Binding <- function(name, value)
    {
        list(name = name, value = value)
    }

#Binding Tests

#x = 5

stopifnot(
    identical(
        Binding("x", NumV(5)),
        list(name = "x", value = NumV(5))
    )
)

example_env <- list(
    Binding("x", NumV(5)),
    Binding("msg", StringV("hello"))
)

#Test that example_env contains both bindings
stopifnot(
    identical(
        example_env,
        list(
            Binding("x", NumV(5)),
            Binding("msg", StringV("hello"))
        )
    )
)

lookup <- function(name, env)
    {
        for (binding in env)
        {
            if (binding$name == name)
            {
                return(binding$value)
            }
        }

        stop(paste("DRMG : unbound identifier:", name))
    }

#Lookup test

#find num

stopifnot(
    identical(
        lookup("x", example_env), NumV(5)
    )
)

#find str

stopifnot(
    identical(
        lookup("msg", example_env), StringV("hello")
    )
)

#first bind should be win tie-break when name appears twice

shadow_env <- list(
    Binding("x", NumV(10)),
    Binding("x", NumV(5))
)

#test for shadow

stopifnot(
    identical(
        lookup("x", shadow_env), NumV(10)
    )
)

#Looking up a missing name should produce DRMG error

missing_error <- tryCatch(
    lookup("missing", example_env),
    error = function(err) err$message
)

stopifnot(
    grepl("DRMG : unbound identifier: missing", missing_error, fixed = TRUE)
)


#INTERP

# ; Evaluates an expression in an environment using eager application.
# (: interp (ExprC Env -> Value))
# (define (interp expression env)
#   (match expression
#     [(NumC n) (NumV n)]
#     [(StrC text) (StringV text)]
#     [(IdC name) (lookup-env name env)]
#     [(IfC test then else)
#      (match (interp test env)
#        [(BoolV #t) (interp then env)]
#        [(BoolV #f) (interp else env)]
#        [other
#         (error 'interp
#                (format "DRMG if test must be boolean, got ~a"
#                        (serialize other)))])]
#     [(LamC params body)
#      (ClosureV params body env)]
#     [(AppC fun args)
#      (define function-value (interp fun env))
#      (define argument-values
#        (map (λ ([argument : ExprC]) (interp argument env)) args))
#      (match function-value
#        [(ClosureV params body saved-env)
#         (if (= (length params) (length argument-values))
#             (interp body (extend-env params argument-values saved-env))
#             (error 'interp
#                    (format "DRMG function expected ~a arguments, got ~a"
#                            (length params)
#                            (length argument-values))))]
#        [(PrimOpV name arity)
#         (if (= arity (length argument-values))
#             (apply-primitive name argument-values)
#             (error 'interp
#                    (format "DRMG primitive ~a expected ~a arguments, got ~a"
#                            name arity (length argument-values))))]
#        [_ (error 'interp
#                  (format "DRMG attempted to apply non-function value ~a"
#                          (serialize function-value)))])]))

interp <- function(expression, env)
    {
        if (expression$type == "NumC")
        {
            return(NumV(expression$value))
        }
        
        else if (expression$type == "StrC")
        {
            return(StringV(expression$string))
        }
        
        else if (expression$type == "IdC")
        {
            return(lookup(expression$identifier, env))
        }

        else if (expression$type == "IfC")
        {
            test_value <- interp(expression$test, env)

            if (test_value$type != "BoolV")
            {
                stop("DRMG: if test must be boolean")
            }

            if (test_value$bool)
            {
                return(interp(expression$then_branch, env))
            }
            
            else
            {
                return(interp(expression$else_branch, env))
            }
        }    

        else if (expression$type == "LamC")
        {
            return(ClosureV(
                expression$params,
                expression$body,
                env
            ))
        }

        #Evaluate and apply function to args

        else if (expression$type == "AppC")
        {
            #eval func expression
            function_value <- interp(expression$fun, env)

            #eval every arg

            argument_values <- lapply(
                expression$args,
                function(argument) interp(argument, env)
            )

            if (function_value$type == "ClosureV")
            {
                params <- function_value$params

                if (length(params) != length(argument_values))
                {
                    stop(paste(
                        "DRMG: function expected",
                        length(params),
                        "arguments, got",
                        length(argument_values)
                    ))
                }

                new_env <- function_value$env

                #add each param and arg val as a binding

                for (i in seq_along(params))
                {
                    new_binding <- Binding(params[[i]], argument_values[[i]])
                    new_env <- c(list(new_binding), new_env)
                }
                
                #eval function body in extended env

                return(interp(function_value$body, new_env))
            }

            #apply primopv

            else if (function_value$type == "PrimOpV")
            {
                if (function_value$arity != length(argument_values))
                {
                    stop(paste(
                        "DRMG: primitive",
                        function_value$name,
                        "expected",
                        function_value$arity,
                        "arguments, got",
                        length(argument_values)
                    ))
                }

                return(apply_primitive(
                    function_value$name,
                    argument_values
                ))
            }

            else
            {
                stop("DRMG: attempted to apply a non-function value")
            }
        }

        else
        {
            stop(paste("DRMG : unsupported expression type", expression$type))
        }
    }

#number expression evaluates to a number value.
stopifnot(
    identical(interp(NumC(5), list()), NumV(5))
)

#string expression evaluates to a string value.
stopifnot(
    identical(interp(StrC("hello"), list()), StringV("hello"))
)

#identifier evaluates to the value stored in the environment.
stopifnot(
    identical(interp(IdC("x"), example_env), NumV(5))
)

stopifnot(
    identical(interp(IdC("msg"), example_env), StringV("hello"))
)

# Test a true conditional.
test_env <- list(
    Binding("true", BoolV(TRUE)),
    Binding("false", BoolV(FALSE))
)

stopifnot(
    identical(
        interp(IfC(IdC("true"), NumC(1), NumC(2)), test_env),
        NumV(1)
    )
)

# Test a false conditional.
stopifnot(
    identical(
        interp(IfC(IdC("false"), NumC(1), NumC(2)), test_env),
        NumV(2)
    )
)

# Test that a function expression creates a closure.
stopifnot(
    identical(
        interp(LamC(c("x"), IdC("x")), example_env),
        ClosureV(c("x"), IdC("x"), example_env)
    )
)

# Apply a function that returns its argument: ((% x -> x) 5)
stopifnot(
    identical(
        interp(
            AppC(LamC(c("x"), IdC("x")), list(NumC(5))),
            list()
        ),
        NumV(5)
    )
)

# A closure should use the environment where it was created.
saved_env <- list(Binding("x", NumV(10)))
closure <- interp(LamC(c("y"), IdC("x")), saved_env)

caller_env <- list(
    Binding("x", NumV(20)),
    Binding("f", closure)
)

stopifnot(
    identical(
        interp(AppC(IdC("f"), list(NumC(5))), caller_env),
        NumV(10)
    )
)

cat("Interpreter tests passed!\n")


# Primitive operations
apply_primitive <- function(name, args) {
    arities <- c("+" = 2L, "-" = 2L, "*" = 2L, "/" = 2L,
                 "<=" = 2L, "substring" = 3L, "strlen" = 1L,
                 "equal?" = 2L, "error" = 1L)

    if (!(name %in% names(arities))) {
        stop(paste("DRMG: unknown primitive", name))
    }
    if (length(args) != arities[[name]]) {
        stop(paste("DRMG: primitive", name, "expected", arities[[name]],
                   "arguments, got", length(args)))
    }

    if (name %in% c("+", "-", "*", "/", "<=")) {
        if (args[[1]]$type != "NumV" || args[[2]]$type != "NumV") {
            stop(paste("DRMG:", name, "requires two numbers"))
        }
        a <- args[[1]]$value
        b <- args[[2]]$value
        if (name == "+") {
            return(NumV(a + b))
        }
        if (name == "-") {
            return(NumV(a - b))
        }
        if (name == "*") {
            return(NumV(a * b))
        }
        if (name == "/") {
            if (b == 0) {
                stop("DRMG: division by zero")
            }
            return(NumV(a / b))
        }
        return(BoolV(a <= b))
    }

    if (name == "strlen") {
        if (args[[1]]$type != "StringV") {
            stop("DRMG: strlen requires a string")
        }
        return(NumV(as.numeric(nchar(args[[1]]$str, type = "chars"))))
    }

    if (name == "substring") {
        if (args[[1]]$type != "StringV" ||
            args[[2]]$type != "NumV" || args[[3]]$type != "NumV") {
            stop("DRMG: substring requires a string and two numbers")
        }
        text <- args[[1]]$str
        start <- args[[2]]$value
        end <- args[[3]]$value
        valid_index <- function(index) {
            length(index) == 1L && is.finite(index) &&
                index >= 0 && index == floor(index)
        }
        if (!valid_index(start) || !valid_index(end)) {
            stop("DRMG: substring indices must be nonnegative integers")
        }
        if (start > end || end > nchar(text, type = "chars")) {
            stop("DRMG: substring indices are out of range")
        }
        if (start == end) {
            return(StringV(""))
        }
        # Translate zero-based, end-exclusive indices into R indices.
        return(StringV(substr(text, start + 1, end)))
    }

    if (name == "equal?") {
        a <- args[[1]]
        b <- args[[2]]
        if (a$type != b$type) {
            return(BoolV(FALSE))
        }
        if (a$type == "NumV") {
            return(BoolV(a$value == b$value))
        }
        if (a$type == "BoolV") {
            return(BoolV(a$bool == b$bool))
        }
        if (a$type == "StringV") {
            return(BoolV(a$str == b$str))
        }
        return(BoolV(FALSE))
    }

    if (name == "error") {
        value <- args[[1]]
        text <- switch(
            value$type,
            NumV = as.character(value$value),
            BoolV = if (value$bool) "true" else "false",
            StringV = encodeString(value$str, quote = "\""),
            ClosureV = "#<procedure>",
            PrimOpV = "#<primop>"
        )
        stop(paste("DRMG: user-error", text))
    }
}

# Starting environment for Assignment 4 programs.
top_env <- list(
    Binding("+", PrimOpV("+", 2)),
    Binding("-", PrimOpV("-", 2)),
    Binding("*", PrimOpV("*", 2)),
    Binding("/", PrimOpV("/", 2)),
    Binding("<=", PrimOpV("<=", 2)),
    Binding("substring", PrimOpV("substring", 3)),
    Binding("strlen", PrimOpV("strlen", 1)),
    Binding("equal?", PrimOpV("equal?", 2)),
    Binding("error", PrimOpV("error", 1)),
    Binding("true", BoolV(TRUE)),
    Binding("false", BoolV(FALSE))
)

# Primitive test
stopifnot(
    identical(
        interp(AppC(IdC("+"), list(NumC(1), NumC(2))), top_env),
        NumV(3)
    )
)

cat("Primitive test passed!\n")

#Primitive tests

#Subtraction
stopifnot(
    identical(
        interp(AppC(IdC("-"), list(NumC(8), NumC(3))), top_env),
        NumV(5)
    )
)

#Multiplication
stopifnot(
    identical(
        interp(AppC(IdC("*"), list(NumC(4), NumC(3))), top_env),
        NumV(12)
    )
)

#Division
stopifnot(
    identical(
        interp(AppC(IdC("/"), list(NumC(8), NumC(2))), top_env),
        NumV(4)
    )
)

#Less than or equal: true
stopifnot(
    identical(
        interp(AppC(IdC("<="), list(NumC(3), NumC(4))), top_env),
        BoolV(TRUE)
    )
)

#Less than or equal: false
stopifnot(
    identical(
        interp(AppC(IdC("<="), list(NumC(5), NumC(4))), top_env),
        BoolV(FALSE)
    )
)

#String length
stopifnot(
    identical(
        interp(AppC(IdC("strlen"), list(StrC("hello"))), top_env),
        NumV(5)
    )
)

#Empty string length
stopifnot(
    identical(
        interp(AppC(IdC("strlen"), list(StrC(""))), top_env),
        NumV(0)
    )
)

#Substring: start is included, end is excluded
stopifnot(
    identical(
        interp(
            AppC(IdC("substring"), list(StrC("hello"), NumC(1), NumC(4))),
            top_env
        ),
        StringV("ell")
    )
)

#Substring: equal indices produce an empty string
stopifnot(
    identical(
        interp(
            AppC(IdC("substring"), list(StrC("hello"), NumC(2), NumC(2))),
            top_env
        ),
        StringV("")
    )
)

#Equal numbers
stopifnot(
    identical(
        interp(AppC(IdC("equal?"), list(NumC(5), NumC(5))), top_env),
        BoolV(TRUE)
    )
)

#Different numbers
stopifnot(
    identical(
        interp(AppC(IdC("equal?"), list(NumC(5), NumC(6))), top_env),
        BoolV(FALSE)
    )
)

#Equal strings
stopifnot(
    identical(
        interp(AppC(IdC("equal?"), list(StrC("hi"), StrC("hi"))), top_env),
        BoolV(TRUE)
    )
)

#Different strings
stopifnot(
    identical(
        interp(AppC(IdC("equal?"), list(StrC("hi"), StrC("bye"))), top_env),
        BoolV(FALSE)
    )
)

#Equal booleans
stopifnot(
    identical(
        interp(AppC(IdC("equal?"), list(IdC("true"), IdC("true"))), top_env),
        BoolV(TRUE)
    )
)

#Different booleans
stopifnot(
    identical(
        interp(AppC(IdC("equal?"), list(IdC("true"), IdC("false"))), top_env),
        BoolV(FALSE)
    )
)

#Different value types are not equal
stopifnot(
    identical(
        interp(AppC(IdC("equal?"), list(NumC(5), StrC("5"))), top_env),
        BoolV(FALSE)
    )
)

#Primitive operators are not equal, even to themselves
stopifnot(
    identical(
        interp(AppC(IdC("equal?"), list(IdC("+"), IdC("+"))), top_env),
        BoolV(FALSE)
    )
)

#Closures are not equal, even when they come from the same binding
closure_env <- c(
    list(Binding("f", interp(LamC(c("x"), IdC("x")), top_env))),
    top_env
)

stopifnot(
    identical(
        interp(AppC(IdC("equal?"), list(IdC("f"), IdC("f"))), closure_env),
        BoolV(FALSE)
    )
)


#Error test helper

#Returns TRUE when evaluating expr signals an error containing expected.
check_error <- function(expr, expected)
    {
        tryCatch(
            {
                force(expr)
                FALSE
            },
            error = function(err)
            {
                grepl(expected, conditionMessage(err), fixed = TRUE)
            }
        )
    }


#Primitive error tests

#Division by zero
stopifnot(
    check_error(
        interp(AppC(IdC("/"), list(NumC(5), NumC(0))), top_env),
        "DRMG: division by zero"
    )
)

#Arithmetic with a string
stopifnot(
    check_error(
        interp(AppC(IdC("+"), list(NumC(1), StrC("hello"))), top_env),
        "requires two numbers"
    )
)

#String length with a number
stopifnot(
    check_error(
        interp(AppC(IdC("strlen"), list(NumC(5))), top_env),
        "strlen requires a string"
    )
)

#Substring with the wrong type
stopifnot(
    check_error(
        interp(
            AppC(IdC("substring"), list(NumC(5), NumC(0), NumC(1))),
            top_env
        ),
        "substring requires a string and two numbers"
    )
)

#Substring with a negative index
stopifnot(
    check_error(
        interp(
            AppC(IdC("substring"), list(StrC("hello"), NumC(-1), NumC(2))),
            top_env
        ),
        "substring indices must be nonnegative integers"
    )
)

#Substring with a decimal index
stopifnot(
    check_error(
        interp(
            AppC(IdC("substring"), list(StrC("hello"), NumC(1.5), NumC(2))),
            top_env
        ),
        "substring indices must be nonnegative integers"
    )
)

#Substring with an end index beyond the string
stopifnot(
    check_error(
        interp(
            AppC(IdC("substring"), list(StrC("hello"), NumC(0), NumC(6))),
            top_env
        ),
        "substring indices are out of range"
    )
)

#Substring with the end before the start
stopifnot(
    check_error(
        interp(
            AppC(IdC("substring"), list(StrC("hello"), NumC(4), NumC(2))),
            top_env
        ),
        "substring indices are out of range"
    )
)

#User error
stopifnot(
    check_error(
        interp(AppC(IdC("error"), list(StrC("problem"))), top_env),
        'DRMG: user-error "problem"'
    )
)


#Interpreter error tests

#If test must be a boolean
stopifnot(
    check_error(
        interp(IfC(NumC(1), NumC(2), NumC(3)), top_env),
        "DRMG: if test must be boolean"
    )
)

#A number cannot be applied as a function
stopifnot(
    check_error(
        interp(AppC(NumC(5), list()), top_env),
        "DRMG: attempted to apply a non-function value"
    )
)

#Closure with too few arguments
stopifnot(
    check_error(
        interp(AppC(LamC(c("x"), IdC("x")), list()), top_env),
        "DRMG: function expected 1 arguments, got 0"
    )
)

#Closure with too many arguments
stopifnot(
    check_error(
        interp(
            AppC(LamC(c("x"), IdC("x")), list(NumC(1), NumC(2))),
            top_env
        ),
        "DRMG: function expected 1 arguments, got 2"
    )
)

#Primitive with the wrong number of arguments
stopifnot(
    check_error(
        interp(AppC(IdC("+"), list(NumC(1))), top_env),
        "DRMG: primitive + expected 2 arguments, got 1"
    )
)

#Unbound identifier through interp
stopifnot(
    check_error(
        interp(IdC("missing"), top_env),
        "DRMG : unbound identifier: missing"
    )
)

cat("Primitive and interpreter error tests passed!\n")