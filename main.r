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
