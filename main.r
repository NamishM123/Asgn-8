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
