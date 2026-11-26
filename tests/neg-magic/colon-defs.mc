#> using options -Ystop-after:parser

# A method body after ':' must be an indented block without an explicit result type

def single_line(x: Int): x + 1 # error

def no_body(x: Int):
def next = 1 # error

# Recovery from this error skips the rest of the file, so it comes last
def with_result_type(x: Int): Int: # error
    x
