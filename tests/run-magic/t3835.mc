object Test extends App:
    # work around optimizer bug SI-5672  -- generates wrong bytecode for switches in arguments
    # virtpatmat happily emits a switch for a one-case switch
    # this is not the focus of this test, hence the temporary workaround
    def a =
        match (1, 2, 3):
        case (r, θ, φ): r + θ + φ

    println(a)

    def b =
        match 1:
        case é: é

    println(b)
