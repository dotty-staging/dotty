@main def Test =
    def result = [a for a in Option(2) for _ = (if (True): sys.error("err"))]
    try:
        result
        ???
    except RuntimeException as e: assert(e.getMessage == "err")
