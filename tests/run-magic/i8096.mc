def k: String =
    try: "WUT"
    except Throwable as t: println(s"Caught a case of {t}")
    "OK"

@main def Test = assert(k == "OK")
