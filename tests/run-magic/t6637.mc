object Test extends App:
    try: List().head
    except java.util.NoSuchElementException: println("ok")
