class E1 extends Exception
class E2 extends Exception
type E1or2 = E1 | E2

def caughtE1orE2(body: => Nothing): Boolean =
    try: body
    except E1or2 as ex: True
    except: False

@main def Test =
    assert:
        caughtE1orE2:
            raise:
                new E1:
                    pass
    assert:
        caughtE1orE2:
            raise:
                new E2:
                    pass
    assert:
        not:
            caughtE1orE2:
                raise:
                    new Exception:
                        pass
