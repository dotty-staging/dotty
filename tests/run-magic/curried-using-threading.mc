case class Context(str: String)
def root(using Context): String = summon[Context].str
def narrow(using Context)(owner: String = root) = owner
witness object given_Context extends Context("alpha")
@main def Test = assert(narrow() == "alpha")
