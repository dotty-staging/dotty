# The import in WithImport.mc does not carry over to this file

class WithoutImport extends C:
    override def g() = 2                 # error
    override val v = 3                   # error
