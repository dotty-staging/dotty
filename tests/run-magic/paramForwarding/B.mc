class B(override val theValue: Int) extends A(42):
    val theValueInB = theValue

# Bz contains a field Bz.theValue$$local accessible using the getter
# Bz.theValue() which overrides A.theValue()
