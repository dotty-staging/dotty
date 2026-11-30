open class A(open val theValue: Int):
    val theValueInA = theValue  # use the constructor parameter theValue
    def getTheValue = theValue  # virtual call to the getter theValue()

# B contains a field B.theValue$$local accessible using the getter
# B.theValue() which overrides A.theValue()
