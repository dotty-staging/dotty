open class NonVal(theValue: Int) extends A(theValue):
    def getTheValueInNonVal = theValue  # use the constructor parameter theValue

# X contains a field X.theValue$$local accessible using the getter
# X.theValue() which overrides A.theValue()
