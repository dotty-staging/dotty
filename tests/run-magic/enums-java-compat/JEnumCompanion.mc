trait JEnumCompanion[E <: JEnum[E]]:
    def valueOf(name: String): E
    def values: Array[E]
