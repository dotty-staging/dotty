trait JEnum[E <: JEnum[E]]:
    val self: reflect.Enum
    private val _self_ : {self} = self
    def name: String = productPrefix
