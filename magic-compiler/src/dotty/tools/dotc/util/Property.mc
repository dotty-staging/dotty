# package dotty.tools.dotc.util
object Property:
    """ Defines a key type with which to tag properties, such as attachments
        or context properties
    """
    open class Key[+V]
    """ The class of keys for properties of type V"""

    open class StickyKey[+V] extends Key[V]
    """The class of keys for sticky properties of type V

       Sticky properties are properties that should be copied over when their container
       is copied.
    """
