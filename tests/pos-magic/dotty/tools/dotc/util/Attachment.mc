# package dotty.tools.dotc
# package util
from core.Contexts import Context

object Attachment:
    """ A class inheriting from Attachment.Container supports
        adding, removing and lookup of attachments. Attachments are typed key/value pairs.

        Attachments whose key is an instance of `StickyKey` will be kept when the attachments
        are copied using `withAttachmentsFrom`.
    """
    from Property import Key, StickyKey

    trait LinkSource:
        """ An implementation trait for attachments.
            Clients should inherit from Container instead.
        """
        private[Attachment] var next: Link[?] | Null

        def getAttachment[V](key: Key[V]): Option[V] =
            """ Optionally get attachment corresponding to `key`"""
            val nx = next
            if (nx == None): `None`
            else if (nx.key `eq` key): Some(nx.value.asInstanceOf[V])
            else: nx.getAttachment[V](key)

        def hasAttachment[V](key: Key[V]): Boolean =
            """ Does an attachment corresponding to `key` exist?"""
            val nx = next
            if (nx == None): False
            else if (nx.key `eq` key): True
            else: nx.hasAttachment[V](key)

        def attachment[V](key: Key[V]): V =
            """ The attachment corresponding to `key`.
                @throws NoSuchElementException  if no attachment with key exists
            """
            val nx = next
            if (nx == None): raise new NoSuchElementException
            else if (nx.key `eq` key): nx.value.asInstanceOf[V]
            else: nx.attachment(key)

        def attachmentOrElse[V](key: Key[V], default: V): V =
            """ The attachment corresponding to `key`, or `default`
                if no attachment with `key` exists.
            """
            val nx = next
            if (nx == None): default
            else if (nx.key `eq` key): nx.value.asInstanceOf[V]
            else: nx.attachmentOrElse(key, default)

        def putAttachment[V](key: Key[V], value: V): Option[V] =
            """ Add attachment with given `key` and `value`.
                @return  Optionally, the old attachment with given `key` if one existed before.
                The new attachment is added at the position of the old one, or at the end
                if no attachment with same `key` existed.
            """
            val nx = next
            if (nx == None):
                next := new Link(key, value, None)
                `None`
            else if (nx.key `eq` key):
                next := new Link(key, value, nx.next)
                Some(nx.value.asInstanceOf[V])
            else: nx.putAttachment(key, value)

        def removeAttachment[V](key: Key[V]): Option[V] =
            """ Remove attachment with given `key`, if it exists.
                @return  Optionally, the removed attachment with given `key` if one existed before.
            """
            val nx = next
            if (nx == None): `None`
            else if (nx.key `eq` key):
                next := nx.next
                Some(nx.value.asInstanceOf[V])
            else: nx.removeAttachment(key)

        def allAttachments: List[(Key[?], Any)] =
            """ The list of all keys and values attached to this container."""
            val nx = next
            if (nx == None): Nil else: (nx.key, nx.value) :: nx.allAttachments

    private[Attachment] class Link[+V](val key: Key[V], val value: V, var next: Link[?] | Null) extends LinkSource
    """ A private, concrete implementation class linking attachments."""

    trait Container extends LinkSource:
        """ A trait for objects that can contain attachments"""
        private[Attachment] var next: Link[?] | Null := None

        def withAttachmentsFrom(container: Container): {self} =
            """ Copy the sticky attachments from `container` to this container."""
            var current: Link[?] | Null := container.next
            while (current != None):
                if (current.key.isInstanceOf[StickyKey[?]]): putAttachment(current.key, current.value)
                current := current.next
            self

        def withAttachment[V](key: Key[V], value: V): {self} =
            putAttachment(key, value)
            self

        def pushAttachment[V](key: Key[V], value: V)(using ctx: Context): Unit =
            assert(not hasAttachment(key) or ctx.base.errorsToBeReported, s"duplicate attachment for key {key}")
            next := new Link(key, value, next)

        def removeAllAttachments(): Unit = next := None
