#[
 * Port of DocStrings.scala from nsc
 * @author Martin Odersky
 * @author Felix Mulder
]#
# package dotty.tools.dotc.util
from scala.collection import mutable

object CommentParsing:
    """ The comment parsing in `dotc` is used by both the comment cooking and the
       scaladoc tool.

       The comment cooking is used to expand comments with `@inheritdoc` and
       `@define` annotations. The rest of the comment is untouched and later
       handled by scaladoc.
    """
    from .Chars import *

    def skipWhitespace(str: String, start: Int): Int =
        """ Returns index of string `str` following `start` skipping
            sequence of whitespace characters (but no newlines)
        """
        if (start < str.length and isWhitespace(str.charAt(start))): skipWhitespace(str, start + 1)
        else: start

    def skipIdent(str: String, start: Int): Int =
        """ Returns index of string `str` following `start` skipping
            sequence of identifier characters.
        """
        if (start < str.length and isIdentifierPart(str.charAt(start))): skipIdent(str, start + 1)
        else: start

    def skipTag(str: String, start: Int): Int =
        """ Returns index of string `str` following `start` skipping
            sequence of identifier characters.
        """
        if (start < str.length and (str.charAt(start)) == c'@'): skipIdent(str, start + 1) else: start

    def skipLineLead(str: String, start: Int): Int =
        " Returns index of string `str` after `start` skipping\n sequence of space and tab characters, possibly also containing\n a single `*` character or the `/``**` sequence.\n @pre  start == str.length || str(start) == `\\n`"
        if (start == str.length): start
        else:
            idx = skipWhitespace(str, start + 1)
            if (idx < str.length and str.charAt(idx) == c'*'): skipWhitespace(str, idx + 1)
            else if (idx + 2 < str.length and str.charAt(idx) == c'/' and str.charAt(idx + 1) == c'*' and str.charAt(idx + 2) == c'*'):
                skipWhitespace(str, idx + 3)
            else: idx

    def skipToEol(str: String, start: Int): Int =
        " Skips to next occurrence of `\\n` or to the position after the `/``**` sequence following index `start`."
        if (start + 2 < str.length and str.charAt(start) == c'/' and str.charAt(start + 1) == c'*' and str.charAt(start + 2) == c'*'):
            start + 3
        else if (start < str.length and str.charAt(start) != c'\n'): skipToEol(str, start + 1)
        else: start

    def findNext(str: String, start: Int)(p: Int => Boolean): Int =
        """ Returns first index following `start` and starting a line (i.e. after skipLineLead) or starting the comment
            which satisfies predicate `p`.
        """
        idx = skipLineLead(str, skipToEol(str, start))
        if (idx < str.length and not p(idx)): findNext(str, idx)(p) else: idx

    def findAll(str: String, start: Int)(p: Int => Boolean): List[Int] =
        """ Return first index following `start` and starting a line (i.e. after skipLineLead)
            which satisfies predicate `p`.
        """
        idx = findNext(str, start)(p)
        if (idx == str.length): List() else: idx :: findAll(str, idx)(p)

    def tagIndex(str: String, p: Int => Boolean = (idx => True)): List[(Int, Int)] =
        """ Produces a string index, which is a list of `sections`, i.e.,
            pairs of start/end positions of all tagged sections in the string.
            Every section starts with an at sign and extends to the next at sign,
            or to the end of the comment string, but excluding the final two
            characters which terminate the comment and any trailing whitespace.

            Also take usecases into account - they need to expand until the next
            usecase or the end of the string, as they might include other sections
            of their own
        """
        var indices := findAll(str, 0)(idx => str(idx) == c'@' and p(idx))
        indices := mergeUsecaseSections(str, indices)
        indices := mergeInheritdocSections(str, indices)
        # TODO: It'd be good to drop trailing whitespace here.
        # But we're too "early" in the pipeline, we still have to deal with '*' at the start of lines,
        # which we must not confuse with deliberate '*' inserted inside a line.
        match indices:
        case List(): List()
        case idxs: idxs `zip` (idxs.tail ::: List(str.length - 2))

    def mergeUsecaseSections(str: String, idxs: List[Int]): List[Int] =
        """Merge sections following a usecase into the usecase comment, so they
           can override the parent symbol's sections
        """
        match idxs.indexWhere(str.startsWith("@usecase", _)):
        case firstUCIndex if firstUCIndex != -1:
            commentSections = idxs.take(firstUCIndex)
            usecaseSections = idxs.drop(firstUCIndex).filter(str.startsWith("@usecase", _))
            commentSections ::: usecaseSections
        case _: idxs

    def mergeInheritdocSections(str: String, idxs: List[Int]): List[Int] =
        """Merge the inheritdoc sections, as they never make sense on their own"""
        idxs.filterNot(str.startsWith("@inheritdoc", _))

    def startsWithTag(str: String, section: (Int, Int), tag: String): Boolean =
        """ Does interval `iv` start with given `tag`?"""
        startsWithTag(str, section._1, tag)

    def startsWithTag(str: String, start: Int, tag: String): Boolean =
        str.startsWith(tag, start) and not isIdentifierPart(str.charAt(start + tag.length))

    def startTag(str: String, sections: List[(Int, Int)]): Int =
        """ The first start tag of a list of tag intervals,
            or the end of the whole comment - 2 if `list` is empty
        """
        match sections:
        case Nil: str.length - 2
        case (start, _) :: _: start

    def paramDocs(str: String, tag: String, sections: List[(Int, Int)]): Map[String, (Int, Int)] =
        """ A map from parameter names to start/end indices describing all parameter
            sections in `str` tagged with `tag`, where `sections` is the index of `str`.
        """
        Map() ++ sections.traverse: section =>
            if startsWithTag(str, section, tag):
                yield:
                    start = skipWhitespace(str, section._1 + tag.length)
                    (str.substring(start, skipIdent(str, start)), section)

    def groupDoc(str: String, sections: List[(Int, Int)]): Option[(Int, Int)] =
        """ Optionally start and end index of return section in `str`, or `None`
            if `str` does not have a @group.
        """
        sections `find` (startsWithTag(str, _, "@group"))

    def returnDoc(str: String, sections: List[(Int, Int)]): Option[(Int, Int)] =
        """ Optionally start and end index of return section in `str`, or `None`
            if `str` does not have a @return.
        """
        sections `find` (startsWithTag(str, _, "@return"))

    def variableName(str: String): String =
        """ Extracts variable name from a string, stripping any pair of surrounding braces and whitespace inside braces."""
        if (str.length >= 2 and str.charAt(0) == c'{{' and str.charAt(str.length - 1) == c'}}'):
            str.substring(1, str.length - 1).trim()
        else: str

    def skipVariable(str: String, start: Int): Int =
        """ Returns index following variable, or start index if no variable was recognized"""
        var idx := start
        if (idx < str.length and str.charAt(idx) == c'{{'):
            while:
                idx += 1
                idx < str.length and str.charAt(idx) != c'}}'
            : ()
            if (idx < str.length): idx + 1 else: start
        else:
            while (idx < str.length and isVarPart(str.charAt(idx))): idx += 1
            idx

    def sectionTagMap(str: String, sections: List[(Int, Int)]): Map[String, (Int, Int)] =
        """ A map from the section tag to section parameters"""
        Map() ++ [(extractSectionTag(str, section), section) for section in sections]

    def extractSectionTag(str: String, section: (Int, Int)): String =
        """ Extract the section tag, treating the section tag as an identifier"""
        str.substring(section._1, skipTag(str, section._1))

    def extractSectionParam(str: String, section: (Int, Int)): String =
        """ Extract the section parameter"""
        val (beg, _) = section
        assert:
            str.startsWith("@param", beg) or str.startsWith("@tparam", beg) or str.startsWith("@throws", beg)
        start = skipWhitespace(str, skipTag(str, beg))
        finish = skipIdent(str, start)
        str.substring(start, finish)

    def extractSectionText(str: String, section: (Int, Int)): (Int, Int) =
        """ Extract the section text, except for the tag and comment newlines"""
        val (beg, end) = section
        if (str.startsWith("@param", beg) or str.startsWith("@tparam", beg) or str.startsWith("@throws", beg)):
            (skipWhitespace(str, skipIdent(str, skipWhitespace(str, skipTag(str, beg)))), skipWhitespace(str, end))
        else: (skipWhitespace(str, skipTag(str, beg)), skipWhitespace(str, end))

    def cleanupSectionText(str: String): String =
        """ Cleanup section text"""
        var result := str.trim.replaceAll("\n\\s+\\*\\s+", " \n")
        while (result.endsWith("\n")): result := result.substring(0, str.length - 1)
        result

    def groupedSections(str: String, sections: List[(Int, Int)]): Map[String, List[(Int, Int)]] =
        """ A map from tag name to all boundaries for this tag"""
        map = mutable.Map.empty[String, List[(Int, Int)]].withDefaultValue(Nil)
        sections.reverse.foreach: bounds =>
            tag = extractSectionTag(str, bounds)
            map.update(tag, (skipTag(str, bounds._1), bounds._2) :: map(tag))
        map.toMap

    def removeSections(raw: String, xs: *String): String =
        sections = tagIndex(raw)

        toBeRemoved =
            [lines for section in xs for lines = sections `filter` (startsWithTag(raw, _, section))]

        end = startTag(raw, toBeRemoved.flatten.sortBy(_._1).toList)
        if (end == raw.length - 2): raw else: raw.substring(0, end) + "*/"
