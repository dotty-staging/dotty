# scalajs: --skip

#############################################################################
# Programmation IV - 2002 - Week 06
#############################################################################

class Vector(_x: Double, _y: Double):
    """ Two-dimensional vector."""
    def x: Double = _x
    def y: Double = _y
    def +(that: Vector): Vector = new Vector(x + that.x, y + that.y)
    def *(scalar: Double): Vector = new Vector(x * scalar, y * scalar)
    def -(that: Vector): Vector = new Vector(x - that.x, y - that.y)
    def /(scalar: Double): Vector = new Vector(x / scalar, y / scalar)
    def norm: Double = Math.sqrt(x * x + y * y)

#############################################################################

class Frame(_origin: Vector, _edgeX: Vector, _edgeY: Vector):
    """ Frame."""
    def origin: Vector = _origin
    def edgeX: Vector = _edgeX
    def edgeY: Vector = _edgeY

    def coordMap(v: Vector): Vector = origin + (edgeX * v.x) + (edgeY * v.y)
    """ The vector v in the absolute (drawing) coordinate system"""

#############################################################################

abstract class Graphics(_width: Double, _height: Double):
    """ Space on which we can draw lines."""
    def width: Double = _width
    """ Width of the picture."""

    def height: Double = _height
    """ Height of the picture."""

    val frame: Frame
    """ Frame that represents the drawable area of the output device"""

    def plotLine(x1: Double, y1: Double, x2: Double, y2: Double): Unit
    """ Draw a line in device coordinates"""

    def drawLine(v1: Vector, v2: Vector): Unit =
        """ Draw a line in logical coordinates"""
        _v1 = frame.coordMap(v1)
        _v2 = frame.coordMap(v2)
        plotLine(_v1.x, _v1.y, _v2.x, _v2.y)

    def drawSegment(frm: Frame)(v1: Vector, v2: Vector): Unit =
        """ Draw a segment of the picture."""
        _v1 = frm.coordMap(v1)
        _v2 = frm.coordMap(v2)
        drawLine(_v1, _v2)

    def drawSegments(frm: Frame)(segments: List[Tuple2[Vector, Vector]]): Unit =
        """ Draw a list of segments on the picture."""
        if (segments.isEmpty): ()
        else:
            drawSegment(frm)(segments.head._1, segments.head._2)
            drawSegments(frm)(segments.tail)

    def drawPolySegment(frm: Frame)(points: List[Vector]): Unit =
        """ Draw a list of continuous segments on the picture."""
        if (not points.tail.isEmpty):
            drawSegment(frm)(points.head, points.tail.head)
            drawPolySegment(frm)(points.tail)

    def repaint = ()
    """ updates the contents of the output device"""

    def close: Unit
    """ Add the last touch to the picture."""

#############################################################################

class PostScript(filename: String, _width: Double, _height: Double) extends Graphics(_width, _height):
    """ Provides PostScript output. The name of the file is the first parameter
        of the constructor. The width and height determine the aspect ratio
    """
    def mm2ps(x: Double): Double = round(x * 72.0 / 25.4)
    """ Convert mm into 72th of inch."""

    def round(x: Double): Double = Math.floor(x * 100.0 + 0.5) / 100.0

    def scaleAndCenter(frm: Frame, ratio: Double): Frame =
        currentRatio = frm.edgeX.norm / frm.edgeY.norm
        if (currentRatio < ratio):
            newEdgeX = frm.edgeX
            newEdgeY = frm.edgeY * (currentRatio / ratio)
            newOrigin = frm.origin + ((frm.edgeY - newEdgeY) / 2)
            new Frame(newOrigin, newEdgeX, newEdgeY)
        else:
            newEdgeX = frm.edgeX * (ratio / currentRatio)
            newEdgeY = frm.edgeY
            newOrigin = frm.origin + ((frm.edgeX - newEdgeX) / 2)
            new Frame(newOrigin, newEdgeX, newEdgeY)

    val line_thickness: Double = 0.05
    """ Line thickness in millimeters."""

    val psWidth: Double = 210.0
    """ Width, height, left and right margins in mm."""

    val psHeight: Double = 297.0
    val psWidthMargin: Double = 15.0
    val psHeightMargin: Double = 15.0

    val frame: Frame =
        origin = new Vector(mm2ps(psWidthMargin), mm2ps(psHeightMargin))
        edgeX = new Vector(mm2ps(psWidth) - 2 * mm2ps(psWidthMargin), 0)
        edgeY = new Vector(0, mm2ps(psHeight) - 2 * mm2ps(psHeightMargin))
        scaleAndCenter(new Frame(origin, edgeX, edgeY), width / height)

    def plotLine(x1: Double, y1: Double, x2: Double, y2: Double): Unit =
        Console.println(round(x1) + " " + round(y1) + " m " + round(x2) + " " + round(y2) + " l")

    #[* Print the PS header.]#
    Console.println("%!PS-Adobe-3.0 EPSF-3.0\n%%Title: ProgrammationIV")
    Console.println("%%Creator: LAMP")
    Console.println("%%BoundingBox: 0 0 " + mm2ps(psWidth) + " " + mm2ps(psHeight))
    Console.println("%%EndComments\n")
    Console.println("/m {moveto} bind def\n/l {lineto} bind def\n")
    Console.println(mm2ps(line_thickness) + " setlinewidth\nnewpath")

    def close: Unit =
        """ Terminate the PS document and close the file stream."""
        Console.println("stroke\nshowpage\n%%EOF")
        Console.flush()

#############################################################################

object M0:
    type Painter = Frame => Unit
    """ Define the type of a painter as a function that takes a frame,
        draws itself onto it and returns nothing
    """

    def transformPainter(origin: Vector, newX: Vector, newY: Vector)(painter: Painter): Painter =
        """ Transform the frame in which the painter is to be drawn, hence
            changing the appearance of the painter
        """
        (frame: Frame) =>
            newOrigin = frame.coordMap(origin)
            newFrame = new Frame(newOrigin, frame.coordMap(newX) - newOrigin, frame.coordMap(newY) - newOrigin)
            painter(newFrame)

    def flipVert: Painter => Painter =
        """ Flip the painter vertically"""
        transformPainter(new Vector(0.0, 1.0), new Vector(1.0, 1.0), new Vector(0.0, 0.0))

    def flipHoriz: Painter => Painter =
        """ Flip the painter horizontally"""
        transformPainter(new Vector(1.0, 0.0), new Vector(0.0, 0.0), new Vector(1.0, 1.0))

    def beside(p1: Painter, p2: Painter): Painter =
        """ Compose a painter that draws p1 on the left of p2"""
        (frame: Frame) =>
            transformPainter(new Vector(0.0, 0.0), new Vector(0.5, 0.0), new Vector(0.0, 1.0))(p1)(frame)
            transformPainter(new Vector(0.5, 0.0), new Vector(1.0, 0.0), new Vector(0.5, 1.0))(p2)(frame)

    def below(p1: Painter, p2: Painter): Painter =
        """ Compose a painter that draws p1 below p2"""
        (frame: Frame) =>
            transformPainter(new Vector(0.0, 0.0), new Vector(1.0, 0.0), new Vector(0.0, 0.5))(p1)(frame)
            transformPainter(new Vector(0.0, 0.5), new Vector(1.0, 0.5), new Vector(0.0, 1.0))(p2)(frame)

    def rightSplit(painter: Painter, n: Int): Painter =
        if (n == 0): painter
        else:
            smaller = rightSplit(painter, n - 1)
            beside(painter, below(smaller, smaller))

    # A small test painter.
    def house(canvas: Graphics)(frame: Frame): Unit =
        canvas.drawPolySegment(frame):
            List(
                new Vector(0.0, 0.0),
                new Vector(1.0, 0.0),
                new Vector(1.0, 2.0 / 3.0),
                new Vector(0.0, 2.0 / 3.0),
                new Vector(0.5, 1.0),
                new Vector(1.0, 2.0 / 3.0),
                new Vector(0.0, 0.0),
                new Vector(0.0, 2.0 / 3.0),
                new Vector(1.0, 0.0)
            )
        canvas.repaint

    def test =
        psfile = "-"
        val canvas: Graphics = new PostScript(psfile, 2, 2)
        # the identity frame
        identFrame = new Frame(new Vector(0.0, 0.0), new Vector(1.0, 0.0), new Vector(0.0, 1.0))
        # Create a basic painter...
        val p: Painter = house(canvas)
        # ...then compose it with itself.
        threeHouses = beside(p, beside(p, flipVert(p)))
        # Use the painter to draw the final image.
        threeHouses(identFrame)
        # Don't forget to close the canvas!
        canvas.close

#############################################################################

object Test:
    def main(args: Array[String]): Unit =
        M0.test
        ()
#############################################################################
