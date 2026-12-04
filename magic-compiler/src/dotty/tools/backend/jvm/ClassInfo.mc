# package dotty.tools
# package backend
# package jvm
from java.util.concurrent import ConcurrentHashMap
from .org.objectweb import asm
from .dotty.tools.backend.jvm.BTypes import InternalName
from .dotty.tools.backend.jvm.BTypes.ClassBType import runtimeNullInternalName
from .dotty.tools.backend.jvm.opt import InlineInfoAttribute, OptimizerWarning
from .dotty.tools.dotc.core import Definitions
from scala.collection import SortedMap
from .org.objectweb.asm import Opcodes
from .BTypes import ClassBType

#[*
 * InnerClass and EnclosingMethod attributes (EnclosingMethod is displayed as OUTERCLASS in asm).
 *
 * In this summary, "class" means "class or interface".
 *
 * JLS: http://docs.oracle.com/javase/specs/jls/se8/html/index.html
 * JVMS: http://docs.oracle.com/javase/specs/jvms/se8/html/index.html
 *
 * Terminology
 * -----------
 *
 *  - Nested class (JLS 8): class whose declaration occurs within the body of another class
 *
 *  - Top-level class (JLS 8): non-nested class
 *
 *  - Inner class (JLS 8.1.3): nested class that is not (explicitly or implicitly) static
 *
 *  - Member class (JLS 8.5): class directly enclosed in the body of a class (and not, for
 *    example, defined in a method). Member classes cannot be anonymous. May be static.
 *
 *  - Local class (JLS 14.3): nested, non-anonymous class that is not a member of a class
 *    - cannot be static (therefore they are "inner" classes)
 *    - can be defined in a method, a constructor or in an initializer block
 *
 *  - Initializer block (JLS 8.6 / 8.7): block of statements in a java class
 *    - static initializer: executed before constructor body
 *    - instance initializer: executed when class is initialized (instance creation, static
 *      field access, ...)
 *
 *  - A static nested class can be defined as
 *    - a static member class (explicitly static), or
 *    - a member class of an interface (implicitly static)
 *    - local classes are never static, even if they are defined in a static method.
 *
 *   Note: it is NOT the case that all inner classes (non-static) have an outer pointer. Example:
 *     class C { static void foo { class D {} } }
 *   The class D is an inner class (non-static), but javac does not add an outer pointer to it.
 *
 * InnerClass
 * ----------
 *
 * The JVMS 4.7.6 requires an entry for every class mentioned in a CONSTANT_Class_info in the
 * constant pool (CP) that is not a member of a package (JLS 7.1).
 *
 * The JLS 13.1, points 9. / 10. requires: a class must reference (in the CP)
 *  - its immediately enclosing class
 *  - all of its member classes
 *  - all local and anonymous classes that are referenced (or declared) elsewhere (method,
 *    constructor, initializer block, field initializer)
 *
 * In a comment, the 4.7.6 spec says: this implies an entry in the InnerClass attribute for
 *  - All enclosing classes (except the outermost, which is top-level)
 *    - My comment: not sure how this is implied, below (*) a Java counter-example.
 *      In any case, the Java compiler seems to add all enclosing classes, even if they are not
 *      otherwise mentioned in the CP. So we should do the same.
 *  - All nested classes (including anonymous and local, but not transitively)
 *
 * Fields in the InnerClass entries:
 *  - inner class: the (nested) class C we are talking about
 *  - outer class: the class of which C is a member. Has to be null for non-members, i.e. for
 *                 local and anonymous classes. NOTE: this co-incides with the presence of an
 *                 EnclosingMethod attribute (see below)
 *  - inner name:  A string with the simple name of the inner class. Null for anonymous classes.
 *  - flags:       access property flags, details in JVMS, table in 4.7.6. Static flag: see
 *                 discussion below.
 *
 *
 * Note 1: when a nested class is present in the InnerClass attribute, all of its enclosing
 * classes have to be present as well (by the rules above). Example:
 *
 *   class Outer { class I1 { class I2 { } } }
 *   class User { Outer.I1.I2 foo() { } }
 *
 * The return type "Outer.I1.I2" puts "Outer$I1$I2" in the CP, therefore the class is added to the
 * InnerClass attribute. For this entry, the "outer class" field will be "Outer$I1". This in turn
 * adds "Outer$I1" to the CP, which requires adding that class to the InnerClass attribute.
 * (For local / anonymous classes this would not be the case, since the "outer class" attribute
 *  would be empty. However, no class (other than the enclosing class) can refer to them, as they
 *  have no name.)
 *
 * In the current implementation of the Scala compiler, when adding a class to the InnerClass
 * attribute, all of its enclosing classes will be added as well. Javac seems to do the same,
 * see (*).
 *
 *
 * Note 2: If a class name is mentioned only in a CONSTANT_Utf8_info, but not in a
 * CONSTANT_Class_info, the JVMS does not require an entry in the InnerClass attribute. However,
 * the Java compiler seems to add such classes anyway. For example, when using an annotation, the
 * annotation class is stored as a CONSTANT_Utf8_info in the CP:
 *
 *   `@O.Ann void foo() { }`
 *
 * adds "const #13 = Asciz LO$Ann;;" in the constant pool. The "RuntimeInvisibleAnnotations"
 * attribute refers to that constant pool entry. Even though there is no other reference to
 * `O.Ann`, the java compiler adds an entry for that class to the InnerClass attribute (which
 * entails adding a CONSTANT_Class_info for the class).
 *
 *
 *
 * EnclosingMethod
 * ---------------
 *
 * JVMS 4.7.7: the attribute must be present "if and only if it represents a local class
 * or an anonymous class" (i.e. not for member classes).
 *
 * The attribute is mis-named, it should be called "EnclosingClass". It has to be defined for all
 * local and anonymous classes, no matter if there is an enclosing method or not. Accordingly, the
 * "class" field (see below) must be always defined, while the "method" field may be null.
 *
 * NOTE: When a EnclosingMethod attribute is required (local and anonymous classes), the "outer"
 * field in the InnerClass table must be null.
 *
 * Fields:
 *  - class:  the enclosing class
 *  - method: the enclosing method (or constructor). Null if the class is not enclosed by a
 *            method, i.e. for
 *             - local or anonymous classes defined in (static or non-static) initializer blocks
 *             - anonymous classes defined in initializer blocks or field initializers
 *
 *            Note: the field is required for anonymous classes defined within local variable
 *            initializers (within a method), Java example below (**).
 *
 *            For local and anonymous classes in initializer blocks or field initializers, and
 *            class-level anonymous classes, the scala compiler sets the "method" field to null.
 *
 *
 * (*)
 *   public class Test {
 *     void foo() {
 *       class Foo1 {
 *         // constructor statement block
 *         {
 *           class Foo2 {
 *             class Foo3 { }
 *           }
 *         }
 *       }
 *     }
 *   }
 *
 * The class file Test$1Foo1$1Foo2$Foo3 has no reference to the class Test$1Foo1, however it
 * still contains an InnerClass attribute for Test$1Foo1.
 * Maybe this is just because the Java compiler follows the JVMS comment ("InnerClasses
 * information for each enclosing class").
 *
 *
 * (**)
 *   void foo() {
 *     // anonymous class defined in local variable initializer expression.
 *     Runnable x = true ? (new Runnable() {
 *       public void run() { return; }
 *     }) : null;
 *   }
 *
 * The EnclosingMethod attribute of the anonymous class mentions "foo" in the "method" field.
 *
 *
 * Java Compatibility
 * ------------------
 *
 * In the InnerClass entry for classes in top-level modules, the "outer class" is emitted as the
 * mirror class (or the existing companion class), i.e. C1 is nested in T (not T$).
 * For classes nested in a nested object, the "outer class" is the module class: C2 is nested in T$N$
 * object T {
 *   class C1
 *   object N { class C2 }
 * }
 *
 * Reason: java compatibility. It's a "best effort" "solution". If you want to use "C1" from Java, you
 * can write "T.C1", and the Java compiler will translate that to the classfile T$C1.
 *
 * If we would emit the "outer class" of C1 as "T$", then in Java you'd need to write "T$.C1"
 * because the java compiler looks at the InnerClass attribute to find if an inner class exists.
 * However, the Java compiler would then translate the '.' to '$' and you'd get the class name
 * "T$$C1". This class file obviously does not exist.
 *
 * Directly using the encoded class name "T$C1" in Java does not work: since the classfile
 * describes a nested class, the Java compiler hides it from the classpath and will report
 * "cannot find symbol T$C1". This means that the class T.N.C2 cannot be referenced from a
 * Java source file in any way.
 *
 *
 * STATIC flag
 * -----------
 *
 * Java: static member classes have the static flag in the InnerClass attribute, for example B in
 *   class A { static class B { } }
 *
 * The spec is not very clear about when the static flag should be emitted. It says: "Marked or
 * implicitly static in source."
 *
 * The presence of the static flag does NOT coincide with the absence of an "outer" field in the
 * class. The java compiler never puts the static flag for local classes, even if they don't have
 * an outer pointer:
 *
 *   class A {
 *     void f()        { class B {} }
 *     static void g() { class C {} }
 *   }
 *
 * B has an outer pointer, C doesn't. Both B and C are NOT marked static in the InnerClass table.
 *
 * It seems sane to follow the same principle in the Scala compiler. So:
 *
 *   package p
 *   object O1 {
 *     class C1 // static inner class
 *     object O2 { // static inner module
 *       def f = {
 *         class C2 { // non-static inner class, even though there's no outer pointer
 *           class C3 // non-static, has an outer pointer
 *         }
 *       }
 *     }
 *   }
 *
 * Mirror Classes
 * --------------
 *
 * TODO: innerclass attributes on mirror class
]#

case class ClassInfo(superClass: Option[ClassBType], interfaces: List[ClassBType], flags: Int, nestedClasses: List[ClassBType], nestedInfo: Option[NestedInfo], inlineInfo: InlineInfo)
"""The type info for a class. Used for symboltable-independent subtype checks in the backend.

   @param superClass    The super class, not defined for class java/lang/Object.
   @param interfaces    All transitively implemented interfaces, except for those inherited
                        through the superclass.

   @param flags         The java flags, obtained through `javaFlags`. Used also to derive
                        the flags for InnerClass entries.

   @param nestedClasses Classes nested in this class. Those need to be added to the
                        InnerClass table, see the InnerClass spec summary above.

   @param nestedInfo    If this describes a nested class, information for the InnerClass table.
   @param inlineInfo    Inlining information for this class, if requested and available.
"""
