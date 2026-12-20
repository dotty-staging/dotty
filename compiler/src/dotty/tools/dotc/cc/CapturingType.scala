package dotty.tools
package dotc
package cc

import core.*
import Types.*, Symbols.*, Contexts.*
import Decorators.i

/** Smart constructor and extractors for first-class capturing types (`CheckedCapturingType`
 *  and `RawCapturingType`).
 *
 *  Before phase `Setup` (and after `CheckCaptures` resets denotations), capturing types are
 *  represented as `RawCapturingType` (pickled as `CAPTURINGtype` in TASTy) and are transparent
 *  to subtyping and erasure. During `Setup` and `CheckCaptures`, active capturing types are
 *  represented as `CheckedCapturingType(parent, refs, isBoxed)`.
 */
object CapturingType:

  /** Smart constructor that
   *   - drops empty capture sets, except on Any
   *   - fuses compatible capturing types.
   *  An outer capturing type A can be fused with an inner capturing type B if their
   *  boxing status is the same or if A is boxed.
   */
  def apply(parent: Type, refs: CaptureSet, boxed: Boolean = false)(using Context): Type =
    assert(!boxed || !parent.derivesFromCapSet)
    if refs.isAlwaysEmpty && !parent.isAny && !refs.keepAlways && !parent.derivesFromCapability then
      parent
    else parent match
      case parent @ CapturingType(parent1, refs1) if refs == CaptureSet.Fluid =>
        // <fluid> displaces existing capture sets whether boxed or not
        apply(parent1, refs, boxed)
      case parent @ CapturingType(parent1, refs1) if boxed || !parent.isBoxed =>
        apply(parent1, refs ++ refs1, boxed)
      case _ =>
        val refs1 =
          if parent.derivesFromStateful then refs.associateWithStateful() else refs
        refs1.adoptClassifier(parent.inheritedClassifier)
        CheckedCapturingType(parent, refs1, boxed)

  /** An extractor for CapturingTypes. Capturing types are recognized if
   *   - the type is a CheckedCapturingType and we are in Setup or CheckCaptures, or
   *   - the type is a strict RawCapturingType and we are in CheckCaptures,
   *  but not if the IgnoreCaptures mode is set.
   *  Boxing status is returned separately by CaptureOps.isBoxed.
   */
  def unapply(tp: CapturingTypeBase)(using Context): Option[(Type, CaptureSet)] =
    if ctx.mode.is(Mode.IgnoreCaptures) then None
    else decomposeCapturingType(tp)

  /** Decompose `tp` as a capturing type without taking IgnoreCaptures into account */
  def decomposeCapturingType(using Context)(tp: Type, alsoRetains: Boolean = isCaptureChecking): Option[(Type, CaptureSet)] = tp match
    case CheckedCapturingType(parent, refs, _)
    if isCaptureCheckingOrSetup =>
      Some((parent, refs))
    case tp: RawCapturingType if tp.isStrict && alsoRetains =>
      // There are some circumstances where we cannot map raw capturing types
      // to checked capturing types, so this second recognizer path still has to exist.
      // One example is when checking capture sets of dependent function type results
      // for well-formedness.
      try Some((tp.parent, tp.toCaptureSet))
      catch case ex: IllegalCaptureRef => None
    case _ =>
      None

  /** Check whether a type is uncachable when computing `baseType`.
   *  We avoid caching capturing types when IgnoreCaptures mode is set.
   */
  def isUncachable(tp: Type)(using Context): Boolean =
    ctx.mode.is(Mode.IgnoreCaptures) && decomposeCapturingType(tp).isDefined

  object OrRetains:
     def unapply(tp: CapturingTypeBase)(using Context): Option[(Type, CaptureSet)] =
      if ctx.mode.is(Mode.IgnoreCaptures) then None
      else CapturingType.decomposeCapturingType(tp, alsoRetains = true)
end CapturingType
