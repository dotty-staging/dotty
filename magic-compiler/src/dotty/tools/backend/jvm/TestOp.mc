# package dotty.tools
# package backend
# package jvm
enum TestOp:
    """ Test operation."""
    case EQ, NE, LT, LE, GT, GE

    def negate(): TestOp =
        """ Returns the negation of this operation."""
        match self:
        case EQ: NE
        case NE: EQ
        case LT: GE
        case GE: LT
        case LE: GT
        case GT: LE

    def opcodeIF(): Int =
        match self:
        case EQ: org.objectweb.asm.Opcodes.IFEQ
        case NE: org.objectweb.asm.Opcodes.IFNE
        case LT: org.objectweb.asm.Opcodes.IFLT
        case GE: org.objectweb.asm.Opcodes.IFGE
        case LE: org.objectweb.asm.Opcodes.IFLE
        case GT: org.objectweb.asm.Opcodes.IFGT

    def opcodeIFICMP(): Int =
        match self:
        case EQ: org.objectweb.asm.Opcodes.IF_ICMPEQ
        case NE: org.objectweb.asm.Opcodes.IF_ICMPNE
        case LT: org.objectweb.asm.Opcodes.IF_ICMPLT
        case GE: org.objectweb.asm.Opcodes.IF_ICMPGE
        case LE: org.objectweb.asm.Opcodes.IF_ICMPLE
        case GT: org.objectweb.asm.Opcodes.IF_ICMPGT
