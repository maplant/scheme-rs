//! Tests that no type lets its value change its brand. The first example of
//! each type compiles, so the other two fail because of the lifetimes.

macro_rules! invariant {
    ($($module:literal { $($name:ident $args:literal)* })*) => {
        $($(
            #[doc = example!("```", $module, $name, $args, "<'gc>(x: Branded<'gc>)")]
            #[doc = example!("```compile_fail", $module, $name, $args, "<'a: 'gc, 'gc>(x: Branded<'a>)")]
            #[doc = example!("```compile_fail", $module, $name, $args, "<'a, 'gc: 'a>(x: Branded<'a>)")]
            struct $name;
        )*)*
    };
}

macro_rules! example {
    ($fence:literal, $module:literal, $name:ident, $args:literal, $signature:literal) => {
        concat!(
            $fence,
            "\n",
            "type Branded<'gc> = scheme_rs::",
            $module,
            "::",
            stringify!($name),
            $args,
            ";\n",
            "fn change",
            $signature,
            " -> Branded<'gc> { x }\n",
            "```",
        )
    };
}

invariant! {
    "atomic" {
        AtomicBox "<'gc>"
    }
    "exceptions" {
        CompoundCondition "<'gc>"
        Irritants "<'gc>"
        StackTrace "<'gc>"
        SyntaxViolation "<'gc>"
        Who "<'gc>"
    }
    "fmt" {
        FmtRecord "<'gc, 'gc, 'gc>"
        Formatter "<'gc, 'gc>"
    }
    "gc" {
        Gc "<'gc, i32>"
        ValueSlot "<'gc>"
    }
    "hashtables" {
        EqualHashSet "<'gc>"
        EqualValue "<'gc>"
        HashTable "<'gc>"
    }
    "lists" {
        List "<'gc>"
        ListIterator "<'gc>"
        Pair "<'gc>"
        PairRef "<'gc, 'gc>"
    }
    "ports" {
        IoDecodingError "<'gc>"
        IoEncodingError "<'gc>"
        IoPortError "<'gc>"
        Port "<'gc>"
    }
    "proc" {
        Application "<'gc>"
        Args "<'gc>"
        CapturedContinuation "<'gc>"
        Execution "<'gc>"
        Procedure "<'gc>"
        Rest "<'gc>"
    }
    "records" {
        Embedded "<'gc, scheme_rs::atomic::AtomicBox<'static>>"
        EmbeddedRef "<'gc, 'gc>"
        Record "<'gc>"
        RecordConstructorDescriptor "<'gc>"
        RecordTypeDescriptor "<'gc>"
        RecordTypeDescriptorInner "<'gc>"
    }
    "stack" {
        SealedStackRecord "<'gc>"
        StackRecord "<'gc>"
    }
    "strings" {
        SchemeString "<'gc>"
    }
    "syntax" {
        Syntax "<'gc>"
        SyntaxKind "<'gc>"
    }
    "value" {
        Cell "<'gc>"
        UnpackedValue "<'gc>"
        UnpackedValueRef "<'gc, 'gc>"
        Value "<'gc>"
    }
    "vectors" {
        ByteVector "<'gc>"
        Vector "<'gc>"
    }
}
