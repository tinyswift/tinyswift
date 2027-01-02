//! `MemoryLayout<T>`: how Swift lays out a `T` on 64-bit systems. Its
//! members are the library's (`more.swift`), which call functions such as
//! `__tsLayoutSize()`: the numbers for the type parameter `T` there. Those of
//! `__tsRawSize()` are for memory that `buffers.swift` reads and writes.

use super::*;

/// The size, alignment and number of bit patterns that no value has
/// (`None`: unknown), which tell how big an optional is.
#[derive(Clone, Copy)]
struct Layout {
    size: u64,
    alignment: u64,
    spare: Option<u64>,
}

/// As many as an optional ever needs here.
const MANY: u64 = 1 << 20;

/// Library structs whose stored properties are those of Swift's.
const LIKE_SWIFT: [&str; 8] = [
    "Range",
    "ClosedRange",
    "ContiguousArray",
    "UnsafeBufferPointer",
    "UnsafeMutableBufferPointer",
    "UnsafeRawBufferPointer",
    "UnsafeMutableRawBufferPointer",
    "Set",
];

impl Checker {
    fn layout(&self, t: Type, outer: &mut Vec<StructId>) -> Option<Layout> {
        let word = |words: u64, spare| Some(Layout { size: 8 * words, alignment: 8, spare: Some(spare) });
        if let Some(inner) = t.optional_inner() {
            let l = self.layout(inner, outer)?;
            return Some(match l.spare? {
                0 => Layout { size: l.size + 1, spare: None, ..l },
                n => Layout { spare: Some(n - 1), ..l },
            });
        }
        if let Some(elems) = t.tuple_elems() {
            return self.layout_of(elems.into_iter().map(|e| e.1), outer);
        }
        match t {
            Type::Void => Some(Layout { size: 0, alignment: 1, spare: Some(0) }),
            Type::Bool => Some(Layout { size: 1, alignment: 1, spare: Some(254) }),
            Type::Float => Some(Layout { size: 4, alignment: 4, spare: Some(0) }),
            Type::Double => word(1, 0),
            Type::String | Type::Character | Type::Func(_) => word(2, MANY),
            Type::Array(_) | Type::Dict(_) => word(1, MANY),
            Type::Pointer(_) if t.pointer_info().is_some() => word(1, 1),
            Type::Class(id) if self.struct_info(id).is_class => word(1, MANY),
            Type::Class(id) | Type::Struct(id) => {
                let info = self.struct_info(id);
                if standins::is_stand_in(&info.name) {
                    return word(1, 0);
                }
                let generic = self.instance_args.get(&id).map_or(info.name.as_str(), |(n, _)| n.as_str());
                if self.type_places.get(generic).is_some_and(|p| stdlib::is_library(*p)) {
                    if generic == "Set" {
                        return word(1, MANY);
                    }
                    if !LIKE_SWIFT.contains(&generic) {
                        return None;
                    }
                }
                // (Types that are part of themselves are found later.)
                if outer.contains(&id) {
                    return None;
                }
                outer.push(id);
                let all = self.layout_of(info.fields.iter().map(|f| f.ty), outer);
                outer.pop();
                all
            }
            Type::Enum(id) => {
                let info = self.struct_info(id);
                if info.cases.iter().any(|c| !c.payload.is_empty()) {
                    return None;
                }
                let n = info.cases.len() as u64;
                match n {
                    0 | 1 => Some(Layout { size: 0, alignment: 1, spare: Some(0) }),
                    2..=256 => Some(Layout { size: 1, alignment: 1, spare: Some(256 - n) }),
                    _ => None,
                }
            }
            _ => {
                let size = u64::from(t.int_info()?.0) / 8;
                Some(Layout { size, alignment: size, spare: Some(0) })
            }
        }
    }

    /// The layout of a struct or tuple of `parts`.
    fn layout_of(&self, parts: impl Iterator<Item = Type>, outer: &mut Vec<StructId>) -> Option<Layout> {
        let mut all = Layout { size: 0, alignment: 1, spare: Some(0) };
        for t in parts {
            let l = self.layout(t, outer)?;
            all.size = all.size.next_multiple_of(l.alignment) + l.size;
            all.alignment = all.alignment.max(l.alignment);
            all.spare = all.spare.zip(l.spare).map(|(a, b)| a.max(b));
        }
        Some(all)
    }

    /// Makes `__tsLayoutSize()` and its like the numbers they stand for.
    pub(super) fn rewrite_layout(&mut self, e: &mut Expr) -> Result<()> {
        let ExprKind::Call { callee: Callee::Name(n, _), args, .. } = &e.kind else { return Ok(()) };
        let (raw, what) = match (n.strip_prefix("__tsLayout"), n.strip_prefix("__tsRaw")) {
            (Some(w), _) => (false, w),
            (_, Some(w)) => (true, w),
            _ => return Ok(()),
        };
        let pick: fn(u64, u64) -> u64 = match what {
            "Size" => |size, _| size,
            "Stride" | "StrideOrZero" => |size, alignment| size.next_multiple_of(alignment).max(1),
            "Alignment" => |_, alignment| alignment,
            _ => return Ok(()),
        };
        let Some(t) = self.param("T").filter(|_| args.is_empty()) else { return Ok(()) };
        let stands_in = matches!(t, Type::Struct(id) if standins::is_stand_in(&self.struct_info(id).name));
        let known = match raw && !stands_in {
            true => self.raw_layout(t).map(|l| (l.size, l.alignment)),
            false => self.layout(t, &mut Vec::new()).map(|l| (l.size, l.alignment)),
        };
        let Some((size, alignment)) = known else {
            if what == "StrideOrZero" {
                e.kind = ExprKind::Int(0);
                return Ok(());
            }
            self.struct_order()?;
            let what = if raw { "raw memory" } else { "the memory layout" };
            return Err(Diagnostic::error(e.span, format!("{what} of '{t}' values is not supported yet")));
        };
        e.kind = ExprKind::Int(pick(size, alignment).into());
        Ok(())
    }
}
