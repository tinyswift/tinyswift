//! String methods and the conversions between strings, characters and
//! arrays of characters. Strings are reference-counted UTF-8 buffers (see
//! the runtime library); a `Character` is a string holding one grapheme
//! cluster.

use super::*;

impl<'a> FnBuilder<'a> {
    /// Built-in `String` methods.
    pub(super) fn string_call(
        &mut self,
        e: &'a Expr,
        name: &str,
        callee: &'a Callee,
        args: &'a [Arg],
    ) -> Result<Vec<Value>> {
        let Callee::Method(recv, _, _) = callee else { unreachable!() };
        if name == "String.append" {
            let v = self.one(&args[0].value)?;
            let pl = self.place(recv)?;
            let cur = self.read_place(&pl);
            let s = self.emit_call("rt:_tsStrAppend", vec![cur[0], v], &[Type::String]);
            self.write_place(&pl, s);
            self.end_place(&pl);
            self.release(&[v]);
            return Ok(vec![]);
        }
        let r = self.one(recv)?;
        let mut vals = Vec::new();
        for a in args {
            vals.push(self.one(&a.value)?);
        }
        let out = match name {
            "String.contains" | "String.hasPrefix" | "String.hasSuffix" => {
                let f = format!("rt:_tsStr{}{}", name[7..8].to_uppercase(), &name[8..]);
                self.emit_call(&f, vec![r, vals[0]], &[Type::Bool])
            }
            "String.uppercased" | "String.lowercased" => {
                let upper = self.boolean(name == "String.uppercased");
                self.emit_call("rt:_tsStrMapCase", vec![r, upper], &[Type::String])
            }
            "String.reversed" => {
                let chars = self.string_chars(r);
                let n = self.array_count(chars);
                let two = self.int(2);
                let half = self.emit(Type::Int, Op::Binary(BinOp::Div, n, two));
                self.for_index(half, |b, i| {
                    let one = b.int(1);
                    let last = b.emit(Type::Int, Op::Binary(BinOp::WSub, n, one));
                    let j = b.emit(Type::Int, Op::Binary(BinOp::WSub, last, i));
                    let x = b.load_element(chars, i, Type::Character);
                    let y = b.load_element(chars, j, Type::Character);
                    b.store_element(chars, i, Type::Character, &y);
                    b.store_element(chars, j, Type::Character, &x);
                    Ok(())
                })?;
                vec![chars]
            }
            "String.split" => {
                let t = Type::array(Type::String);
                let n = self.emit_call("rt:_tsStrCount", vec![r], &[Type::Int])[0];
                self.hidden += 1;
                let (start, out) = (format!("$ps{}", self.hidden), format!("$pa{}", self.hidden));
                self.declare_ty(&start, Type::Int);
                self.declare_ty(&out, t);
                let zero = self.int(0);
                self.write_var(&start, vec![zero]);
                let empty = self.constant(t, Const::Int(0));
                self.write_var(&out, vec![empty]);
                let sep = vals[0];
                self.loop_while(
                    |b| {
                        let s = b.read_var(&start)[0];
                        b.emit(Type::Bool, Op::Binary(BinOp::Le, s, n))
                    },
                    |b| {
                        let s = b.read_var(&start)[0];
                        let piece = b.emit_call("rt:_tsNextPiece", vec![r, s, sep], &[Type::Int, Type::Int]);
                        // Empty pieces are dropped, as in Swift.
                        let some = b.emit(Type::Bool, Op::Binary(BinOp::Gt, piece[0], s));
                        let (yes, next) = (b.new_block(), b.new_block());
                        b.branch(some, yes, next);
                        b.enter(yes);
                        let text = b.emit_call("rt:_tsSubstring", vec![r, s, piece[0]], &[Type::String]);
                        let a = b.read_var(&out)[0];
                        let a = b.push(t, a, &text);
                        b.write_var(&out, vec![a]);
                        b.jump(next);
                        b.enter(next);
                        b.write_var(&start, vec![piece[1]]);
                    },
                );
                self.read_var(&out)
            }
            _ => return Err(unsupported(e.span, &format!("'{name}'"))),
        };
        self.release(&[r]);
        self.release(&vals);
        Ok(out)
    }

    /// The characters of string `s` (borrowed), as a new `[Character]`.
    pub(super) fn string_chars(&mut self, s: Value) -> Value {
        let t = Type::array(Type::Character);
        let n = self.emit_call("rt:_tsStrCount", vec![s], &[Type::Int])[0];
        self.hidden += 1;
        let (at, out) = (format!("$ci{}", self.hidden), format!("$ca{}", self.hidden));
        self.declare_ty(&at, Type::Int);
        self.declare_ty(&out, t);
        let zero = self.int(0);
        self.write_var(&at, vec![zero]);
        let empty = self.constant(t, Const::Int(0));
        self.write_var(&out, vec![empty]);
        self.loop_while(
            |b| {
                let i = b.read_var(&at)[0];
                b.emit(Type::Bool, Op::Binary(BinOp::Lt, i, n))
            },
            |b| {
                let i = b.read_var(&at)[0];
                let j = b.emit_call("rt:_tsGraphemeEnd", vec![s, i], &[Type::Int])[0];
                let c = b.emit_call("rt:_tsSubstring", vec![s, i, j], &[Type::Character]);
                let a = b.read_var(&out)[0];
                let a = b.push(t, a, &c);
                b.write_var(&out, vec![a]);
                b.write_var(&at, vec![j]);
            },
        );
        self.read_var(&out)[0]
    }

    /// `String(chars)` for an array of characters (borrowed).
    pub(super) fn string_from_chars(&mut self, p: Value) -> Result<Value> {
        let n = self.array_count(p);
        self.build_string(|b| {
            b.for_index(n, |b, i| {
                let c = b.load_element(p, i, Type::Character);
                b.append("rt:_tsStrAppend", c);
                Ok(())
            })
        })
    }
}

impl<'a> FnBuilder<'a> {
    /// `Character` properties: `isLetter`, `asciiValue` and so on.
    pub(super) fn character_member(&mut self, base: &'a Expr, name: &str, span: Span) -> Result<Vec<Value>> {
        let c = self.one(base)?;
        let out = match name {
            "isASCII" | "asciiValue" => {
                let a = self.emit_call("rt:_tsCharAscii", vec![c], &[Type::Int])[0];
                let zero = self.int(0);
                let has = self.emit(Type::Bool, Op::Binary(BinOp::Ge, a, zero));
                if name == "isASCII" {
                    // A CR LF pair has an ASCII value but is not ASCII.
                    let n = self.emit_call("rt:_tsStrCount", vec![c], &[Type::Int])[0];
                    let one = self.int(1);
                    let single = self.emit(Type::Bool, Op::Binary(BinOp::Eq, n, one));
                    vec![self.emit(Type::Bool, Op::Binary(BinOp::And, has, single))]
                } else {
                    let v = self.select(has, a, zero, Type::Int);
                    vec![has, self.emit(Type::UInt8, Op::Truncate(v))]
                }
            }
            "wholeNumberValue" => {
                let a = self.emit_call("rt:_tsCharAscii", vec![c], &[Type::Int])[0];
                let n = self.emit_call("rt:_tsStrCount", vec![c], &[Type::Int])[0];
                let one = self.int(1);
                let single = self.emit(Type::Bool, Op::Binary(BinOp::Eq, n, one));
                let d0 = self.int(48);
                let d = self.emit(Type::Int, Op::Binary(BinOp::WSub, a, d0));
                let zero = self.int(0);
                let nine = self.int(9);
                let ge = self.emit(Type::Bool, Op::Binary(BinOp::Ge, d, zero));
                let le = self.emit(Type::Bool, Op::Binary(BinOp::Le, d, nine));
                let digit = self.emit(Type::Bool, Op::Binary(BinOp::And, ge, le));
                let has = self.emit(Type::Bool, Op::Binary(BinOp::And, digit, single));
                vec![has, self.select(has, d, zero, Type::Int)]
            }
            _ => {
                let bit = match name {
                    "isLetter" => 1,
                    "isNumber" => 2,
                    "isUppercase" => 4,
                    "isLowercase" => 8,
                    "isPunctuation" => 16,
                    "isWhitespace" => 32,
                    "isNewline" => 64,
                    _ => return Err(unsupported(span, &format!("'Character.{name}'"))),
                };
                let p = self.emit_call("rt:_tsCharProps", vec![c], &[Type::Int])[0];
                let mask = self.int(bit);
                let m = self.emit(Type::Int, Op::Binary(BinOp::BitAnd, p, mask));
                let zero = self.int(0);
                vec![self.emit(Type::Bool, Op::Binary(BinOp::Ne, m, zero))]
            }
        };
        self.release(&[c]);
        Ok(out)
    }

    /// `Int("42")`, `Double("2.5")` and so on: nil unless all of the
    /// string is a number that fits.
    pub(super) fn parse_number(&mut self, ty: Type, arg: &'a Expr) -> Result<Vec<Value>> {
        let s = self.one(arg)?;
        let r = if ty.is_float() {
            let r = self.emit_call("rt:_tsParseDouble", vec![s], &[Type::Bool, Type::Double]);
            let v = if ty == Type::Double { r[1] } else { self.emit(ty, Op::Convert(r[1])) };
            vec![r[0], v]
        } else {
            let (lo, hi) = ty.int_range().unwrap();
            let r = if lo < 0 {
                let (lo, hi) = (self.int(lo), self.int(hi));
                self.emit_call("rt:_tsParseInt", vec![s, lo, hi], &[Type::Bool, Type::Int])
            } else {
                let hi = self.constant(Type::UInt64, Const::Int(hi));
                self.emit_call("rt:_tsParseUInt", vec![s, hi], &[Type::Bool, Type::UInt64])
            };
            let v = if matches!(ty, Type::Int | Type::UInt64) { r[1] } else { self.emit(ty, Op::Truncate(r[1])) };
            vec![r[0], v]
        };
        self.release(&[s]);
        Ok(r)
    }

    /// `Character(s)`: traps unless `s` is exactly one grapheme cluster.
    pub(super) fn character_from(&mut self, arg: &'a Expr) -> Result<Vec<Value>> {
        let s = self.one(arg)?;
        if arg.ty == Type::Character {
            return Ok(vec![s]);
        }
        let n = self.emit_call("rt:_tsCharCount", vec![s], &[Type::Int])[0];
        let one = self.int(1);
        let ok = self.emit(Type::Bool, Op::Binary(BinOp::Eq, n, one));
        self.emit_void(Op::Check(
            ok,
            "Can't form a Character from a String containing more than one extended grapheme cluster".into(),
        ));
        Ok(vec![s])
    }
}
