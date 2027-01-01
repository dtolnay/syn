#![allow(
    clippy::elidable_lifetime_names,
    clippy::needless_lifetimes,
    clippy::needless_pass_by_value,
    clippy::uninlined_format_args
)]

#[macro_use]
mod snapshot;

mod debug;

use proc_macro2::{Delimiter, Group, TokenStream, TokenTree};
use quote::{quote, ToTokens};
use syn::parse::Parser;
use syn::punctuated::Punctuated;
use syn::{parse_quote, token, ExprClosure, Item, Pat, PatTuple, PatType, Stmt, Token};

#[test]
fn test_pat_ident() {
    match Pat::parse_single.parse2(quote!(self)).unwrap() {
        Pat::Ident(_) => (),
        value => panic!("expected PatIdent, got {:?}", value),
    }
}

#[test]
fn test_pat_path() {
    match Pat::parse_single.parse2(quote!(self::CONST)).unwrap() {
        Pat::Path(_) => (),
        value => panic!("expected PatPath, got {:?}", value),
    }
}

#[test]
fn test_leading_vert() {
    // https://github.com/rust-lang/rust/blob/1.43.0/src/test/ui/or-patterns/remove-leading-vert.rs

    syn::parse_str::<Item>("fn f() {}").unwrap();
    syn::parse_str::<Item>("fn fun1(| A: E) {}").unwrap_err();
    syn::parse_str::<Item>("fn fun2(|| A: E) {}").unwrap_err();

    syn::parse_str::<Stmt>("let | () = ();").unwrap_err();
    syn::parse_str::<Stmt>("let (| A): E;").unwrap();
    syn::parse_str::<Stmt>("let (|| A): (E);").unwrap_err();
    syn::parse_str::<Stmt>("let (| A,): (E,);").unwrap();
    syn::parse_str::<Stmt>("let [| A]: [E; 1];").unwrap();
    syn::parse_str::<Stmt>("let [|| A]: [E; 1];").unwrap_err();
    syn::parse_str::<Stmt>("let TS(| A): TS;").unwrap();
    syn::parse_str::<Stmt>("let TS(|| A): TS;").unwrap_err();
    syn::parse_str::<Stmt>("let NS { f: | A }: NS;").unwrap();
    syn::parse_str::<Stmt>("let NS { f: || A }: NS;").unwrap_err();
}

#[test]
fn test_group() {
    let group = Group::new(Delimiter::None, quote!(Some(_)));
    let tokens = TokenStream::from_iter([TokenTree::Group(group)]);
    let pat = Pat::parse_single.parse2(tokens).unwrap();

    snapshot!(pat, @r#"
    Pat::TupleStruct {
        path: Path {
            segments: [
                PathSegment {
                    ident: "Some",
                },
            ],
        },
        elems: [
            Pat::Wild,
        ],
    }
    "#);
}

#[test]
fn test_ranges() {
    Pat::parse_single.parse_str("..").unwrap();
    Pat::parse_single.parse_str("..hi").unwrap();
    Pat::parse_single.parse_str("lo..").unwrap();
    Pat::parse_single.parse_str("lo..hi").unwrap();

    Pat::parse_single.parse_str("..=").unwrap_err();
    Pat::parse_single.parse_str("..=hi").unwrap();
    Pat::parse_single.parse_str("lo..=").unwrap_err();
    Pat::parse_single.parse_str("lo..=hi").unwrap();

    Pat::parse_single.parse_str("...").unwrap_err();
    Pat::parse_single.parse_str("...hi").unwrap_err();
    Pat::parse_single.parse_str("lo...").unwrap_err();
    Pat::parse_single.parse_str("lo...hi").unwrap();

    Pat::parse_single.parse_str("[lo..]").unwrap_err();
    Pat::parse_single.parse_str("[..=hi]").unwrap_err();
    Pat::parse_single.parse_str("[(lo..)]").unwrap();
    Pat::parse_single.parse_str("[(..=hi)]").unwrap();
    Pat::parse_single.parse_str("[lo..=hi]").unwrap();

    Pat::parse_single.parse_str("[_, lo.., _]").unwrap_err();
    Pat::parse_single.parse_str("[_, ..=hi, _]").unwrap_err();
    Pat::parse_single.parse_str("[_, (lo..), _]").unwrap();
    Pat::parse_single.parse_str("[_, (..=hi), _]").unwrap();
    Pat::parse_single.parse_str("[_, lo..=hi, _]").unwrap();
}

#[test]
fn test_tuple_comma() {
    let mut expr = PatTuple {
        attrs: Vec::new(),
        paren_token: token::Paren::default(),
        elems: Punctuated::new(),
    };
    snapshot!(expr.to_token_stream() as Pat, @"Pat::Tuple");

    expr.elems.push_value(parse_quote!(_));
    // Must not parse to Pat::Paren
    snapshot!(expr.to_token_stream() as Pat, @"
    Pat::Tuple {
        elems: [
            Pat::Wild,
            Token![,],
        ],
    }
    ");

    expr.elems.push_punct(<Token![,]>::default());
    snapshot!(expr.to_token_stream() as Pat, @"
    Pat::Tuple {
        elems: [
            Pat::Wild,
            Token![,],
        ],
    }
    ");

    expr.elems.push_value(parse_quote!(_));
    snapshot!(expr.to_token_stream() as Pat, @"
    Pat::Tuple {
        elems: [
            Pat::Wild,
            Token![,],
            Pat::Wild,
        ],
    }
    ");

    expr.elems.push_punct(<Token![,]>::default());
    snapshot!(expr.to_token_stream() as Pat, @"
    Pat::Tuple {
        elems: [
            Pat::Wild,
            Token![,],
            Pat::Wild,
            Token![,],
        ],
    }
    ");
}

#[test]
fn test_parenthesize_or() {
    #[track_caller]
    fn check<T: ToTokens>(printed: T, expected: TokenStream) {
        assert_eq!(printed.to_token_stream().to_string(), expected.to_string());
    }

    let or: Pat = parse_quote!(A | B);

    let Pat::Reference(mut reference) = parse_quote!(&_) else {
        unreachable!()
    };
    *reference.pat = or.clone();
    check(reference, quote!(&(A | B)));

    let Pat::Ident(mut ident) = parse_quote!(x @ _) else {
        unreachable!()
    };
    *ident.subpat.as_mut().unwrap().1 = or.clone();
    check(ident, quote!(x @ (A | B)));

    let Pat::Or(mut nested) = parse_quote!(_ | C) else {
        unreachable!()
    };
    nested.cases[0] = or.clone();
    check(nested, quote!((A | B) | C));

    let mut typed: PatType = parse_quote!(_: T);
    *typed.pat = or.clone();
    check(typed, quote!((A | B): T));

    let mut closure: ExprClosure = parse_quote!(|_, x| {});
    closure.inputs[0] = or.clone();
    check(closure, quote!(|(A | B), x| {}));

    let Stmt::Local(mut local) = parse_quote!(let _ = x;) else {
        unreachable!()
    };
    local.pat = or;
    check(local, quote!(let (A | B) = x;));

    // Already parenthesized, or in a position that permits it.
    check::<Pat>(parse_quote!(&(A | B)), quote!(&(A | B)));
    check::<Pat>(parse_quote!((A | B, C)), quote!((A | B, C)));
}

#[test]
fn test_parenthesize_half_open_range_in_slice() {
    let Pat::Slice(mut slice) = parse_quote!([_, x]) else {
        unreachable!()
    };
    for (range, expected) in [
        (quote!(1..), quote!([(1..), x])),
        (quote!(..=1), quote!([(..=1), x])),
        (quote!(1..=2), quote!([1..=2, x])),
    ] {
        slice.elems[0] = parse_quote!(#range);
        assert_eq!(slice.to_token_stream().to_string(), expected.to_string());
    }
}

#[test]
fn test_parenthesize_mut_ident_in_reference() {
    // `&(mut x)` binds a mutable `x` by value, whereas `&mut x` matches a
    // mutable reference and binds an immutable `x`, so dropping the
    // parentheses would change the meaning of the pattern.
    let Pat::Reference(mut reference) = parse_quote!(&_) else {
        unreachable!()
    };
    *reference.pat = parse_quote!(mut x);
    assert_eq!(
        reference.to_token_stream().to_string(),
        quote!(&(mut x)).to_string()
    );

    // Already parenthesized, or unambiguous without parentheses.
    for (pat, expected) in [
        (quote!(&(mut x)), quote!(&(mut x))),
        (quote!(&mut x), quote!(&mut x)),
        (quote!(&ref mut x), quote!(&ref mut x)),
    ] {
        let pat: Pat = parse_quote!(#pat);
        assert_eq!(pat.to_token_stream().to_string(), expected.to_string());
    }
}
