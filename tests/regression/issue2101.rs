use quote::ToTokens;
use syn::{parse_quote, ExprStruct};

#[test]
fn struct_update_after_unpunctuated_field() {
    fn check(expected: ExprStruct, omit_dots: bool) {
        let mut expr = expected.clone();
        expr.fields.pop_punct();
        if omit_dots {
            expr.dot2_token = None;
        }

        let reparsed = syn::parse2::<ExprStruct>(expr.to_token_stream()).unwrap();
        assert_eq!(reparsed, expected);
    }

    check(parse_quote!(S { a: 1, ..base }), false);
    check(parse_quote!(S { a: 1, ..base }), true);
    check(parse_quote!(S { a: 1, .. }), false);
}
