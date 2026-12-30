use quote::ToTokens as _;
use syn::{parse_quote, Expr, ExprLit, Lit};

#[test]
fn test_negative_literal_method_receiver() {
    for (src, expected) in [("-1", "(- 1) . abs ()"), ("-1.5", "(- 1.5) . abs ()"), ("1", "1 . abs ()")] {
        let lit: Lit = syn::parse_str(src).unwrap();
        let mut expr: Expr = parse_quote!(x.abs());
        if let Expr::MethodCall(call) = &mut expr {
            *call.receiver = Expr::Lit(ExprLit {
                attrs: Vec::new(),
                lit,
            });
        }

        let tokens = expr.to_token_stream();
        assert_eq!(tokens.to_string(), expected);

        let reparsed: Expr = syn::parse2(tokens).unwrap();
        assert!(matches!(reparsed, Expr::MethodCall(_)));
    }
}
