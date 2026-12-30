use quote::quote;
use syn::{ItemTrait, MacroDelimiter, TraitItem};

#[test]
fn default_macro() {
    let tokens = quote! {
        trait Example {
            #[cfg(any())]
            default!();
            fn after();
        }
    };
    let item = syn::parse2::<ItemTrait>(tokens).unwrap();
    let [TraitItem::Macro(mac), TraitItem::Fn(after)] = item.items.as_slice() else {
        panic!("expected a macro and a method");
    };
    assert!(mac.mac.path.is_ident("default"));
    assert!(matches!(mac.mac.delimiter, MacroDelimiter::Paren(_)));
    assert!(mac.semi_token.is_some());
    assert_eq!(mac.attrs.len(), 1);
    assert!(mac.attrs[0].path().is_ident("cfg"));
    assert_eq!(after.sig.ident, "after");
}

#[test]
fn default_macro_path() {
    let tokens = quote! {
        trait Example {
            default::mac! {}
        }
    };
    let item = syn::parse2::<ItemTrait>(tokens).unwrap();
    let [TraitItem::Macro(mac)] = item.items.as_slice() else {
        panic!("expected a macro");
    };
    let path: Vec<_> = mac
        .mac
        .path
        .segments
        .iter()
        .map(|segment| segment.ident.to_string())
        .collect();
    assert_eq!(path, ["default", "mac"]);
    assert!(matches!(mac.mac.delimiter, MacroDelimiter::Brace(_)));
    assert!(mac.semi_token.is_none());
}

#[test]
fn trait_item_controls() {
    for tokens in [quote!(ordinary!();), quote!(r#default!();)] {
        assert!(matches!(
            syn::parse2::<TraitItem>(tokens).unwrap(),
            TraitItem::Macro(_),
        ));
    }

    for tokens in [
        quote!(default fn f() {}),
        quote!(default const N: u8 = 1;),
        quote!(default type A = u8;),
        quote!(
            #[cfg(any())]
            pub default fn f() {}
        ),
    ] {
        let TraitItem::Verbatim(verbatim) = syn::parse2::<TraitItem>(tokens.clone()).unwrap()
        else {
            panic!("expected a verbatim trait item");
        };
        assert_eq!(verbatim.to_string(), tokens.to_string());
    }

    for tokens in [
        quote!(default!()),
        quote!(default::mac![]),
        quote!(pub default!();),
        quote!(pub(crate) default::mac! {}),
    ] {
        assert!(syn::parse2::<TraitItem>(tokens).is_err());
    }
}
