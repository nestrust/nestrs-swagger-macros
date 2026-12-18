#![allow(non_snake_case)]

use proc_macro::TokenStream;
use proc_macro2::{TokenStream as TokenStream2, TokenTree};
use quote::quote;
use std::collections::BTreeMap;
use syn::parse::{Parse, ParseStream, Parser};
use syn::{
    Attribute, Expr, ExprLit, Fields, ImplItem, ItemImpl, ItemStruct, Lit, Meta, Result, Token,
    Type, parse_macro_input, parse_quote, punctuated::Punctuated,
};

#[proc_macro_attribute]
pub fn api_dto(_args: TokenStream, input: TokenStream) -> TokenStream {
    expand_api_dto(input)
}

#[proc_macro_attribute]
pub fn ApiDto(_args: TokenStream, input: TokenStream) -> TokenStream {
    expand_api_dto(input)
}

fn expand_api_dto(input: TokenStream) -> TokenStream {
    let mut item = parse_macro_input!(input as ItemStruct);
    ensure_api_schema_derive(&mut item);

    if let Fields::Named(fields) = &mut item.fields {
        for field in &mut fields.named {
            let mut attrs = Vec::new();
            for attr in std::mem::take(&mut field.attrs) {
                match expand_property(attr) {
                    Ok(expanded) => attrs.extend(expanded),
                    Err(err) => return err.to_compile_error().into(),
                }
            }
            field.attrs = attrs;
        }
    }

    quote!(#item).into()
}

#[proc_macro_attribute]
pub fn api_controller(args: TokenStream, input: TokenStream) -> TokenStream {
    expand_api_controller(args, input)
}

#[proc_macro_attribute]
pub fn ApiController(args: TokenStream, input: TokenStream) -> TokenStream {
    expand_api_controller(args, input)
}

fn expand_api_controller(args: TokenStream, input: TokenStream) -> TokenStream {
    let mut item = parse_macro_input!(input as ItemImpl);
    let options = parse_macro_input!(args as ApiControllerArgs);
    let controller_ty = match item.self_ty.as_ref() {
        Type::Path(path) => path,
        _ => {
            return syn::Error::new_spanned(
                &item.self_ty,
                "api_controller can only decorate impl Type",
            )
            .to_compile_error()
            .into();
        }
    };

    let (impl_generics, _, where_clause) = item.generics.split_for_impl();
    let native = item.attrs.iter().any(|attr| {
        attr.path()
            .segments
            .last()
            .is_some_and(|segment| segment.ident == "Controller")
    });
    let mut controller_tags = options.tags;
    let mut controller_metadata = Vec::new();
    let mut retained_impl_attrs = Vec::new();
    for attr in std::mem::take(&mut item.attrs) {
        if attr.path().is_ident("ApiTags") {
            controller_tags.extend(attr_string_args(&attr));
        } else if let Some(expr) = swagger_attr(&attr) {
            controller_metadata.push(expr);
        } else {
            retained_impl_attrs.push(attr);
        }
    }
    if native {
        let mut metadata = controller_metadata.clone();
        if !controller_tags.is_empty() {
            metadata.push((
                "swagger/apiUseTags",
                quote!(::swagger::ApiTags(vec![#(#controller_tags),*])),
            ));
        }
        // The Core expansion must see these before the inherent impl is consumed.
        retained_impl_attrs.extend(native_metadata_attrs(&metadata));
    }
    item.attrs = retained_impl_attrs;

    let mut routes = Vec::new();
    for impl_item in item.items.iter_mut() {
        let ImplItem::Fn(method) = impl_item else {
            continue;
        };
        let mut route: Option<(String, String)> = None;
        let mut metadata = Vec::new();
        let mut retained = Vec::new();

        for attr in method.attrs.drain(..) {
            if let Some(found) = route_attr(&attr) {
                route = Some(found);
                retained.push(attr);
            } else if let Some(expr) = swagger_attr(&attr) {
                metadata.push(expr);
            } else {
                retained.push(attr);
            }
        }
        if native && route.is_some() {
            retained.extend(native_metadata_attrs(&metadata));
        }
        method.attrs = retained;

        if let Some((http_method, path)) = route {
            let mut all_metadata = controller_metadata.clone();
            all_metadata.extend(metadata);
            let all_metadata = all_metadata.into_iter().map(|(_, value)| value);
            let guards = method
                .attrs
                .iter()
                .filter(|attr| attr.path().is_ident("cfg"));
            routes.push(quote! {
                #(#guards)* {
                controller = controller.with_route(::swagger::SwaggerRoute::from_metadata(
                    #path,
                    #http_method,
                    vec![#(#all_metadata),*],
                ));
                }
            });
        }
    }

    let base_path = options.path.unwrap_or_default();
    let tags = controller_tags
        .iter()
        .map(|tag| quote!(controller = controller.with_tag(#tag);));

    quote! {
        #item

        impl #impl_generics #controller_ty #where_clause {
            pub fn swagger_controller() -> ::swagger::SwaggerController {
                let mut controller = ::swagger::SwaggerController::new(#base_path);
                #(#tags)*
                #(#routes)*
                controller
            }
        }
    }
    .into()
}

fn ensure_api_schema_derive(item: &mut ItemStruct) {
    let has_schema = item.attrs.iter().any(|attr| {
        if !attr.path().is_ident("derive") {
            return false;
        }
        let Ok(list) = attr.meta.require_list() else {
            return false;
        };
        let parser = syn::punctuated::Punctuated::<syn::Path, syn::Token![,]>::parse_terminated;
        parser.parse2(list.tokens.clone()).is_ok_and(|paths| {
            paths.iter().any(|path| {
                path.segments.last().is_some_and(|segment| {
                    matches!(segment.ident.to_string().as_str(), "ApiSchema" | "ToSchema")
                })
            })
        })
    });

    if !has_schema {
        item.attrs.push(parse_quote!(#[derive(swagger::ApiSchema)]));
    }
}

// Field cfg_attr expressions can reach an outer attribute macro unexpanded.
// Preserve the predicate so rustc remains responsible for feature selection.
fn expand_property(attr: Attribute) -> Result<Vec<Attribute>> {
    let path = attr.path();
    if path.is_ident("ApiPropertyOptional") || path.is_ident("api_property_optional") {
        return schema_attrs_for(&attr, true);
    }
    if path.is_ident("ApiProperty") || path.is_ident("api_property")
        || path.is_ident("ApiResponseProperty") || path.is_ident("api_response_property")
    {
        return schema_attrs_for(&attr, false);
    }
    if !path.is_ident("cfg_attr") {
        return Ok(vec![attr]);
    }
    let args = attr.parse_args_with(Punctuated::<Meta, Token![,]>::parse_terminated)?;
    let mut args = args.into_iter();
    let Some(condition) = args.next() else {
        return Err(syn::Error::new_spanned(attr, "expected cfg_attr predicate"));
    };
    let mut expanded = Vec::new();
    for meta in args {
        for nested in expand_property(parse_quote!(#[#meta]))? {
            let meta = nested.meta;
            expanded.push(parse_quote!(#[cfg_attr(#condition, #meta)]));
        }
    }
    Ok(expanded)
}

fn schema_attrs_for(attr: &Attribute, optional: bool) -> Result<Vec<Attribute>> {
    let mut field_attrs = Vec::new();
    let mut forwarded = Vec::new();
    let response = attr.path().is_ident("ApiResponseProperty")
        || attr.path().is_ident("api_response_property");
    match &attr.meta {
        Meta::Path(_) => {}
        Meta::List(list) => {
            for clause in schema_clauses(list.tokens.clone()) {
                let first = clause.clone().into_iter().next();
                if let Some(TokenTree::Ident(key)) = first {
                    if key == "description" {
                        let entry = syn::parse2::<Meta>(clause)?;
                        let Meta::NameValue(entry) = entry else {
                            return Err(syn::Error::new_spanned(
                                entry,
                                "description must be a string literal",
                            ));
                        };
                        let Expr::Lit(ExprLit {
                            lit: Lit::Str(description),
                            ..
                        }) = entry.value
                        else {
                            return Err(syn::Error::new_spanned(
                                entry.value,
                                "description must be a string literal",
                            ));
                        };
                        field_attrs.push(parse_quote!(#[doc = #description]));
                        continue;
                    }
                    if (optional && key == "required") || (response && key == "read_only") {
                        continue;
                    }
                }
                forwarded.push(clause);
            }
        }
        Meta::NameValue(_) => {
            return Err(syn::Error::new_spanned(
                attr,
                "use parentheses for property options",
            ));
        }
    }
    if response {
        forwarded.push(quote!(read_only = true));
    }
    if optional {
        forwarded.push(quote!(required = false));
    }
    if !forwarded.is_empty() {
        field_attrs.push(parse_quote!(#[schema(#(#forwarded),*)]));
    }
    Ok(field_attrs)
}

// Keep Utoipa's option grammar intact (e.g. value_type = Map<String, Value>).
fn schema_clauses(tokens: TokenStream2) -> Vec<TokenStream2> {
    let mut result = Vec::new();
    let mut current = TokenStream2::new();
    let mut angles = 0usize;
    for token in tokens {
        if let TokenTree::Punct(punct) = &token {
            match punct.as_char() {
                '<' => angles += 1,
                '>' => angles = angles.saturating_sub(1),
                ',' if angles == 0 => {
                    result.push(std::mem::take(&mut current));
                    continue;
                }
                _ => {}
            }
        }
        current.extend([token]);
    }
    if !current.is_empty() {
        result.push(current);
    }
    result
}

fn native_metadata_attrs(entries: &[(&str, TokenStream2)]) -> Vec<Attribute> {
    let mut groups = BTreeMap::<_, Vec<_>>::new();
    for (key, value) in entries {
        groups.entry(*key).or_default().push(value);
    }
    groups.into_iter().map(|(key, values)| {
        parse_quote!(#[SetMetadata(#key, ::swagger::nativeMetadata({
            let mut merged = ::serde_json::Value::Null;
            for mut record in [#(#values),*] {
                let next = record.as_object_mut()
                    .and_then(|record| record.remove(#key))
                    .unwrap_or(::serde_json::Value::Null);
                match (&mut merged, next) {
                    (::serde_json::Value::Array(current), ::serde_json::Value::Array(next)) => current.extend(next),
                    (::serde_json::Value::Object(current), ::serde_json::Value::Object(next)) => current.extend(next),
                    (current, next) => *current = next,
                }
            }
            merged
        }))])
    }).collect()
}

#[derive(Default)]
struct ApiControllerArgs {
    path: Option<String>,
    tags: Vec<String>,
}

impl Parse for ApiControllerArgs {
    fn parse(input: ParseStream<'_>) -> Result<Self> {
        let mut options = Self::default();
        if input.is_empty() {
            return Ok(options);
        }
        if input.peek(Lit) {
            options.path = Some(parse_string(input)?);
            eat_comma(input)?;
        }
        while !input.is_empty() {
            let ident: syn::Ident = input.parse()?;
            input.parse::<Token![=]>()?;
            match ident.to_string().as_str() {
                "path" => options.path = Some(parse_string(input)?),
                "tag" => options.tags.push(parse_string(input)?),
                "tags" => options.tags = parse_string_array(input)?,
                _ => {
                    return Err(syn::Error::new_spanned(
                        ident,
                        "unsupported api_controller option",
                    ));
                }
            }
            eat_comma(input)?;
        }
        Ok(options)
    }
}

fn route_attr(attr: &Attribute) -> Option<(String, String)> {
    let method = match attr.path().segments.last()?.ident.to_string().as_str() {
        "Get" | "get" => "get",
        "Post" | "post" => "post",
        "Put" | "put" => "put",
        "Patch" | "patch" => "patch",
        "Delete" | "delete" => "delete",
        "Options" | "options" => "options",
        "Head" | "head" => "head",
        "All" | "all" => "all",
        _ => return None,
    };
    Some((
        method.to_owned(),
        openapi_path(&attr_first_string(attr).unwrap_or_default()),
    ))
}

fn swagger_attr(attr: &Attribute) -> Option<(&'static str, TokenStream2)> {
    match attr.path().segments.last()?.ident.to_string().as_str() {
        "ApiOperation" => {
            let object = attr_object_tokens(attr);
            Some((
                "swagger/apiOperation",
                quote!(::swagger::ApiOperation(::serde_json::json!(#object))),
            ))
        }
        "ApiResponse" => {
            let object = attr_object_tokens(attr);
            Some((
                "swagger/apiResponse",
                quote!(::swagger::ApiResponse(::serde_json::json!(#object))),
            ))
        }
        name if name.starts_with("Api") && name.ends_with("Response") => {
            let fn_name = syn::Ident::new(name, proc_macro2::Span::call_site());
            let object = attr_object_tokens(attr);
            Some((
                "swagger/apiResponse",
                quote!(::swagger::#fn_name(::serde_json::json!(#object))),
            ))
        }
        "ApiBearerAuth" => {
            let name = attr_first_string(attr);
            let expr = name
                .map(|name| quote!(Some(#name)))
                .unwrap_or_else(|| quote!(None));
            Some((
                "swagger/apiSecurity",
                quote!(::swagger::ApiBearerAuth(#expr)),
            ))
        }
        "ApiBasicAuth" => {
            let name = attr_first_string(attr);
            let expr = name
                .map(|name| quote!(Some(#name)))
                .unwrap_or_else(|| quote!(None));
            Some((
                "swagger/apiSecurity",
                quote!(::swagger::ApiBasicAuth(#expr)),
            ))
        }
        "ApiTags" => {
            let tags = attr_string_args(attr);
            Some((
                "swagger/apiUseTags",
                quote!(::swagger::ApiTags(vec![#(#tags),*])),
            ))
        }
        "ApiParam" | "ApiQuery" | "ApiBody" | "ApiHeader" => {
            let fn_name = attr.path().segments.last()?.ident.clone();
            let object = attr_object_tokens(attr);
            Some((
                "swagger/apiParameters",
                quote!(::swagger::#fn_name(::serde_json::json!(#object))),
            ))
        }
        _ => None,
    }
}

fn attr_object_tokens(attr: &Attribute) -> TokenStream2 {
    let Ok(list) = attr.meta.require_list() else {
        return quote!({});
    };
    if list.tokens.is_empty() {
        return quote!({});
    }
    if let Ok(expr) = list.parse_args::<Expr>()
        && matches!(expr, Expr::Lit(ExprLit { .. }))
    {
        return quote!({ "description": #expr });
    }
    let pairs = Punctuated::<Expr, Token![,]>::parse_terminated
        .parse2(list.tokens.clone())
        .ok()
        .into_iter()
        .flatten()
        .filter_map(json_pair_tokens)
        .collect::<Vec<_>>();
    quote!({ #(#pairs),* })
}

fn json_pair_tokens(expr: Expr) -> Option<TokenStream2> {
    let Expr::Assign(assign) = expr else {
        return None;
    };
    let key = match assign.left.as_ref() {
        Expr::Path(path) => path.path.segments.last()?.ident.to_string(),
        _ => return None,
    };
    let key = match key.as_str() {
        "type_" | "ty" => "type".to_owned(),
        "enum_" => "enum".to_owned(),
        other => other.to_owned(),
    };
    let value = match assign.right.as_ref() {
        Expr::Path(path) if key == "type" => {
            let name = path.path.segments.last()?.ident.to_string();
            quote!(#name)
        }
        other => quote!(#other),
    };
    Some(quote!(#key: #value))
}

fn attr_first_string(attr: &Attribute) -> Option<String> {
    attr_string_args(attr).into_iter().next()
}

fn attr_string_args(attr: &Attribute) -> Vec<String> {
    let Ok(list) = attr.meta.require_list() else {
        return Vec::new();
    };
    Punctuated::<Expr, Token![,]>::parse_terminated
        .parse2(list.tokens.clone())
        .map(|items| items.into_iter().filter_map(lit_string).collect())
        .unwrap_or_default()
}

fn lit_string(expr: Expr) -> Option<String> {
    match expr {
        Expr::Lit(ExprLit {
            lit: Lit::Str(value),
            ..
        }) => Some(value.value()),
        _ => None,
    }
}

fn parse_string(input: ParseStream<'_>) -> Result<String> {
    match input.parse::<Lit>()? {
        Lit::Str(value) => Ok(value.value()),
        lit => Err(syn::Error::new_spanned(lit, "expected string literal")),
    }
}

fn parse_string_array(input: ParseStream<'_>) -> Result<Vec<String>> {
    let content;
    syn::bracketed!(content in input);
    let mut values = Vec::new();
    while !content.is_empty() {
        values.push(parse_string(&content)?);
        eat_comma(&content)?;
    }
    Ok(values)
}

fn eat_comma(input: ParseStream<'_>) -> Result<()> {
    if input.peek(Token![,]) {
        input.parse::<Token![,]>()?;
    }
    Ok(())
}

fn openapi_path(path: &str) -> String {
    path.split('/')
        .map(|segment| {
            segment
                .strip_prefix(':')
                .map(|param| format!("{{{param}}}"))
                .unwrap_or_else(|| segment.to_owned())
        })
        .collect::<Vec<_>>()
        .join("/")
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn dto_options_translate_description_and_enforce_optional_not_nullable() {
        let attr = parse_quote!(#[ApiPropertyOptional(description = "Short name", required = true, value_type = Map<String, Value>)]);
        let attrs = schema_attrs_for(&attr, true).unwrap();
        let rendered = quote!(#(#attrs)*).to_string();
        assert!(rendered.contains("doc = \"Short name\""));
        assert!(rendered.contains("required = false"));
        assert!(rendered.contains("value_type = Map < String , Value >"));
        assert!(!rendered.contains("required = true"));
        assert!(!rendered.contains("nullable"));
        let attr = parse_quote!(#[ApiProperty(description = false)]);
        assert!(schema_attrs_for(&attr, false).is_err());
    }

    #[test]
    fn groups_repeated_entries_into_one_core_attribute_per_key() {
        let one = parse_quote!(#[ApiQuery(name = "first")]);
        let two = parse_quote!(#[ApiQuery(name = "second")]);
        let attrs =
            native_metadata_attrs(&[swagger_attr(&one).unwrap(), swagger_attr(&two).unwrap()]);
        assert_eq!(attrs.len(), 1);
        let rendered = quote!(#(#attrs)*).to_string();
        assert!(rendered.contains("SetMetadata"));
        assert!(rendered.contains("\"first\""));
        assert!(rendered.contains("\"second\""));
    }
}

#[cfg(test)]
#[test]
fn response_property_is_read_only_and_preserves_options() {
    let attr = parse_quote!(#[ApiResponseProperty(description = "Created", format = "date-time")]);
    let attrs = schema_attrs_for(&attr, false).unwrap();
    let output = quote!(#(#attrs)*).to_string();
    assert!(output.contains("read_only = true"));
    assert!(output.contains("Created"));
    assert!(output.contains("date-time"));
}

#[cfg(test)]
#[test]
fn conditional_properties_preserve_predicates_and_sibling_attributes() {
    let attrs = expand_property(parse_quote!(
        #[cfg_attr(feature = "api", ApiPropertyOptional(value_type = String), serde(default))]
    )).unwrap();
    assert_eq!(attrs.len(), 2);
    let expected: Attribute = parse_quote!(
        #[cfg_attr(feature = "api", schema(value_type = String, required = false))]
    );
    let sibling: Attribute = parse_quote!(#[cfg_attr(feature = "api", serde(default))]);
    assert_eq!(quote!(#(#attrs)*).to_string(), quote!(#expected #sibling).to_string());
    let nested = expand_property(parse_quote!(
        #[cfg_attr(unix, cfg_attr(feature = "api", ApiResponseProperty))]
    )).unwrap();
    let expected: Attribute = parse_quote!(
        #[cfg_attr(unix, cfg_attr(feature = "api", schema(read_only = true)))]
    );
    assert_eq!(quote!(#(#nested)*).to_string(), quote!(#expected).to_string());
}
