use simlang_engine::frontend::{MAX_PARSE_DEPTH, MAX_SOURCE_BYTES, MAX_TOKENS, inspect};

fn method(expression: &str) -> String {
    format!("method Test {{\n    value = {expression}\n}}\n")
}
fn refusal(source: &[u8], expected: &str) {
    let diagnostic = inspect(source).expect_err("source must be refused");
    assert_eq!(diagnostic.code, expected, "{diagnostic}");
    assert!(
        diagnostic
            .to_json()
            .contains("\"dispatch_authorized\":false")
    );
}

#[test]
fn native_sample_mean_has_structural_declarations_and_no_execution_authority() {
    let source = include_bytes!("../../../examples/SampleMeanDemo.sl");
    let result = inspect(source).expect("native module parses");
    let output = result.to_json();
    for tag in [
        "method_declaration",
        "study_declaration",
        "execute_declaration",
        "report_declaration",
        "input_slot",
        "target_slot",
        "method_reference",
        "draw",
        "evaluation",
        "target_identity",
    ] {
        assert!(
            output.contains(&format!("\"tag\":\"{tag}\"")),
            "missing {tag}"
        );
    }
    for field in ["scientific_typing", "plan_ready", "dispatch_authorized"] {
        assert!(output.contains(&format!("\"{field}\":false")));
    }
    assert_eq!(result.tokens.last().unwrap().span.byte_start, source.len());
}

#[test]
fn naming_and_layout_do_not_select_a_scientific_implementation() {
    let original =
        std::str::from_utf8(include_bytes!("../../../examples/SampleMeanDemo.sl")).unwrap();
    let renamed = original
        .replace("SampleMean", "OtherEstimator")
        .replace("Average", "AnyAlias");
    assert!(inspect(renamed.as_bytes()).is_ok());
    let with_comments = format!("# a separate raw source\n{renamed}\n# final comment");
    assert!(inspect(with_comments.as_bytes()).is_ok());
}

#[test]
fn nfc_identifier_values_keep_distinct_original_spelling_and_spans() {
    let source = "method Cafe\u{301} {\n    value = 1\n}\n";
    let result = inspect(source.as_bytes()).unwrap();
    let name = &result.tokens[1];
    assert_eq!(name.kind, "NAME");
    assert_eq!(name.value, "Café");
    assert_eq!(name.raw, "Cafe\u{301}");
    assert_eq!(
        (
            name.span.byte_start,
            name.span.byte_end,
            name.span.line,
            name.span.column
        ),
        (7, 13, 1, 8)
    );
}

#[test]
fn hangul_algorithmic_composition_uses_the_pinned_profile() {
    let source = "method \u{1100}\u{1161}\u{11a8} { value = 1 }";
    let result = inspect(source.as_bytes()).unwrap();
    assert_eq!(result.tokens[1].value, "각");
    assert_eq!(result.tokens[1].raw, "\u{1100}\u{1161}\u{11a8}");
}

#[test]
fn canonical_combining_order_is_stable() {
    let a = inspect("method A\u{315}\u{300} { value = 1 }".as_bytes()).unwrap();
    let b = inspect("method À\u{315} { value = 1 }".as_bytes()).unwrap();
    assert_eq!(a.tokens[1].value, b.tokens[1].value);
    assert_ne!(a.tokens[1].raw, b.tokens[1].raw);
}

#[test]
fn bom_crlf_and_columns_refer_to_original_source() {
    let source = "\u{feff}method M {\r\n x = 1\r\n}\r\n";
    let result = inspect(source.as_bytes()).unwrap();
    assert_eq!(
        (
            result.tokens[0].span.byte_start,
            result.tokens[0].span.column
        ),
        (3, 1)
    );
    let x = result.tokens.iter().find(|t| t.raw == "x").unwrap();
    assert_eq!(x.span.byte_start, source.find('x').unwrap());
    assert_eq!((x.span.line, x.span.column), (2, 2));
    let newline = result.tokens.iter().find(|t| t.kind == "NEWLINE").unwrap();
    assert_eq!(newline.raw, "\r\n");
    assert_eq!(newline.value, "\n");
    assert_eq!(newline.span.byte_end - newline.span.byte_start, 2);
    let eof = result.tokens.last().unwrap();
    assert_eq!((eof.span.line, eof.span.column), (4, 1));
}

#[test]
fn numeric_spelling_never_passes_through_host_floating_point() {
    let source = method("9007199254740993.000e−400");
    let result = inspect(source.as_bytes()).unwrap();
    let number = result.tokens.iter().find(|t| t.kind == "NUMBER").unwrap();
    assert_eq!(number.raw, "9007199254740993.000e−400");
    assert_eq!(number.value, "9007199254740993.000e-400");
    assert!(
        result
            .to_json()
            .contains("\"value\":\"9007199254740993.000e-400\"")
    );
}

#[test]
fn unicode_domains_and_ascii_domain_aliases_are_recognized() {
    let source = "method Types {\n input n : ℕ₊\n input x : ℝ(n)\n target T : Real\n output y : Estimate(T) = mean(x)\n}\n";
    let result = inspect(source.as_bytes()).unwrap();
    let values: Vec<_> = result
        .tokens
        .iter()
        .filter(|t| t.kind == "DOMAIN")
        .map(|t| t.value.as_str())
        .collect();
    assert_eq!(values, ["PositiveInteger", "Real", "Real"]);
}

#[test]
fn permitted_string_escapes_are_decoded_and_raw_spelling_is_retained() {
    let source = method("\"a\\n\\t\\r\\\\\\\"b\"");
    let result = inspect(source.as_bytes()).unwrap();
    let string = result.tokens.iter().find(|t| t.kind == "STRING").unwrap();
    assert_eq!(string.value, "a\n\t\r\\\"b");
    assert_eq!(string.raw, "\"a\\n\\t\\r\\\\\\\"b\"");
    assert!(result.to_json().contains("a\\n\\t\\r\\\\\\\"b"));
}

#[test]
fn frozen_unicode_operator_and_superscript_aliases_are_structural() {
    for expression in [
        "(x ≤ y) ∧ ¬false",
        "x ∉ [1, 2]",
        "x ∪ y ∩ z",
        "x⁻⁰⁰",
        "∑(x)",
        "𝔼(x)",
        "ℙ(x)",
    ] {
        inspect(method(expression).as_bytes())
            .unwrap_or_else(|error| panic!("{expression}: {error}"));
    }
    let result = inspect(method("x⁻⁰⁰").as_bytes()).unwrap();
    assert_eq!(
        result
            .tokens
            .iter()
            .find(|t| t.kind == "SUP_POWER")
            .unwrap()
            .value,
        "0"
    );
}

#[test]
fn qualified_calls_and_multiline_arguments_parse_without_host_evaluation() {
    inspect(method("safe::function_name(\n x = [1, 2],\n y = value[:, 2]\n)").as_bytes()).unwrap();
    let source = method("system(\"touch /tmp/not-executed\")");
    let result = inspect(source.as_bytes()).unwrap();
    assert!(result.to_json().contains("\"name\":\"system\""));
    assert!(result.to_json().contains("\"scientific_typing\":false"));
}

#[test]
fn invalid_utf8_is_located_before_any_grammar_operation() {
    for suffix in [
        vec![0xc0, 0xaf],
        vec![0xed, 0xa0, 0x80],
        vec![0xf4, 0x90, 0x80, 0x80],
        vec![0xe2, 0x82],
    ] {
        let mut source = b"# prefix\r\n".to_vec();
        let start = source.len();
        source.extend(suffix);
        let error = inspect(&source).unwrap_err();
        assert_eq!(error.code, "INVALID_UTF8");
        assert_eq!(
            (
                error.span.byte_start,
                error.span.byte_end,
                error.span.line,
                error.span.column
            ),
            (start, start + 1, 2, 1)
        );
    }
}

#[test]
fn forbidden_characters_are_refused_even_inside_comments_or_strings() {
    refusal(b"# comment\0", "FORBIDDEN_CODEPOINT");
    refusal(
        "method T { value = \"\u{202e}\" }".as_bytes(),
        "FORBIDDEN_CODEPOINT",
    );
    refusal("# interior\u{feff}".as_bytes(), "FORBIDDEN_CODEPOINT");
}

#[test]
fn numeric_boundaries_do_not_accept_partial_tokens() {
    for expression in ["1e", "1e+", "1..2", "1.", "2foo"] {
        refusal(method(expression).as_bytes(), "NUMERIC_BOUNDARY");
    }
    refusal(method(".5").as_bytes(), "LEADING_DECIMAL_POINT");
}

#[test]
fn lexical_refusals_are_specific() {
    for expression in ["x <- 1", "x ** 2", "x && y", "x || y", "x %*% y"] {
        refusal(method(expression).as_bytes(), "UNSUPPORTED_OPERATOR");
    }
    refusal(method("\"\\q\"").as_bytes(), "INVALID_ESCAPE");
    refusal(b"method T { value = \"open", "UNTERMINATED_STRING");
    refusal(method("\"a\tb\"").as_bytes(), "RAW_STRING_WHITESPACE");
    refusal(method("x⁺").as_bytes(), "SUPERSCRIPT_SIGN");
    refusal(method("x²a").as_bytes(), "SUPERSCRIPT_BOUNDARY");
    refusal("method T { input n : ℕ₊x }".as_bytes(), "DOMAIN_BOUNDARY");
}

#[test]
fn direct_call_and_argument_rules_match_the_native_grammar() {
    refusal(method("f(x = 1, x = 2)").as_bytes(), "DUPLICATE_ARGUMENT");
    refusal(method("f(x = 1, 2)").as_bytes(), "ARGUMENT_ORDER");
    refusal(method("f(x)(y)").as_bytes(), "INDIRECT_CALL");
    refusal(method("obj.method_name(x)").as_bytes(), "INDIRECT_CALL");
    refusal(method("∑").as_bytes(), "MATH_CALL_REQUIRED");
}

#[test]
fn malformed_power_notation_requires_explicit_grouping() {
    refusal(method("x ²").as_bytes(), "DETACHED_SUPERSCRIPT");
    refusal(method("x^2²").as_bytes(), "MIXED_POWER");
    refusal(method("x²^2").as_bytes(), "MIXED_POWER");
    inspect(method("(x²)^2").as_bytes()).unwrap();
}

#[test]
fn study_component_and_procedure_constraints_are_checked_as_syntax() {
    refusal(b"study Empty {}", "STUDY_COMPONENTS");
    let original =
        std::str::from_utf8(include_bytes!("../../../examples/SampleMeanDemo.sl")).unwrap();
    let duplicate = original.replace("    evaluate {", "    method Average = SampleMean(n = context.n, X = observed.X, T = targets.location)\n\n    evaluate {");
    refusal(duplicate.as_bytes(), "DUPLICATE_PROCEDURE");
    let duplicate_design = original.replace("    generate {", "    design {}\n    generate {");
    refusal(duplicate_design.as_bytes(), "STUDY_COMPONENTS");
}

#[test]
fn malformed_module_is_not_confused_with_unknown_scientific_capability() {
    refusal(b"", "EMPTY_MODULE");
    refusal(b"# comment only", "EMPTY_MODULE");
    refusal(b"unknown M {}", "EXPECTED_DECLARATION");
    refusal(b"method M { output x = 1 }", "TYPE_REQUIRED");
    refusal(b"method M { value = [1, 2) }", "EXPECTED_TOKEN");
    // Name and type resolution belong to the later C02/C03 scope.
    inspect(b"method M { output x : UndefinedType = unknown_call(y) }").unwrap();
}

#[test]
fn explicit_resource_bounds_refuse_before_unbounded_work() {
    refusal(&vec![b' '; MAX_SOURCE_BYTES + 1], "SOURCE_LIMIT");
    refusal(&vec![b'.'; MAX_TOKENS], "TOKEN_LIMIT");
    let nested = format!(
        "{}1{}",
        "(".repeat(MAX_PARSE_DEPTH),
        ")".repeat(MAX_PARSE_DEPTH)
    );
    refusal(method(&nested).as_bytes(), "DEPTH_LIMIT");
}

#[test]
fn iterative_operator_and_postfix_chains_cannot_overflow_ast_recursion() {
    let sum = std::iter::repeat_n("1", 10_000)
        .collect::<Vec<_>>()
        .join(" + ");
    refusal(method(&sum).as_bytes(), "AST_DEPTH_LIMIT");
    let fields = format!("x{}", ".field".repeat(10_000));
    refusal(method(&fields).as_bytes(), "AST_DEPTH_LIMIT");
}
