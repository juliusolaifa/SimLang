#!/usr/bin/env Rscript
# Source conformance only, from authenticated frozen lexer/parser and Unicode.
# SimLang source is never evaluated as R and no study is executed.

script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[[1L]])
source(file.path(dirname(normalizePath(script)), "reference_common.R"), local = TRUE)
options <- reference_options()
root <- options[["--repo-root"]]
opened <- reference_open(root, c("lexer", "parser"))
reference <- opened$functions
profile <- reference$sl_profile(file.path(root, "SimLang", "inst", "unicode"))
fixtures <- list()
add <- function(id, bytes, status = "Parsed", code = NULL, origin = "controlled source fixture") {
    if (id %in% vapply(fixtures, `[[`, character(1), "id")) stop("Duplicate fixture", call. = FALSE)
    if (is.character(bytes)) bytes <- charToRaw(enc2utf8(bytes))
    stopifnot(is.raw(bytes), length(bytes) <= 1048576L)
    fixtures[[length(fixtures) + 1L]] <<- list(id = id, bytes = bytes,
        expected_status = status, expected_code = code, origin = origin)
}
add_file <- function(id, relative) add(id, reference_read(file.path(root, relative)), origin = relative)
method <- function(expression) paste0("method Probe {\n    value = ", expression, "\n}\n")
bad_expression <- function(id, expression, code) add(id, method(expression), "Refused", code)

add_file("sample_mean", "native/examples/SampleMeanDemo.sl")
add_file("native_normal", "SimLang/inst/examples/m1/NormalLocationAndVariance.siml")
add_file("common_normal", "SimLang/inst/examples/rc2/normal.siml")
add_file("registered_callables", "SimLang/inst/examples/rc2s/callables.siml")
add_file("structured_normal", "SimLang/inst/examples/m2/BivariateNormalMoments.siml")
add_file("integrated_source", "SimLang/inst/examples/rc4/IntegratedStudy.siml")
sample_bytes <- fixtures[[1L]]$bytes
sample_text <- rawToChar(sample_bytes)
add("sample_mean_bom_crlf", c(as.raw(c(239, 187, 191)),
    charToRaw(gsub("\n", "\r\n", sample_text, fixed = TRUE))))
add("sample_mean_cr_only", charToRaw(gsub("\n", "\r", sample_text, fixed = TRUE)))
add("normalized_identifier", "method Cafe\u0301 {\n    cafe\u0301 = 1\n    output result : Real = café\n}\n")
add("unicode_hangul", "method 한글 {\n    가 = 1\n    output result : Real = 가\n}\n")
add("syntax_surface", paste0(
    "# Syntax controls do not claim scientific validity.\nmethod Surface {\n",
    "    input X : Real(2, 2)\n    target T : ℝ\n",
    "    signed = -2^2 + 3 * 4 / 5 @ 6\n",
    "    power = x^2^3\n    superscript = x⁻²\n",
    "    logical = not false and true or false\n",
    "    aliases = (−2 × 3 ÷ 4) ≤ 1 ∧ ¬false\n",
    "    comparisons = (a != b) or (a ≥ b) or (a < b) or (a == b)\n",
    "    membership = (a not in b) or (a ∉ b) or (a ∈ b)\n",
    "    sets = a ∪ b ∩ c\n    indexing = X[:, 1]\n",
    "    qualified = math::mean(X)\n    field = context.n\n",
    "    empty = []\n    infinity = [Inf, ∞]\n",
    "    number = 2.50E−3\n    output result : Estimate(T) = qualified\n}\n"))
add("mathematical_callables", paste0("method Calculus {\n",
    "    total = ∑([1, 2])\n    product_value = ∏([1, 2])\n",
    "    integral_value = ∫(f, 0, 1)\n    gradient_value = ∇(f, 1)\n",
    "    expectation_value = 𝔼(X)\n    probability_value = ℙ(true)\n}\n"))
add("string_escapes", method('"quote: \\" slash: \\\\ newline: \\n tab: \\t return: \\r"'))
add("logical_newlines", method("f(\n        [1,\n         2],\n        named = (3 +\n                 4)\n    )"))
add("report_axis", "report Example {\n    table(method)\n}\n")
add("template_declarations", paste0(
    "design Grid {\n    n : ℕ₊ = 4\n    where n > 0\n    public(n)\n}\n",
    "design Other = Grid\n",
    "generate Observations {\n    input n : ℕ₊\n    X | n ~ Normal(0, 1) : n\n    observe(X)\n}\n",
    "metric Error {\n    target T : Real\n    input estimate : Estimate(T)\n",
    "    contribution = error(estimate, reference(T))\n    value = expectation(contribution)\n}\n"))

add("empty_module", raw(), "Refused", "EMPTY_MODULE")
add("comment_only", "# empty\r\n\t", "Refused", "EMPTY_MODULE")
add("invalid_utf8", c(charToRaw("# prefix\n"), as.raw(255)), "Refused", "INVALID_UTF8")
add("truncated_utf8", as.raw(c(226, 130)), "Refused", "INVALID_UTF8")
add("overlong_utf8", as.raw(c(224, 128, 128)), "Refused", "INVALID_UTF8")
add("surrogate_utf8", as.raw(c(237, 160, 128)), "Refused", "INVALID_UTF8")
add("embedded_nul", c(charToRaw("method Probe {\n"), as.raw(0), charToRaw("}\n")),
    "Refused", "FORBIDDEN_CODEPOINT")
add("embedded_bom", "method Probe {\n\ufeff}\n", "Refused", "FORBIDDEN_CODEPOINT")
add("bidi_control", "# \u202e\nmethod Probe {}\n", "Refused", "FORBIDDEN_CODEPOINT")
bad_expression("unsupported_assignment", "x <- 1", "UNSUPPORTED_OPERATOR")
bad_expression("unsupported_power", "x ** 2", "UNSUPPORTED_OPERATOR")
bad_expression("leading_decimal", ".5", "LEADING_DECIMAL_POINT")
bad_expression("numeric_boundary", "1foo", "NUMERIC_BOUNDARY")
bad_expression("domain_boundary", "ℝ₊name", "DOMAIN_BOUNDARY")
bad_expression("invalid_escape", '"bad\\q"', "INVALID_ESCAPE")
bad_expression("raw_string_tab", '"raw\ttab"', "RAW_STRING_WHITESPACE")
add("unterminated_string", 'method Probe {\n    value = "unfinished', "Refused", "UNTERMINATED_STRING")
bad_expression("superscript_sign", "⁺", "SUPERSCRIPT_SIGN")
bad_expression("superscript_boundary", "²foo", "SUPERSCRIPT_BOUNDARY")
bad_expression("unsupported_semicolon", "1;", "UNSUPPORTED_CODEPOINT")
bad_expression("duplicate_argument", "f(a = 1, a = 2)", "DUPLICATE_ARGUMENT")
bad_expression("argument_order", "f(a = 1, 2)", "ARGUMENT_ORDER")
bad_expression("indirect_call", "(f + g)(1)", "INDIRECT_CALL")
bad_expression("detached_superscript", "x ²", "DETACHED_SUPERSCRIPT")
bad_expression("mixed_power", "x²^3", "MIXED_POWER")
bad_expression("mixed_power_rhs", "x^2³", "MIXED_POWER")
bad_expression("math_call_required", "∑", "MATH_CALL_REQUIRED")
bad_expression("missing_expression", "}", "EXPECTED_EXPRESSION")
add("output_type_required", "method Probe {\n    output estimate = 1\n}\n", "Refused", "TYPE_REQUIRED")
add("missing_closing_brace", "method Probe {\n    value = 1\n", "Refused", "EXPECTED_TOKEN")
add("missing_statement_newline", "method Probe { value = 1 other = 2 }\n", "Refused", "EXPECTED_TOKEN")
add("missing_components", 'study Missing {\n    aims { "missing roles" }\n}\n', "Refused", "STUDY_COMPONENTS")
add("missing_method", paste0('study Missing {\n    aims { "missing method" }\n',
    "    design {}\n    generate {}\n    targets {}\n    evaluate {}\n    replication {}\n}\n"),
    "Refused", "STUDY_METHOD_REQUIRED")
add("duplicate_procedure", paste0('study Duplicate {\n    aims { "duplicate method" }\n',
    "    design {}\n    generate {}\n    targets {}\n    evaluate {}\n    replication {}\n",
    "    method Same {}\n    method Same {}\n}\n"), "Refused", "DUPLICATE_PROCEDURE")
bad_expression("depth_limit", paste0(paste(rep("(", 150L), collapse = ""), "1",
    paste(rep(")", 150L), collapse = "")), "DEPTH_LIMIT")
add("not_a_declaration", "function NotDSL {}\n", "Refused", "EXPECTED_DECLARATION")

diagnostic <- function(error, stage) {
    result <- list(status = "Refused", stage = stage)
    for (field in c("code", "byte_start", "byte_end", "line", "column")) {
        if (is.null(error[[field]])) stop("Unstructured frozen R diagnostic", call. = FALSE)
        result[[field]] <- error[[field]]
    }
    if (stage == "parse") {
        result$actual_kind <- error$actual_kind
        result$actual_value <- error$actual_value
    }
    result
}
inspect <- function(bytes) {
    tokens <- tryCatch(reference$sl_lex(bytes, profile), error = identity)
    if (inherits(tokens, "error")) {
        if (!inherits(tokens, "simlang_lex_error")) stop(tokens)
        return(diagnostic(tokens, "lex"))
    }
    ast <- tryCatch(reference$sl_parse_tokens(tokens, "module", 100L), error = identity)
    if (inherits(ast, "error")) {
        if (!inherits(ast, "simlang_parse_error")) stop(ast)
        return(diagnostic(ast, "parse"))
    }
    rows <- lapply(seq_len(nrow(tokens)), function(index) as.list(tokens[index, , drop = FALSE]))
    list(status = "Parsed", tokens = rows, ast = ast)
}

cases <- lapply(fixtures, function(fixture) {
    result <- inspect(fixture$bytes)
    if (!identical(result$status, fixture$expected_status) ||
        (!is.null(fixture$expected_code) && !identical(result$code, fixture$expected_code)))
        stop("Fixture control failed: ", fixture$id, " expected ", fixture$expected_status,
             "/", fixture$expected_code, " observed ", result$status, "/", result$code, call. = FALSE)
    list(id = fixture$id, origin = fixture$origin, byte_length = length(fixture$bytes),
         source_hex = reference_hex(fixture$bytes), result = result)
})
parsed <- sum(vapply(cases, function(case) case$result$status == "Parsed", logical(1)))
result <- list(schema = "SimLang-P6-M1-FrozenFrontendReference-v1",
               reference = opened$metadata, unicode_profile = profile$ucd,
               parsed_cases = parsed, refused_cases = length(cases) - parsed,
               scientific_simulations = 0L, fit_attempts = 0L, cases = cases)
reference_write(result, options[["--output"]])
cat(sprintf("PASS frozen R frontend export: %d parsed, %d controlled refusals, zero scientific runs\n",
            parsed, length(cases) - parsed))
