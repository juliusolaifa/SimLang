use simlang_engine::checked::{
    Carrier, GrantKind, InformationGrant, PlanInput, PlanNode, PlanPort, PlanningGraph, PortType,
    ScientificKind, check_and_plan, verify_graph,
};

fn ordinary() -> PortType {
    PortType {
        kind: ScientificKind::Ordinary,
        carrier: Carrier::Real,
        domain: "Real".into(),
        target: None,
        shape: vec![4],
    }
}

fn graph() -> PlanningGraph {
    let ty = ordinary();
    PlanningGraph {
        nodes: vec![
            PlanNode {
                id: "sample".into(),
                operation: "observe".into(),
                revision: "r1".into(),
                inputs: vec![],
                outputs: vec![PlanPort {
                    name: "X".into(),
                    ty: ty.clone(),
                }],
            },
            PlanNode {
                id: "method".into(),
                operation: "mean".into(),
                revision: "r1".into(),
                inputs: vec![PlanInput {
                    name: "X".into(),
                    producer: "sample".into(),
                    port: "X".into(),
                    ty,
                    grant: "observe-X".into(),
                    required_grant: GrantKind::Observed,
                }],
                outputs: vec![PlanPort {
                    name: "result".into(),
                    ty: PortType {
                        shape: vec![],
                        ..ordinary()
                    },
                }],
            },
        ],
        grants: vec![InformationGrant {
            id: "observe-X".into(),
            producer: "sample".into(),
            port: "X".into(),
            consumer: "method".into(),
            kind: GrantKind::Observed,
        }],
    }
}

fn refuses(graph: &PlanningGraph, code: &str) {
    let error = verify_graph(graph).unwrap_err();
    assert_eq!(error.code, code);
    assert_eq!(error.stage, "plan");
}

#[test]
fn acyclic_graph_has_closed_typed_edges_and_stable_producer_order() {
    let verified = verify_graph(&graph()).unwrap();
    assert_eq!(verified.node_count(), 2);
    assert_eq!(verified.edge_count(), 1);
    assert_eq!(verified.topological_order(), &["sample", "method"]);
    let mut reverse = graph();
    reverse.nodes.reverse();
    assert_eq!(
        verify_graph(&reverse).unwrap().topological_order(),
        &["sample", "method"]
    );
}

#[test]
fn one_observed_producer_can_feed_two_methods_without_duplicate_draw_nodes() {
    let mut shared = graph();
    let mut second = shared.nodes[1].clone();
    second.id = "second-method".into();
    second.inputs[0].grant = "observe-X-again".into();
    shared.nodes.push(second);
    let mut grant = shared.grants[0].clone();
    grant.id = "observe-X-again".into();
    grant.consumer = "second-method".into();
    shared.grants.push(grant);
    let verified = verify_graph(&shared).unwrap();
    assert_eq!((verified.node_count(), verified.edge_count()), (3, 2));
}

#[test]
fn nominal_target_shape_domain_and_role_mismatches_are_not_coerced() {
    let mut wrong_shape = graph();
    wrong_shape.nodes[1].inputs[0].ty.shape = vec![5];
    refuses(&wrong_shape, "PLAN_INPUT_TYPE");
    let mut wrong_domain = graph();
    wrong_domain.nodes[1].inputs[0].ty.domain = "PositiveReal".into();
    refuses(&wrong_domain, "PLAN_INPUT_TYPE");
    let mut wrong_target = graph();
    wrong_target.nodes[0].outputs[0].ty.kind = ScientificKind::Estimate;
    wrong_target.nodes[0].outputs[0].ty.target = Some("study/location/scenario1".into());
    wrong_target.nodes[1].inputs[0].ty = wrong_target.nodes[0].outputs[0].ty.clone();
    wrong_target.nodes[1].inputs[0].ty.target = Some("study/variance/scenario1".into());
    refuses(&wrong_target, "PLAN_INPUT_TYPE");
    let mut wrong_role = wrong_target;
    wrong_role.nodes[1].inputs[0].ty.target = Some("study/location/scenario1".into());
    wrong_role.nodes[1].inputs[0].ty.kind = ScientificKind::StandardError;
    refuses(&wrong_role, "PLAN_INPUT_TYPE");
}

#[test]
fn malformed_mathematical_types_refuse_before_edge_verification() {
    let cases: Vec<(PortType, &str)> = vec![
        (
            PortType {
                domain: "PositiveInteger".into(),
                ..ordinary()
            },
            "PLAN_TYPE_DOMAIN",
        ),
        (
            PortType {
                target: Some(String::new()),
                ..ordinary()
            },
            "PLAN_TARGET",
        ),
        (
            PortType {
                kind: ScientificKind::Estimate,
                ..ordinary()
            },
            "PLAN_TARGET",
        ),
        (
            PortType {
                kind: ScientificKind::ConfidenceSet,
                target: Some("T".into()),
                ..ordinary()
            },
            "PLAN_TYPE_ROLE",
        ),
        (
            PortType {
                shape: vec![0],
                ..ordinary()
            },
            "PLAN_TYPE_SHAPE",
        ),
        (
            PortType {
                shape: vec![4097],
                ..ordinary()
            },
            "PLAN_TYPE_SHAPE",
        ),
    ];
    for (ty, code) in cases {
        let mut candidate = graph();
        candidate.nodes[0].outputs[0].ty = ty;
        refuses(&candidate, code);
    }
}

#[test]
fn grants_bind_the_exact_producer_port_consumer_and_information_kind() {
    let mut missing = graph();
    missing.grants.clear();
    refuses(&missing, "PLAN_MISSING_GRANT");
    let mut wrong_kind = graph();
    wrong_kind.grants[0].kind = GrantKind::Public;
    refuses(&wrong_kind, "PLAN_GRANT_BINDING");
    let mut wrong_consumer = graph();
    wrong_consumer.grants[0].consumer = "sample".into();
    refuses(&wrong_consumer, "PLAN_GRANT_BINDING");
    let mut dangling = graph();
    dangling.grants[0].producer = "foreign-producer".into();
    refuses(&dangling, "PLAN_DANGLING_GRANT");
    let mut unused = graph();
    let mut grant = unused.grants[0].clone();
    grant.id = "unused".into();
    unused.grants.push(grant);
    refuses(&unused, "PLAN_UNUSED_GRANT");
}

#[test]
fn identity_aliases_and_missing_dependencies_refuse() {
    let mut duplicate_node = graph();
    duplicate_node.nodes.push(duplicate_node.nodes[0].clone());
    refuses(&duplicate_node, "PLAN_DUPLICATE_NODE");
    let mut duplicate_port = graph();
    let extra_port = duplicate_port.nodes[0].outputs[0].clone();
    duplicate_port.nodes[0].outputs.push(extra_port);
    refuses(&duplicate_port, "PLAN_DUPLICATE_PORT");
    let mut duplicate_input = graph();
    let extra_input = duplicate_input.nodes[1].inputs[0].clone();
    duplicate_input.nodes[1].inputs.push(extra_input);
    refuses(&duplicate_input, "PLAN_INPUT");
    let mut duplicate_grant = graph();
    duplicate_grant
        .grants
        .push(duplicate_grant.grants[0].clone());
    refuses(&duplicate_grant, "PLAN_DUPLICATE_GRANT");
    let mut dangling_input = graph();
    dangling_input.nodes[1].inputs[0].port = "missing".into();
    refuses(&dangling_input, "PLAN_DANGLING_INPUT");
}

#[test]
fn cyclic_prerequisites_never_produce_verified_graphs() {
    let mut cycle = graph();
    cycle.nodes[0].inputs.push(PlanInput {
        name: "feedback".into(),
        producer: "method".into(),
        port: "result".into(),
        ty: PortType {
            shape: vec![],
            ..ordinary()
        },
        grant: "feedback".into(),
        required_grant: GrantKind::Internal,
    });
    cycle.grants.push(InformationGrant {
        id: "feedback".into(),
        producer: "method".into(),
        port: "result".into(),
        consumer: "sample".into(),
        kind: GrantKind::Internal,
    });
    refuses(&cycle, "PLAN_CYCLE");
}

const DEMO: &str = include_str!("../../../examples/SampleMeanDemo.sl");

#[test]
fn checked_documents_keep_inspection_separate_from_execution_authority() {
    let document = check_and_plan(DEMO.as_bytes(), "SampleMeanDemo.sl", None).unwrap();
    assert_eq!(document.plan().unit_count(), 4);
    assert!(document.plan().node_count() > 0);
    for json in [document.check_json(), document.to_json()] {
        for key in ["scientific_typing", "plan_verified"] {
            assert!(json.contains(&format!("\"{key}\":true")), "{key}");
        }
        for key in [
            "plan_ready",
            "runtime_ready",
            "dispatch_authorized",
            "scientific_execution",
            "scientific_admission",
            "scientific_work_started",
            "store_accessed",
        ] {
            assert!(json.contains(&format!("\"{key}\":false")), "{key}");
        }
        assert!(json.contains("\"randomization_words_consumed\":0"));
        assert!(json.contains("\"primitive_word_obligations\":\"32\""));
        assert!(!json.contains("primitive_words_reserved"));
    }
}

#[test]
fn raw_source_scientific_plan_requests_and_locator_have_separate_identity_roles() {
    let base = check_and_plan(DEMO.as_bytes(), "first/path.sl", None).unwrap();
    let relocated = check_and_plan(DEMO.as_bytes(), "second/path.sl", None).unwrap();
    assert_eq!(base.source_identity(), relocated.source_identity());
    assert_eq!(
        base.plan().scientific_identity(),
        relocated.plan().scientific_identity()
    );
    assert_eq!(base.binding_identity(), relocated.binding_identity());
    let comment = check_and_plan(
        format!("# source custody change\n{DEMO}").as_bytes(),
        "first/path.sl",
        None,
    )
    .unwrap();
    assert_ne!(base.source_identity(), comment.source_identity());
    assert_eq!(
        base.plan().scientific_identity(),
        comment.plan().scientific_identity()
    );
    assert_eq!(
        base.execution_request_identity(),
        comment.execution_request_identity()
    );
    assert_eq!(
        base.report_request_identity(),
        comment.report_request_identity()
    );
    assert_ne!(base.binding_identity(), comment.binding_identity());
    let store = check_and_plan(
        DEMO.replace("results/sample-mean-demo", "results/another-store")
            .as_bytes(),
        "first/path.sl",
        None,
    )
    .unwrap();
    assert_eq!(
        base.plan().scientific_identity(),
        store.plan().scientific_identity()
    );
    assert_ne!(
        base.execution_request_identity(),
        store.execution_request_identity()
    );
    assert_ne!(
        base.report_request_identity(),
        store.report_request_identity()
    );
    assert_ne!(base.binding_identity(), store.binding_identity());
}

#[test]
fn independent_request_identities_preserve_report_and_execute_isolation() {
    let base = check_and_plan(DEMO.as_bytes(), "demo.sl", None).unwrap();
    let changed_report = check_and_plan(
        DEMO.replace(
            "snapshot = \"sample-mean-demo\"",
            "snapshot = \"another-snapshot\"",
        )
        .as_bytes(),
        "demo.sl",
        None,
    )
    .unwrap();
    assert_eq!(
        base.plan().scientific_identity(),
        changed_report.plan().scientific_identity()
    );
    assert_eq!(
        base.execution_request_identity(),
        changed_report.execution_request_identity()
    );
    assert_ne!(
        base.report_request_identity(),
        changed_report.report_request_identity()
    );
    let execute = "execute SampleMeanDemo {\n    backend = serial\n    store = \"results/sample-mean-demo\"\n}\n";
    assert!(DEMO.contains(execute));
    let report_only =
        check_and_plan(DEMO.replace(execute, "").as_bytes(), "demo.sl", None).unwrap();
    assert_eq!(
        base.plan().scientific_identity(),
        report_only.plan().scientific_identity()
    );
    assert_ne!(
        base.execution_request_identity(),
        report_only.execution_request_identity()
    );
    assert_eq!(
        base.report_request_identity(),
        report_only.report_request_identity()
    );
    assert!(report_only.to_json().contains("\"request\":null"));
}
