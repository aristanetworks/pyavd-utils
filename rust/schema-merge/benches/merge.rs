// Copyright (c) 2026 Arista Networks, Inc.
// Use of this source code is governed by the Apache License 2.0
// that can be found in the LICENSE file.

//! Compare the JSON and YAML backends on large schema primary-key lists.

#![allow(
    missing_docs,
    reason = "criterion_group generates an undocumented benchmark entrypoint"
)]

use std::hint::black_box;

use avdschema::SchemaName;
use avdschema::Store;
use criterion::BatchSize;
use criterion::BenchmarkId;
use criterion::Criterion;
use criterion::criterion_group;
use criterion::criterion_main;
use schema_merge::ListMerge;
use schema_merge::MergeBackend;
use schema_merge::MergeOptions;
use schema_merge::MergedValue;
use schema_merge::NoSchema;
use schema_merge::StoreSchema;
use schema_merge::merge;
use schema_merge::merge_borrowed;
use serde_json::json;
use yaml_parser::parse_with_source;

#[allow(
    clippy::expect_used,
    reason = "Benchmark setup and merge inputs are known valid fixtures"
)]
fn primary_key_lists(criterion: &mut Criterion) {
    let store = Store::from_json(
        &json!({"eos_config": {"type": "dict"}, "avd_design": {"type": "dict", "keys": {
            "items": {"type": "list", "primary_key": "name", "items": {"type": "dict"}}
        }}})
        .to_string(),
    )
    .expect("valid schema");
    let schema = StoreSchema::new(&store, SchemaName::AvdDesign).expect("schema exists");
    let mut group = criterion.benchmark_group("primary_key_lists");
    for count in [1_000, 10_000] {
        let base = json!({"items": (0..count).map(|index| json!({
            "name": format!("Ethernet{index}"), "mtu": 1500,
        })).collect::<Vec<_>>()});
        let next = json!({"items": (0..count).map(|index| json!({
            "name": format!("Ethernet{index}"), "description": "uplink",
        })).collect::<Vec<_>>()});
        let (mut yaml_base, base_errors) =
            parse_with_source(&base.to_string(), Some("base".into()));
        let (mut yaml_next, next_errors) =
            parse_with_source(&next.to_string(), Some("next".into()));
        assert!(base_errors.is_empty() && next_errors.is_empty());
        let yaml_base = yaml_base.remove(0);
        let yaml_next = yaml_next.remove(0);
        group.bench_with_input(
            BenchmarkId::new("borrowed_json", count),
            &count,
            |bencher, _count| {
                bencher.iter_batched(
                    || (),
                    |()| {
                        black_box(
                            merge_borrowed(&base, [&next], &schema, MergeOptions::default())
                                .expect("valid merge"),
                        )
                    },
                    BatchSize::SmallInput,
                );
            },
        );
        group.bench_with_input(
            BenchmarkId::new("borrowed_yaml", count),
            &count,
            |bencher, _count| {
                bencher.iter_batched(
                    || (),
                    |()| {
                        black_box(
                            merge_borrowed(
                                &yaml_base,
                                [&yaml_next],
                                &schema,
                                MergeOptions::default(),
                            )
                            .expect("valid merge"),
                        )
                    },
                    BatchSize::SmallInput,
                );
            },
        );
        group.bench_with_input(
            BenchmarkId::new("json", count),
            &count,
            |bencher, _count| {
                bencher.iter_batched(
                    || (base.clone(), next.clone()),
                    |(owned_base, owned_next)| {
                        black_box(
                            merge(owned_base, [owned_next], &schema, MergeOptions::default())
                                .expect("valid merge"),
                        )
                    },
                    BatchSize::SmallInput,
                );
            },
        );
        group.bench_with_input(
            BenchmarkId::new("yaml", count),
            &count,
            |bencher, _count| {
                bencher.iter_batched(
                    || (yaml_base.clone(), yaml_next.clone()),
                    |(owned_base, owned_next)| {
                        black_box(
                            merge(owned_base, [owned_next], &schema, MergeOptions::default())
                                .expect("valid merge"),
                        )
                    },
                    BatchSize::SmallInput,
                );
            },
        );
    }
    group.finish();
}

#[allow(
    clippy::expect_used,
    reason = "Benchmark setup uses known valid fixtures"
)]
fn replace_lists(criterion: &mut Criterion) {
    let base = json!(
        (0..10_000)
            .map(|index| json!({"name": format!("Ethernet{index}"), "mtu": 1500}))
            .collect::<Vec<_>>()
    );
    let next = base.clone();
    let (mut yaml_base, base_errors) = parse_with_source(&base.to_string(), Some("base".into()));
    let (mut yaml_next, next_errors) = parse_with_source(&next.to_string(), Some("next".into()));
    assert!(base_errors.is_empty() && next_errors.is_empty());
    let yaml_base = yaml_base.remove(0);
    let yaml_next = yaml_next.remove(0);
    let options = MergeOptions {
        list_merge: ListMerge::Replace,
        ..MergeOptions::default()
    };
    let mut group = criterion.benchmark_group("replace_10000");
    group.bench_function("json", |bencher| {
        bencher.iter_batched(
            || (base.clone(), next.clone()),
            |(owned_base, owned_next)| {
                black_box(merge(owned_base, [owned_next], &NoSchema, options).expect("valid merge"))
            },
            BatchSize::SmallInput,
        );
    });
    group.bench_function("yaml", |bencher| {
        bencher.iter_batched(
            || (yaml_base.clone(), yaml_next.clone()),
            |(owned_base, owned_next)| {
                black_box(merge(owned_base, [owned_next], &NoSchema, options).expect("valid merge"))
            },
            BatchSize::SmallInput,
        );
    });
    group.bench_function("borrowed_json", |bencher| {
        bencher.iter_batched(
            || (),
            |()| {
                black_box(merge_borrowed(&base, [&next], &NoSchema, options).expect("valid merge"))
            },
            BatchSize::SmallInput,
        );
    });
    group.bench_function("borrowed_yaml", |bencher| {
        bencher.iter_batched(
            || (),
            |()| {
                black_box(
                    merge_borrowed(&yaml_base, [&yaml_next], &NoSchema, options)
                        .expect("valid merge"),
                )
            },
            BatchSize::SmallInput,
        );
    });
    group.finish();
}

#[allow(
    clippy::expect_used,
    reason = "Benchmark inputs are known valid fixtures"
)]
fn keep_case<V: MergeBackend>(
    criterion: &mut Criterion,
    label: &str,
    base: &V,
    unmatched: &V,
    matched: &V,
    schema: &StoreSchema<'_>,
) {
    let options = MergeOptions {
        list_merge: ListMerge::KeepMerge,
        ..MergeOptions::default()
    };
    let shared =
        merge_borrowed(base, [matched], schema, MergeOptions::default()).expect("valid merge");
    criterion.bench_function(
        &format!("keep_merge/no_match/borrowed_{label}"),
        |bencher| {
            bencher.iter(|| {
                black_box(merge_borrowed(base, [unmatched], schema, options).expect("valid merge"))
            });
        },
    );
    criterion.bench_function(&format!("keep_merge/no_match/shared_{label}"), |bencher| {
        bencher.iter(|| {
            black_box(
                merge(
                    shared.clone(),
                    [MergedValue::new(unmatched)],
                    schema,
                    options,
                )
                .expect("valid merge"),
            )
        });
    });
    criterion.bench_function(&format!("keep_merge/matched/borrowed_{label}"), |bencher| {
        bencher.iter(|| {
            black_box(merge_borrowed(base, [matched], schema, options).expect("valid merge"))
        });
    });
}

#[allow(
    clippy::expect_used,
    reason = "Benchmark setup uses generated fixtures"
)]
fn keep_merge(criterion: &mut Criterion) {
    let store = Store::from_json(
        &json!({"eos_config": {"type": "dict", "keys": {
            "items": {"type": "list", "primary_key": "name", "items": {"type": "dict"}}
        }}})
        .to_string(),
    )
    .expect("valid schema");
    let schema = StoreSchema::new(&store, SchemaName::EosConfig).expect("schema exists");
    let base = json!({"items": (0..10_000).map(|index| json!({"name": format!("Ethernet{index}"), "mtu": 1500})).collect::<Vec<_>>()});
    let unmatched = json!({"items": [{"name": "absent", "description": "ignored"}]});
    let matched = json!({"items": [{"name": "Ethernet0", "description": "uplink"}]});
    keep_case(criterion, "json", &base, &unmatched, &matched, &schema);
    let yaml_base = parse_with_source(&base.to_string(), Some("base".into()))
        .0
        .remove(0);
    let yaml_unmatched = parse_with_source(&unmatched.to_string(), Some("unmatched".into()))
        .0
        .remove(0);
    let yaml_matched = parse_with_source(&matched.to_string(), Some("matched".into()))
        .0
        .remove(0);
    keep_case(
        criterion,
        "yaml",
        &yaml_base,
        &yaml_unmatched,
        &yaml_matched,
        &schema,
    );
}

#[allow(
    clippy::expect_used,
    reason = "Benchmark setup uses generated fixtures"
)]
fn contribution_history(criterion: &mut Criterion) {
    for count in [2, 3, 10, 100, 1_000, 10_000] {
        let fragments: Vec<_> = (0..count)
            .map(|index| {
                parse_with_source("value: true", Some(format!("fragment-{index}").into()))
                    .0
                    .remove(0)
            })
            .collect();
        criterion.bench_function(&format!("contribution_history/{count}"), |bencher| {
            bencher.iter(|| {
                black_box(
                    merge_borrowed(
                        fragments.first().expect("nonempty fragments"),
                        fragments.iter().skip(1),
                        &NoSchema,
                        MergeOptions::default(),
                    )
                    .expect("valid merge"),
                )
            });
        });
    }
}

criterion_group!(
    benches,
    primary_key_lists,
    replace_lists,
    keep_merge,
    contribution_history
);
criterion_main!(benches);
