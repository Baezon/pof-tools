//! Tests that the shield collision tree survives being written out and read back in.

use pof::*;
use std::io::Cursor;

/// A model at `version` whose only contents are a tetrahedral shield and its collision tree.
fn shielded_model(version: Version) -> Model {
    let vec = |x, y, z| Vec3d { x, y, z };
    let verts = vec![vec(0., 0., 10.), vec(10., 0., -10.), vec(-10., 0., -10.), vec(0., 10., 0.)];
    let polygons: Vec<_> = [(0, 1, 2), (0, 3, 1), (1, 3, 2), (2, 3, 0)]
        .iter()
        .map(|&(a, b, c)| ShieldPolygon {
            normal: vec(0., 1., 0.),
            verts: (VertexId(a), VertexId(b), VertexId(c)),
            neighbors: (PolygonId(0), PolygonId(1), PolygonId(2)),
        })
        .collect();
    let collision_tree = Some(ShieldData::recalculate_tree(&verts, &polygons));

    let mut model = Model::default();
    model.version = version;
    model.shield_data = Some(ShieldData { verts, polygons, collision_tree });
    model
}

fn written(model: &Model) -> Vec<u8> {
    let mut buf = vec![];
    model.write(&mut buf).unwrap();
    buf
}

fn has_chunk(pof: &[u8], id: &[u8; 4]) -> bool {
    pof.windows(4).any(|window| window == id)
}

fn assert_tree_round_trips(version: Version) {
    let model = shielded_model(version);
    let reread = Parser::new(Cursor::new(written(&model))).unwrap().parse("test.pof".into()).unwrap();

    let tree = |model: &Model| format!("{:?}", model.shield_data.as_ref().unwrap().collision_tree);
    assert!(reread.shield_data.as_ref().unwrap().collision_tree.is_some(), "tree lost at version {}", version);
    assert_eq!(tree(&reread), tree(&model), "tree changed at version {}", version);
}

#[test]
fn the_tree_round_trips_in_every_version_that_has_one() {
    for version in [Version::V21_17, Version::V21_18, Version::V22_00, Version::V22_01, Version::V23_00, Version::V23_01] {
        assert_tree_round_trips(version);
    }
}

#[test]
fn versions_before_22_00_use_the_old_chunk() {
    // FSO ignores SLDC from 22.00 onwards, and SLC2 before it
    for (version, expected, other) in [(Version::V21_17, b"SLDC", b"SLC2"), (Version::V22_00, b"SLC2", b"SLDC")] {
        let pof = written(&shielded_model(version));
        assert!(has_chunk(&pof, expected), "missing at version {}", version);
        assert!(!has_chunk(&pof, other), "wrong chunk at version {}", version);
    }
}
