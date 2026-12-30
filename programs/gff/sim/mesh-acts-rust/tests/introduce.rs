//! Follow needs that Alice knows Dave (Mesh Following:1 since 2026-12-28), so the friend she follows through first
//! introduces Dave to her, if he knows Dave himself.  A version of Follow without that condition has no introduction.

use mesh_core::contract;
use mesh_core::platform::Platform;
use mesh_core::rng::PyRandom;
use mesh_core::schema::{Vocab, PAD};
use mesh_core::simulate::befriend_all;
use mesh_core::state::State;

const POST: &str = "Feeds:1 ■ Post: item(Alice,Item,Alice) <- ~item(Alice,Item,Alice) guarded by Alice.\n";
const FOLLOW: &str = "Mesh Following:1 ■ Follow: follows(Alice,Dave) <- knows(Alice,Dave), knows(Alice,Bob), pointer(Bob,_,Dave), ~follows(Alice,Dave) guarded by Alice.\n";
const ROLES: &str = "sas(post, ['Alice'], \nsas(follow, ['Alice', 'Bob', 'Dave'], \n";

const DAVE: u32 = 1;
const BOB: u32 = 2;
const ALICE: u32 = 3;
const CAROL: u32 = 4;

/// Dave, Bob, Alice and Carol, each a friend of the next.
fn platform(test: &str, follow: &str) -> Platform {
    let dir = std::env::temp_dir().join(format!("mesh_core-introduce-{}-{}", test, std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    std::fs::write(dir.join("full-schemas.txt"), format!("{}{}", POST, follow)).unwrap();
    std::fs::write(dir.join("Mesh-Feeds.glp"), ROLES).unwrap();
    let (c, _) = contract::load(dir.to_str().unwrap(), 0);
    std::fs::remove_dir_all(&dir).unwrap();
    let voc = Vocab::new(&c.preds, &c.schemas);
    let mut pf = Platform::new(c.schemas, voc, State::new(4), PyRandom::seed(1), c.names, false, DAVE);
    befriend_all(&mut pf, &[(DAVE, BOB), (BOB, ALICE), (ALICE, CAROL)]);
    pf.touch_all(&[1, 2, 3, 4]);
    pf
}

fn knows_dave(pf: &Platform, x: u32) -> bool {
    pf.has(x, pf.voc.knows, [DAVE, PAD, PAD])
}

#[test]
fn a_friend_who_knows_the_author_introduces_him() {
    let mut pf = platform("knows", FOLLOW);
    assert!(!knows_dave(&pf, ALICE));
    assert!(!pf.will_follow(CAROL, ALICE, 0.0), "Alice does not know Dave, so she cannot introduce him");
    assert!(!knows_dave(&pf, CAROL));
    assert!(pf.will_follow(ALICE, BOB, 0.0), "Bob, Dave's friend, introduces him");
    assert!(knows_dave(&pf, ALICE) && pf.follows(ALICE));
}

#[test]
fn a_friend_whose_phone_is_off_introduces_no_one() {
    let mut pf = platform("off", FOLLOW);
    pf.set_off(BOB);
    assert!(!pf.will_follow(ALICE, BOB, 0.0));
    assert!(!knows_dave(&pf, ALICE));
}

#[test]
fn an_earlier_follow_has_no_introduction() {
    let mut pf = platform("earlier", &FOLLOW.replace("knows(Alice,Dave), ", ""));
    assert!(pf.will_follow(ALICE, BOB, 0.0));
    assert!(!knows_dave(&pf, ALICE));
}
