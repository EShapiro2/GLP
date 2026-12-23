//! Unfollow's `~asked_link(Alice,_,Dave)` (Mesh Links:6): the `_` stands for everyone she asked, so all her
//! asked_link atoms for Dave's feed go, and no others, and if she follows again she may ask the same persons again.
//! The acts are lines of Mesh Feeds' cascade record, which git ignores, copied here as it prints them.

use mesh_core::contract;
use mesh_core::platform::Platform;
use mesh_core::rng::PyRandom;
use mesh_core::schema::{Vocab, PAD};
use mesh_core::simulate::befriend_all;
use mesh_core::state::State;

const SCHEMAS: &str = "\
Feeds:1 ■ Post: item(Alice,Item,Alice) <- ~item(Alice,Item,Alice) guarded by Alice.
Mesh Following:1 ■ Follow: follows(Alice,Dave) <- knows(Alice,Bob), pointer(Bob,_,Dave), ~follows(Alice,Dave) guarded by Alice.
Mesh Following:2+Mesh Links:6 ■ Unfollow: ~follows(Alice,Dave), left(Alice,Dave), ~asked_link(Alice,_,Dave) <- follows(Alice,Dave) guarded by Alice.
Mesh Links:1 ■ Ask: asked_link(Alice,Bob,Dave), asking(Alice,Bob,Dave), link_request(Bob,Alice,Dave,0) <- follows(Alice,Dave), pointer(Alice,<5,Dave), knows(Alice,Bob), knows(Bob,Alice), pointer(Bob,_,Dave), ~asked_link(Alice,Bob,Dave), ~asking(Alice,_,Dave).
Mesh Links:2 ■ Grant: ~link_request(Bob,Alice,Dave,Hop), ~asking(Alice,Bob,Dave), pointer(Bob,Alice,Dave), pointer(Alice,Bob,Dave) <- pointer(Bob,<6,Dave), pointer(Alice,<6,Dave), knows(Alice,Bob), knows(Bob,Alice), ~pointer(Bob,Alice,Dave), ~pointer(Alice,Bob,Dave), link_request(Bob,Alice,Dave,Hop), asking(Alice,Bob,Dave).
Mesh Leaving:2 ■ Unlink: ~pointer(Alice,Bob,Dave), ~pointer(Bob,Alice,Dave) <- left(Alice,Dave), ~follows(Alice,Dave), pointer(Alice,<2,Dave), pointer(Alice,Bob,Dave), pointer(Bob,Alice,Dave).
";

/// The acts' roles, as the record's `.glp` begins each `sas(`.
const ROLES: &str = "\
sas(post, ['Alice'], 
sas(follow, ['Alice', 'Bob', 'Dave'], 
sas(unfollow, ['Alice', 'Dave'], 
sas(ask, ['Alice', 'Bob', 'Dave'], 
sas(grant, ['Bob', 'Alice', 'Dave'], 
sas(unlink, ['Alice', 'Bob', 'Dave'], 
";

const DAVE: u32 = 1;
const BOB: u32 = 2;
const ALICE: u32 = 3;
/// Another author, whose feed Alice follows too as far as her asked_link atoms say.
const ERIN: u32 = 4;

/// Dave and Bob are friends, Bob and Alice are friends; `n` persons in all.
fn platform(test: &str, n: usize) -> (Platform, usize) {
    let dir = std::env::temp_dir().join(format!("mesh_core-{}-{}", test, std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    std::fs::write(dir.join("full-schemas.txt"), SCHEMAS).unwrap();
    std::fs::write(dir.join("Mesh-Feeds.glp"), ROLES).unwrap();
    let (c, _) = contract::load(dir.to_str().unwrap(), 0);
    std::fs::remove_dir_all(&dir).unwrap();
    let asked = c.preds.iter().position(|p| p == "asked_link").unwrap();
    let voc = Vocab::new(&c.preds, &c.schemas);
    let mut pf = Platform::new(c.schemas, voc, State::new(n), PyRandom::seed(1), c.names, false, DAVE);
    befriend_all(&mut pf, &[(DAVE, BOB), (BOB, ALICE)]);
    pf.touch_all(&(1..=n as u32).collect::<Vec<_>>());
    (pf, asked)
}

fn follow(pf: &mut Platform) {
    let si = pf.voc.follow;
    assert!(pf.will(si, &[("Alice", ALICE), ("Bob", BOB), ("Dave", DAVE)], 0.0));
    pf.run(0.0);
}

fn unfollow(pf: &mut Platform) {
    let si = pf.voc.unfollow.unwrap();
    assert!(pf.will(si, &[("Alice", ALICE), ("Dave", DAVE)], 0.0));
    pf.run(0.0);
}

fn linked(pf: &Platform) -> bool {
    pf.has(ALICE, pf.voc.pointer, [BOB, DAVE, PAD]) && pf.has(BOB, pf.voc.pointer, [ALICE, DAVE, PAD])
}

#[test]
fn unfollowing_she_forgets_whom_she_asked_and_may_ask_again() {
    let (mut pf, asked) = platform("again", 4);
    follow(&mut pf);
    assert_eq!(pf.st.tuples(ALICE, asked), &[[BOB, DAVE, PAD]], "she asked Bob");
    assert!(linked(&pf), "Bob granted");
    unfollow(&mut pf);
    assert!(pf.st.tuples(ALICE, asked).is_empty(), "she forgets whom she asked");
    assert!(!linked(&pf), "Unlink ended her link");
    follow(&mut pf);
    assert_eq!(pf.st.tuples(ALICE, asked), &[[BOB, DAVE, PAD]], "she asked Bob again");
    assert!(linked(&pf), "Bob granted again");
}

/// Few persons asked, and more than a table holds without its hash index (state.rs, BIG).
#[test]
fn unfollowing_forgets_everyone_asked_for_that_feed_only() {
    for many in [3u32, 60] {
        let (mut pf, asked) = platform(&format!("many{}", many), 100);
        follow(&mut pf);
        for y in 10..10 + many {
            pf.st.add(ALICE, asked, [y, DAVE, PAD]);
            pf.st.add(ALICE, asked, [y, ERIN, PAD]);
        }
        pf.st.add(BOB, asked, [10, DAVE, PAD]);
        unfollow(&mut pf);
        let kept: Vec<_> = (10..10 + many).map(|y| [y, ERIN, PAD]).collect();
        assert_eq!(pf.st.tuples(ALICE, asked), &kept[..]);
        for y in 10..10 + many {
            assert!(!pf.st.has(ALICE, asked, &[y, DAVE, PAD]) && pf.st.has(ALICE, asked, &[y, ERIN, PAD]));
        }
        assert!(pf.st.has(BOB, asked, &[10, DAVE, PAD]), "Bob's own stay");
    }
}
