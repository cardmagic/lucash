use crate::{
    cli::Dispatch,
    cli_tests::{run, run_with},
    resolve_tests::World,
    test_server::Server,
};

fn search(world: &World, server: &Server, words: &[&str]) -> crate::cli_tests::Run {
    let base = server.base().to_owned();
    run_with(
        world,
        world.project.path(),
        &[("LUCASH_PROXY", &base)],
        &[&["lv", "search"], words].concat(),
    )
}

#[test]
fn lv_search_prints_each_line_of_the_proxy() {
    let world = World::new();
    let server = Server::start();
    server.set(
        "/search?q=retry",
        200,
        "gh:acme/retry v1.4.0\ngh:other/retry-kit v0.2.0\n",
    );

    let result = search(&world, &server, &["retry"]);

    assert_eq!(result.errors, "");
    assert_eq!(result.dispatch, Dispatch::Exit(0));
    assert_eq!(
        result.output,
        "gh:acme/retry v1.4.0\ngh:other/retry-kit v0.2.0\n"
    );
    assert_eq!(server.requests(), ["/search?q=retry"]);
}

#[test]
fn lv_search_without_a_match_is_an_error() {
    let world = World::new();
    let server = Server::start();
    server.set("/search?q=nothing", 200, "");

    let result = search(&world, &server, &["nothing"]);

    assert_eq!(result.dispatch, Dispatch::Exit(1));
    assert_eq!(
        result.errors,
        "lv: no package of the module proxy matches \"nothing\"\n"
    );
}

#[test]
fn lv_search_of_a_proxy_without_search_is_an_error() {
    let world = World::new();
    let server = Server::start();

    let result = search(&world, &server, &["retry"]);

    assert_eq!(result.dispatch, Dispatch::Exit(1));
    assert_eq!(
        result.errors,
        format!("lv: the module proxy at {} has no search\n", server.base())
    );
}

#[test]
fn a_search_term_has_only_the_characters_of_a_package_path() {
    let world = World::new();
    let server = Server::start();

    for term in ["a b", "a;b", "", &"x".repeat(101)] {
        let result = search(&world, &server, &[term]);

        assert_eq!(result.dispatch, Dispatch::Exit(1), "{term}");
        assert_eq!(
            result.errors,
            "lv: a search term has 1 to 100 letters, digits, \".\", \"_\", \"-\", or \"/\"\n"
        );
    }
    assert_eq!(server.requests(), Vec::<String>::new());
}

#[test]
fn lv_search_needs_the_proxy_and_the_network() {
    let world = World::new();

    let direct = run(&world, &["lv", "search", "retry"]);
    let offline = run(&world, &["lv", "--offline", "search", "retry"]);

    assert_eq!(direct.dispatch, Dispatch::Exit(1));
    assert_eq!(
        direct.errors,
        "lv: lv search needs the module proxy, but LUCASH_PROXY is direct\n"
    );
    assert_eq!(offline.dispatch, Dispatch::Exit(1));
    assert_eq!(
        offline.errors,
        "lv: lv search needs the network, but lucash is offline\n"
    );
}

#[test]
fn lv_search_takes_one_term() {
    let world = World::new();

    let result = run(&world, &["lv", "search", "retry", "log"]);

    assert_eq!(result.dispatch, Dispatch::Exit(2));
    assert_eq!(result.errors, "lv: usage: lv search TERM\n");
}
