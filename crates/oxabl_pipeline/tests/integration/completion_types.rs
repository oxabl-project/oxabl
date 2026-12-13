//! Type completion over a class catalog that the test makes: the text and the
//! catalog are the inputs, the engine is the program under test
//! (`docs/design/completion.md`, "Types").

use std::path::{Path, PathBuf};

use oxabl_pipeline::PipelineConfig;
use oxabl_pipeline::completion::{
    CallArguments, ClassCatalog, CompletionList, CompletionRequest, FreshListing, ListedClasses,
    complete,
};
use oxabl_semantic::{ClassKind, ClassListing};
use oxabl_style::KeywordCase;
use oxabl_workspace::InMemoryFileSystem;

struct Catalog(ListedClasses);

impl ClassCatalog for Catalog {
    fn classes(&self, _: &[PathBuf]) -> ListedClasses {
        self.0.clone()
    }
}

fn class(name: &str, kind: ClassKind, is_abstract: bool, is_final: bool) -> ClassListing {
    ClassListing {
        name: name.to_string(),
        kind: Some(kind),
        is_abstract,
        is_final,
    }
}

fn catalog(classes: Vec<ClassListing>, complete: bool) -> Catalog {
    Catalog(ListedClasses {
        lists: vec![classes.into()],
        complete,
    })
}

/// The answer at the `|` of `marked`, written to `file`.
fn ask(
    catalog: &Catalog,
    file: &str,
    marked: &str,
    trigger: Option<char>,
) -> Option<CompletionList> {
    let offset = marked.find('|').expect("a cursor");
    let text = marked.replacen('|', "", 1);
    let fs = InMemoryFileSystem::new();
    let config = PipelineConfig {
        include_paths: vec![PathBuf::from("/ws")],
        ..PipelineConfig::default()
    };
    let listing = FreshListing(&fs);
    let path = Path::new("/ws").join(file);
    let request = CompletionRequest {
        text: &text,
        offset: offset as u32,
        path: &path,
        keyword_case: KeywordCase::Uppercase,
        snippets: false,
        call_arguments: CallArguments::Fill,
        trigger,
        config: &config,
        listing: &listing,
        classes: Some(catalog),
        relations: None,
    };
    complete(&request, None)
}

fn labels(list: &CompletionList) -> Vec<&str> {
    list.items.iter().map(|item| item.label.as_str()).collect()
}

fn app() -> Catalog {
    catalog(
        vec![
            class("app.Util", ClassKind::Class, false, false),
            class("app.Object", ClassKind::Class, false, false),
            class("app.Fin", ClassKind::Class, false, true),
            class("app.Fine", ClassKind::Class, false, false),
            class("app.Color", ClassKind::Enum, false, false),
            class("app.Colt", ClassKind::Class, false, false),
            class("app.IBar", ClassKind::Interface, false, false),
            class("app.query.IFoo", ClassKind::Interface, false, false),
        ],
        true,
    )
}

#[test]
fn block_level_before_or_after_the_using_statements_is_part_of_the_preamble() {
    let catalog = app();
    for marked in [
        "BLOCK-LEVEL ON ERROR UNDO, THROW.\nUSING app.*.\nDEFINE VARIABLE o AS Ut|",
        "ROUTINE-LEVEL ON ERROR UNDO, THROW.\nUSING app.*.\nDEFINE VARIABLE o AS Ut|",
        "USING app.*.\nBLOCK-LEVEL ON ERROR UNDO, THROW.\nDEFINE VARIABLE o AS Ut|",
        "BLOCK-LEVEL ON ERROR UNDO, THROW.\nUSING app.Util.\nROUTINE-LEVEL ON ERROR UNDO, THROW.\nDEFINE VARIABLE o AS Ut|",
    ] {
        let list = ask(&catalog, "t.p", marked, None).expect("a list");
        let util = list
            .items
            .iter()
            .find(|item| item.label == "Util")
            .unwrap_or_else(|| panic!("no Util for {marked:?}: {:?}", labels(&list)));
        assert!(
            util.additional_edits.is_empty(),
            "{marked:?}: {:?}",
            util.additional_edits
        );
        assert_eq!(util.insert, "Util", "{marked:?}");
    }
}

#[test]
fn the_using_edit_goes_after_the_last_using_also_behind_a_block_level_statement() {
    let catalog = app();
    let marked = "BLOCK-LEVEL ON ERROR UNDO, THROW.\nUSING other.*.\nDEFINE VARIABLE o AS Ut|";
    let list = ask(&catalog, "t.p", marked, None).expect("a list");
    let util = list.items.iter().find(|i| i.label == "Util").unwrap();
    let edit = &util.additional_edits[0];
    assert_eq!(edit.text, "\nUSING app.Util.");
    assert_eq!(
        edit.at as usize,
        marked.find("other.*.").unwrap() + "other.*.".len()
    );
    // No `USING`: the line before the first statement, as before.
    let marked = "BLOCK-LEVEL ON ERROR UNDO, THROW.\nDEFINE VARIABLE o AS Ut|";
    let list = ask(&catalog, "t.p", marked, None).expect("a list");
    let util = list.items.iter().find(|i| i.label == "Util").unwrap();
    assert_eq!(util.additional_edits[0].at, 0);
}

#[test]
fn a_package_or_class_name_that_lexes_as_a_keyword_keeps_the_list_after_the_comma() {
    let catalog = app();
    for marked in [
        "CLASS Foo IMPLEMENTS app.query.IFoo, IB|",
        "INTERFACE Foo INHERITS app.query.IFoo, IB|",
        "CLASS Foo IMPLEMENTS app.IBar, app.query.IFoo, IB|",
    ] {
        let list = ask(&catalog, "t.cls", marked, None).expect("a list");
        assert!(
            labels(&list).contains(&"IBar"),
            "{marked}: {:?}",
            labels(&list)
        );
    }
}

#[test]
fn a_dotted_word_on_a_listing_that_is_not_whole_gives_an_incomplete_list_not_null() {
    let not_ready = catalog(Vec::new(), false);
    let list = ask(&not_ready, "t.p", "x = NEW app.|", Some('.')).expect("a list, not null");
    assert!(list.incomplete && list.items.is_empty());
    // A whole listing that has nothing under the prefix gives `null`.
    let whole = catalog(Vec::new(), true);
    assert!(ask(&whole, "t.p", "x = NEW app.|", Some('.')).is_none());
}

#[test]
fn an_explicit_using_of_a_type_outside_the_listing_takes_its_simple_name() {
    let catalog = app();
    let marked = "USING Progress.Lang.Object.\nDEFINE VARIABLE o AS Obj|";
    let list = ask(&catalog, "t.p", marked, None).expect("a list");
    let named = |class: &str| {
        list.items
            .iter()
            .find(|i| i.label == "Object" && i.detail.as_deref() == Some(class))
            .unwrap_or_else(|| panic!("{class} in {:?}", labels(&list)))
    };
    let object = named("app.Object");
    assert_eq!(object.insert, "app.Object", "the simple name is taken");
    assert!(object.additional_edits.is_empty());
    // The built-in class that the `USING` names is the one with the simple name.
    assert_eq!(named("Progress.Lang.Object").insert, "Object");
}

#[test]
fn a_final_class_is_no_parent_and_an_enum_is_no_catch_type() {
    let catalog = app();
    let list = ask(&catalog, "t.cls", "CLASS Foo INHERITS Fi|", None).expect("a list");
    assert!(labels(&list).contains(&"Fine"), "{:?}", labels(&list));
    assert!(!labels(&list).contains(&"Fin"), "{:?}", labels(&list));
    // A final class is a valid type elsewhere.
    let list = ask(&catalog, "t.p", "DEFINE VARIABLE o AS Fi|", None).expect("a list");
    assert!(labels(&list).contains(&"Fin"));
    let list = ask(&catalog, "t.p", "CATCH e AS Col|", None).expect("a list");
    assert!(labels(&list).contains(&"Colt"), "{:?}", labels(&list));
    assert!(!labels(&list).contains(&"Color"), "{:?}", labels(&list));
    // An interface is a catch type (`Progress.Lang.Error` is one).
    let list = ask(&catalog, "t.p", "CATCH e AS IB|", None).expect("a list");
    assert!(labels(&list).contains(&"IBar"), "{:?}", labels(&list));
    let list = ask(&catalog, "t.p", "DEFINE VARIABLE o AS Col|", None).expect("a list");
    assert!(labels(&list).contains(&"Color"));
}
