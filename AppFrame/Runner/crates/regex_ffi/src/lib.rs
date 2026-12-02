use std::collections::HashMap;
use std::sync::{Arc, OnceLock, RwLock};

use corvus_regex_ecma262::Regex;
use lean_ffi::{LeanBorrowed, LeanExternalClass, LeanOwned};

static REGEX_CLASS: OnceLock<LeanExternalClass> = OnceLock::new();
static REGEX_CACHE: OnceLock<RwLock<HashMap<(String, String), Arc<Regex>>>> = OnceLock::new();

fn regex_class() -> &'static LeanExternalClass {
    REGEX_CLASS.get_or_init(LeanExternalClass::register::<Arc<Regex>>)
}

fn regex_cache() -> &'static RwLock<HashMap<(String, String), Arc<Regex>>> {
    REGEX_CACHE.get_or_init(|| RwLock::new(HashMap::new()))
}

/// Compile (or fetch from cache) an ECMA-262 regular expression, returning `Except String EcmaRegex`.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn ecma_regex_compile(
    pattern: LeanBorrowed<'_>,
    flags: LeanBorrowed<'_>,
) -> LeanOwned {
    let pat = pattern.as_str();
    let flg = flags.as_str();

    if let Ok(cache) = regex_cache().read()
        && let Some(re) = cache.get(&(pat.to_string(), flg.to_string()))
    {
        return LeanOwned::from_ctor(
            1,
            vec![LeanOwned::from_external(regex_class(), Arc::clone(re))],
        );
    }

    match Regex::new(pat, flg) {
        Ok(re) => {
            let arc = Arc::new(re);
            if let Ok(mut cache) = regex_cache().write() {
                cache.insert((pat.to_string(), flg.to_string()), Arc::clone(&arc));
            }
            LeanOwned::from_ctor(1, vec![LeanOwned::from_external(regex_class(), arc)])
        }
        Err(err) => LeanOwned::from_ctor(0, vec![LeanOwned::from_str(&err.to_string())]),
    }
}

/// Test whether `input` matches the compiled `EcmaRegex`.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn ecma_regex_is_match(
    re: LeanBorrowed<'_>,
    input: LeanBorrowed<'_>,
) -> u8 {
    let compiled = unsafe { re.external_data::<Arc<Regex>>() };
    if compiled.is_match(input.as_str()).unwrap_or(false) {
        1
    } else {
        0
    }
}
