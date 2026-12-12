//! Release hooks of the session a cook runs in. An owner of device or evaluator state registers its release
//! while it cooks; the session's close runs the hooks, oldest first. Outside a cook (no session current on
//! this thread) nothing registers, so the owner keeps its state until its host or process closes.
//!
//! Hooks are `Send`: a session moves between threads for parallel cooks. A hook that must touch thread-bound
//! state looks it up on its own thread and does nothing when it is not there.

use std::cell::RefCell;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, Mutex};

pub type Hook = Box<dyn FnOnce() + Send>;

/// The hooks of one session.
pub type Hooks = Arc<Mutex<Vec<Hook>>>;

thread_local! {
    static CURRENT: RefCell<Option<Hooks>> = const { RefCell::new(None) };
}

pub fn new() -> Hooks {
    Arc::new(Mutex::new(Vec::new()))
}

/// Restores the previous session when a cook ends, also on unwind.
struct Restore(Option<Hooks>);

impl Drop for Restore {
    fn drop(&mut self) {
        CURRENT.with(|current| *current.borrow_mut() = self.0.take());
    }
}

/// Runs `f` with `hooks` as this thread's session.
pub fn enter(hooks: &Hooks, f: &mut dyn FnMut()) {
    let previous = CURRENT.with(|current| current.replace(Some(Arc::clone(hooks))));
    let _restore = Restore(previous);
    f()
}

/// Registers `hook` with the session this thread is cooking in. False when there is none.
pub fn register(hook: Hook) -> bool {
    CURRENT.with(|current| match current.borrow().as_ref() {
        Some(hooks) => {
            hooks.lock().unwrap_or_else(std::sync::PoisonError::into_inner).push(hook);
            true
        }
        None => false,
    })
}

/// Registers the hook `make` builds at most once until it runs: `flag` is set while the hook is pending and
/// cleared when it runs, so a cook that registers on every step adds one hook per session (and builds no hook
/// while one is pending). False when there is no session.
pub fn register_once(flag: &Arc<AtomicBool>, make: &mut dyn FnMut() -> Hook) -> bool {
    if flag.load(Ordering::SeqCst) {
        return true;
    }
    let pending = Arc::clone(flag);
    let f = make();
    let registered = register(Box::new(move || {
        pending.store(false, Ordering::SeqCst);
        f();
    }));
    if registered {
        flag.store(true, Ordering::SeqCst);
    }
    registered
}

/// Runs the hooks registered so far, oldest first, and drops them.
pub fn run(hooks: &Hooks) {
    let pending = std::mem::take(&mut *hooks.lock().unwrap_or_else(std::sync::PoisonError::into_inner));
    for hook in pending {
        hook();
    }
}
