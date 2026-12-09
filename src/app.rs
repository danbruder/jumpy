use std::sync::atomic::AtomicU64;
use std::sync::Arc;

use crate::db::Db;
use crate::presence::Presence;
use crate::rooms::Hub;

#[derive(Clone)]
pub struct App {
    pub db: Db,
    pub hub: Hub,
    pub presence: Presence,
    /// Goes up with every new score, so home screens know to refetch.
    pub scores: Arc<AtomicU64>,
}

impl App {
    pub fn new(db: Db) -> App {
        let presence = Presence::default();
        App { hub: Hub::new(db.clone(), presence.pulse.clone()), db, presence, scores: Arc::default() }
    }
}
