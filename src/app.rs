use std::sync::atomic::AtomicU64;
use std::sync::Arc;

use crate::db::Db;
use crate::limits::Limits;
use crate::moderation::Moderation;
use crate::piper::Piper;
use crate::presence::Presence;
use crate::rooms::Hub;
use crate::solo::Solos;

#[derive(Clone)]
pub struct App {
    pub db: Db,
    pub hub: Hub,
    pub presence: Presence,
    /// Goes up with every new score, so home screens know to refetch.
    pub scores: Arc<AtomicU64>,
    /// Solo runs friends can watch.
    pub solos: Solos,
    /// Rate limits and socket counts per IP.
    pub limits: Limits,
    /// Bans, and where players come from.
    pub moderation: Moderation,
    /// Video calls, when there's a Piper to make them with.
    pub piper: Option<Piper>,
}

impl App {
    pub fn new(db: Db, piper: Option<Piper>) -> App {
        let presence = Presence::default();
        let moderation = Moderation::load(&db.write()).expect("loading bans");
        App { hub: Hub::new(db.clone(), presence.pulse.clone()), db, presence, scores: Arc::default(), solos: Solos::default(), limits: Limits::default(), moderation, piper }
    }
}
