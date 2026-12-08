use crate::db::Db;
use crate::presence::Presence;
use crate::rooms::Hub;

#[derive(Clone)]
pub struct App {
    pub db: Db,
    pub hub: Hub,
    pub presence: Presence,
}

impl App {
    pub fn new(db: Db) -> App {
        App { hub: Hub::new(db.clone()), db, presence: Presence::default() }
    }
}
