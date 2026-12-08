use crate::db::Db;
use crate::rooms::Hub;

#[derive(Clone)]
pub struct App {
    pub db: Db,
    pub hub: Hub,
}

impl App {
    pub fn new(db: Db) -> App {
        App { hub: Hub::new(db.clone()), db }
    }
}
