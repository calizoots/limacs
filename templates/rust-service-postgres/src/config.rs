//! {{name}}.json, in the app's config folder (`{{name}} config list` prints where)
//!
//! Add a field to `Config` and its default below; `config get/set` pick
//! it up by name.  Files written before keep working only if the new
//! field has a default (#[serde(default)]), so give it one.

use std::{fs, path::PathBuf};

use luhcore::dirs::AppDirs;
use luhtwin::{LuhTwin, Wrap};
use serde::{Deserialize, Serialize};

/// load and save any config struct as json in the app's config folder
pub trait AppConfig: Serialize + for<'de> Deserialize<'de> + Default + Sized {
    fn app_name() -> &'static str {
        env!("CARGO_PKG_NAME")
    }

    fn config_filename() -> &'static str {
        "config.json"
    }

    fn app_dirs() -> LuhTwin<AppDirs> {
        AppDirs::for_app(Self::app_name())
            .wrap(|| format!("failed to find the folders for {}", Self::app_name()))
    }

    fn config_path() -> LuhTwin<PathBuf> {
        let dirs = Self::app_dirs()?;
        dirs.ensure_all()?;
        Ok(dirs.config.join(Self::config_filename()))
    }

    /// the saved config, or the default (saved, so there's a file to edit)
    fn load() -> LuhTwin<Self> {
        let path = Self::config_path()?;
        if path.exists() {
            let data = fs::read_to_string(&path).wrap(|| "failed to read the config file")?;
            serde_json::from_str(&data).wrap(|| format!("{} isn't valid", path.display()))
        } else {
            let config = Self::default();
            config.save()?;
            Ok(config)
        }
    }

    fn save(&self) -> LuhTwin<()> {
        let path = Self::config_path()?;
        let data = serde_json::to_string_pretty(self).wrap(|| "failed to write the config")?;
        fs::write(&path, data).wrap(|| format!("failed to write {}", path.display()))?;
        Ok(())
    }
}

#[derive(Serialize, Deserialize, Debug, Clone)]
pub struct Config {
    /// shown by /api/hello
    pub name: String,
    /// where the http app listens
    pub host: String,
    pub port: u16,
    /// the database (the container in .emacs-containers.eld)
    pub database_url: String,
}

impl Default for Config {
    fn default() -> Self {
        Self {
            name: "{{name}}".to_string(),
            host: "127.0.0.1".to_string(),
            port: {{port}},
            database_url: "postgres://dev:dev@localhost:{{db_port}}/{{crate}}".to_string(),
        }
    }
}

impl AppConfig for Config {
    fn config_filename() -> &'static str {
        "{{name}}.json"
    }
}
