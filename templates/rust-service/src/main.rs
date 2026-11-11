//! {{name}}: a luhcli program whose app runs as luhproc workers
//!
//!   {{name}} app run                       the http app, here in the foreground
//!   {{name}} app start | stop | restart    fork it (and the worker) into the background
//!   {{name}} app info                      are they running, and where their logs are
//!   {{name}} config list | get KEY | set KEY [VALUE]
//!
//! How it fits together
//!   main.rs       the commands, and the workers luhproc can start
//!   config.rs     {{name}}.json in the app's config folder
//!   server.rs     the http routes (axum); they reach the managers through AppState
//!   managers/     one manager per piece of state (notes.rs is the example)
//!   worker.rs     a second background worker, started next to the app
//!
//! luhproc starts a worker by running this same binary again with the
//! worker's variable set ({{TASK}}_APP=1 ...): `check()`, first thing in
//! main, sees it and runs that worker instead of the commands.

mod config;
mod managers;
mod server;
mod worker;

use std::sync::OnceLock;

use luhcli::{Arg, CliApp, Command, ParsedArgs};
use luhlog::{error, info, set_logger, CompactFormatter, Level};
use luhproc::{process_manager, ProcessManager};
use luhtwin::{at, Encase, LuhTwin, Wrap};

use config::{AppConfig, Config};

/// the variables luhproc starts each worker with
const APP: &str = "{{TASK}}_APP";
const WORKER: &str = "{{TASK}}_WORKER";

static PM: OnceLock<ProcessManager> = OnceLock::new();

fn pm() -> &'static ProcessManager {
    PM.get().expect("the process manager is set up first thing in main")
}

/// the http app: `app run` runs it here, `app start` in the background
fn run_app() -> LuhTwin<()> {
    let config = Config::load().encase(|| "failed to load the config")?;

    let runtime = tokio::runtime::Builder::new_multi_thread()
        .enable_all()
        .build()
        .wrap(|| "failed to create the tokio runtime")?;

    runtime.block_on(server::serve(config))
}

// app: the workers in the background
// ---------------------------------------------------------------------

fn start_all() -> LuhTwin<()> {
    pm().start(APP, "app", None).encase(|| "failed to start the app")?;
    pm().start(WORKER, "worker", None).encase(|| "failed to start the worker")?;
    info!("started (`{{name}} app info` says where the logs are)");
    Ok(())
}

fn stop_all() -> LuhTwin<()> {
    pm().stop(WORKER, Some("worker")).encase(|| "failed to stop the worker")?;
    pm().stop(APP, Some("app")).encase(|| "failed to stop the app")?;
    info!("stopped");
    Ok(())
}

fn handle_app(args: &ParsedArgs) -> LuhTwin<()> {
    match args.get("action").map(String::as_str) {
        Some("run") => run_app(),
        Some("start") => start_all(),
        Some("stop") => stop_all(),
        Some("restart") => {
            stop_all()?;
            start_all()
        }
        Some("info") => {
            for (task, id) in [(APP, "app"), (WORKER, "worker")] {
                let msg = pm().info(task, id).encase(|| format!("failed to ask about {id}"))?;
                for line in msg.lines() {
                    info!("{}", line);
                }
            }
            Ok(())
        }
        _ => Err(at!("app what? run, start, stop, restart or info").into()),
    }
}

// config: {{name}}.json
// ---------------------------------------------------------------------

fn print_config(json: &serde_json::Value) {
    if let serde_json::Value::Object(map) = json {
        let width = map.keys().map(|k| k.len()).max().unwrap_or(0);
        for (key, value) in map {
            info!("{:width$}  : {}", key, value, width = width);
        }
    }
}

fn handle_config(args: &ParsedArgs) -> LuhTwin<()> {
    let config = Config::load().encase(|| "failed to load the config")?;
    let mut json = serde_json::to_value(&config).wrap(|| "failed to read the config")?;

    match args.get("action").map(String::as_str) {
        Some("list") => {
            info!("{}", Config::config_path()?.display());
            print_config(&json);
        }
        Some("get") => {
            let key = args.get("key").ok_or_else(|| at!("get which key?"))?;
            match json.get(key.as_str()) {
                Some(value) => info!("{}  : {}", key, value),
                None => {
                    error!("there's no \"{}\"; these are:", key);
                    print_config(&json);
                }
            }
        }
        Some("set") => {
            let key = args.get("key").ok_or_else(|| at!("set which key?"))?.clone();
            if json.get(&key).is_none() {
                error!("there's no \"{}\"; these are:", key);
                print_config(&json);
                return Ok(());
            }
            let value = match args.get("value") {
                Some(value) => value.clone(),
                None => {
                    use std::io::{stdin, stdout, Write};
                    print!("new value for '{}': ", key);
                    stdout().flush()?;
                    let mut line = String::new();
                    stdin().read_line(&mut line)?;
                    line.trim().to_string()
                }
            };
            // numbers and true/false stay what they are; anything else is text
            let parsed = serde_json::from_str(&value).unwrap_or(serde_json::Value::String(value.clone()));
            json[&key] = parsed;
            let updated: Config = serde_json::from_value(json)
                .wrap(|| format!("{} can't be {}", key, value))?;
            updated.save().encase(|| "failed to save the config")?;
            info!("{} = {}", key, value);
        }
        _ => return Err(at!("config what? list, get or set").into()),
    }
    Ok(())
}

fn main() -> LuhTwin<()> {
    set_logger!(level: Level::Trace, formatter: CompactFormatter);

    // every worker luhproc may be asked to run, by its variable
    let manager = process_manager!(
        APP => run_app,
        WORKER => worker::run,
    )
    .encase(|| "failed to set up the process manager")?;
    PM.set(manager).map_err(|_| at!("the process manager was set up twice"))?;

    // started as a worker? then run it (and exit) instead of the commands
    pm().check().encase(|| "a background worker failed")?;

    CliApp::new("{{name}}")
        .about("{{name}}: run it, or manage it in the background")
        .subcommand(
            Command::new("app")
                .about("run the app here (ctrl-c stops it), or start, stop, restart it in the background, or show its info")
                .arg(
                    Arg::positional("action", 0)
                        .help("what to do")
                        .possible_values(["run", "start", "stop", "restart", "info"]),
                )
                .handler(handle_app),
        )
        .subcommand(
            Command::new("config")
                .about("see or change {{name}}.json")
                .arg(
                    Arg::positional("action", 0)
                        .help("what to do")
                        .possible_values(["list", "get", "set"])
                        .when("get", vec![Arg::positional("key", 0).help("the setting")])
                        .when("set", vec![
                            Arg::positional("key", 0).help("the setting"),
                            Arg::positional("value", 1).help("its new value (asked for if left out)").required(false),
                        ]),
                )
                .handler(handle_config),
        )
        .run()
}
