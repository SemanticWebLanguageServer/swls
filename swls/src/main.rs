use std::sync::Arc;

use bevy_ecs::{resource::Resource, world::World};
use futures::{channel::mpsc::unbounded, StreamExt as _};
use swls::{
    client::{BinFs, Job},
    server::LspBackend,
    timings, TowerClient,
};
use swls_core::{
    lsp_types::{MessageType, SemanticTokenType},
    prelude::*,
};
use tokio::{runtime::Builder, task::LocalSet};
use tower_lsp::{LspService, Server};
use tracing::{debug, level_filters::LevelFilter};
use tracing_subscriber::{layer::Context, registry::LookupSpan, Layer};

fn version() -> String {
    let base = option_env!("APP_VERSION").unwrap_or(env!("CARGO_PKG_VERSION"));
    let git = option_env!("GIT_HASH").unwrap_or("unknown");
    let branch = option_env!("GIT_BRANCH").unwrap_or("unknown");
    let date = option_env!("VERGEN_BUILD_DATE").unwrap_or("unknown");

    format!("Semantic Web Language Server version={base} (git={git} branch={branch} date={date})")
}

struct MsgVisitor(String);

impl tracing::field::Visit for MsgVisitor {
    fn record_debug(&mut self, field: &tracing::field::Field, value: &dyn std::fmt::Debug) {
        if field.name() == "message" {
            use std::fmt::Write;
            let _ = write!(self.0, "{value:?}");
        }
    }

    fn record_str(&mut self, field: &tracing::field::Field, value: &str) {
        if field.name() == "message" {
            self.0 = value.to_string();
        }
    }
}

struct LspLogLayer {
    sender: tokio::sync::mpsc::UnboundedSender<(MessageType, String)>,
}

impl<S: tracing::Subscriber + for<'a> LookupSpan<'a>> Layer<S> for LspLogLayer {
    fn on_event(&self, event: &tracing::Event<'_>, _ctx: Context<'_, S>) {
        let msg_type = match *event.metadata().level() {
            tracing::Level::ERROR => MessageType::ERROR,
            tracing::Level::WARN => MessageType::WARNING,
            tracing::Level::INFO => MessageType::INFO,
            _ => MessageType::LOG,
        };
        let mut visitor = MsgVisitor(String::new());
        event.record(&mut visitor);
        let target = event.metadata().target();
        let _ = self
            .sender
            .send((msg_type, format!("[{target}] {}", visitor.0)));
    }
}

fn setup_world<C: Client + ClientSync + Resource + Clone>(
    client: C,
) -> (CommandSender, Vec<SemanticTokenType>) {
    let mut world = World::new();

    setup_schedule_labels::<C>(&mut world);

    let (publisher, mut rx) = DiagnosticPublisher::new();
    world.insert_resource(publisher);

    let c = client.clone();
    tokio::spawn(async move {
        while let Some(first) = rx.next().await {
            // One parse pass publishes a document once per reason; let the pass
            // finish, then send each document's latest set once.
            tokio::time::sleep(std::time::Duration::from_millis(10)).await;
            let mut batch = vec![first];
            while let Ok(item) = rx.try_recv() {
                batch.push(item);
            }
            for x in swls_core::feature::diagnostics::coalesce(batch) {
                c.publish_diagnostics(x.uri, x.diagnostics, x.version).await;
            }
        }
    });

    swls_lang_turtle::setup_world::<C>(&mut world);
    swls_lang_sparql::setup_world(&mut world);
    swls_lang_trig::setup_world::<C>(&mut world);
    swls_lang_n3::setup_world::<C>(&mut world);
    swls_lang_jsonld::setup_world::<C>(&mut world);

    // Two queues into the world: background work (documents loaded from the
    // workspace, imports, vocabularies) and the editor's requests. Requests go
    // first, so they are not answered only after everything queued before
    // them has been parsed.
    let (tx, background_rx) = unbounded();
    world.insert_resource(CommandSender(tx));
    let (request_tx, request_rx) = unbounded();
    let sender = CommandSender(request_tx);
    let mut rx = futures::stream::select_with_strategy(request_rx, background_rx, |_: &mut ()| {
        futures::stream::PollNext::Left
    });
    world.insert_resource(client.clone());
    world.insert_resource(Fs(Arc::new(BinFs::new())));

    let r = world.resource::<SemanticTokensDict>();
    let mut semantic_tokens: Vec<_> = (0..r.0.len()).map(|_| SemanticTokenType::KEYWORD).collect();
    r.0.iter()
        .for_each(|(k, v)| semantic_tokens[*v] = k.clone());

    // The world runs on its own thread. On the thread that serves the LSP
    // connection, a long parse pass (e.g. while the workspace is indexed)
    // would hold up reading requests and writing responses and logs.
    let handle = tokio::runtime::Handle::current();
    std::thread::Builder::new()
        .name("swls-world".into())
        .stack_size(16 * 1024 * 1024)
        .spawn(move || {
            let _runtime = handle.enter();
            futures::executor::block_on(async move {
                while let Some(mut x) = rx.next().await {
                    // A panic inside a system leaves the world without the
                    // schedule it was running (Bevy re-inserts a schedule only
                    // after it finishes), so every later request would hang.
                    // Exit instead: editors restart a crashed language server
                    // and show its stderr.
                    let applied = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
                        world.commands().append(&mut x);
                        world.flush();
                    }));
                    if applied.is_err() {
                        eprintln!("swls: internal error while handling a request, exiting so the editor restarts the server");
                        std::process::exit(101);
                    }
                }
            });
        })
        .expect("could not start the swls world thread");

    (sender, semantic_tokens)
}

fn setup_global_subscriber() -> tokio::sync::mpsc::UnboundedReceiver<(MessageType, String)> {
    use tracing_subscriber::{prelude::*, registry::Registry};

    let (tx, rx) = tokio::sync::mpsc::unbounded_channel();
    let lsp_layer = LspLogLayer { sender: tx }.with_filter(LevelFilter::DEBUG);

    let subscriber = Registry::default()
        .with(timings::TracingLayer::new())
        .with(lsp_layer);

    tracing::subscriber::set_global_default(subscriber).expect("Could not set global default");
    rx
}

#[tokio::main]
async fn main() {
    if std::env::args().any(|arg| arg == "--version" || arg == "-V") {
        println!("{}", version());
        return;
    }
    std::panic::set_hook(Box::new(|panic_info| {
        let backtrace = std::backtrace::Backtrace::capture();
        tracing::error!("panic: {}\n{:#?}", panic_info, backtrace);
    }));

    let mut rx = setup_global_subscriber();

    debug!("Hello world!");
    let stdin = tokio::io::stdin();
    let stdout = tokio::io::stdout();

    let (job_tx, mut job_rx) = unbounded::<Job>();

    std::thread::spawn(move || {
        let rt = Builder::new_current_thread().enable_all().build().unwrap();

        let local = LocalSet::new();

        rt.block_on(local.run_until(async move {
            while let Ok(job) = job_rx.recv().await {
                tokio::task::spawn_local(async move {
                    job().await;
                });
            }
        }));
    });

    let local = tokio::task::LocalSet::new();
    local
        .run_until(async {
            let (service, socket) = LspService::build(|client| {
                let log_client = client.clone();
                tokio::spawn(async move {
                    while let Some((ty, msg)) = rx.recv().await {
                        log_client.log_message(ty, msg).await;
                    }
                });

                let tower_client = TowerClient::new(client.clone(), job_tx);
                let (sender, tokens) = setup_world(tower_client.clone());
                LspBackend::new(sender, tower_client, tokens)
            })
            .finish();

            Server::new(stdin, stdout, socket).serve(service).await;
        })
        .await;
}
