//! The sample check of kept units: compiles some of the units that a class
//! signature or a schema key keeps, each twice in two AVM processes, and
//! compares the kept r-code with what the compiler gives now. Nothing is
//! installed here.

use std::sync::atomic::Ordering;
use std::thread;

use oxabl_workspace::SampleRate;

use super::context::Ctx;
use super::report::{Difference, SampleReport};
use crate::plan::Kept;
use crate::verify::oracle::Verdict;
use crate::verify::sample::{choose, compare, same_generic_types};
use crate::worker::{Definitions, Job, Pool, Restart, Worker, WorkerError};

/// The compiles of each form by new processes that a unit gets before it
/// counts as different: two do not always show that an address of the
/// compiler varies.
const CONFIRMATIONS: usize = 8;

/// What one compile of a unit gave.
#[derive(Debug, Clone)]
enum Compile {
    Rcode(Vec<u8>),
    Fails,
    /// No answer, and why.
    Lost(String),
}

/// How the check ended.
pub enum End {
    Cancelled,
    /// The report, and the units that the build must now compile.
    Done(SampleReport, Vec<u32>),
}

/// What the check takes from the build.
pub struct Sample<'a> {
    /// The units that did not compile, each with what changed behind its key.
    pub candidates: &'a [(u32, &'a Kept)],
    /// How many of them to compile.
    pub rate: SampleRate,
    /// Picks the units.
    pub salt: &'a str,
    pub databases: &'a [String],
}

/// Checks a sample. The build compiles every candidate after a difference,
/// and after none the units that could not be compared.
pub fn check(ctx: &Ctx<'_>, pool: &mut Pool, sample: &Sample<'_>) -> End {
    let restart = pool.restart();
    let mut workers: Vec<&mut Worker> = pool
        .workers_mut()
        .iter_mut()
        .filter(|worker| !worker.is_dead())
        .collect();
    let chosen = chosen(ctx, sample);
    let compiled = compile_twice(ctx, &mut workers, &restart, sample.databases, &chosen);
    let mut report = SampleReport {
        candidates: sample.candidates.len(),
        ..SampleReport::default()
    };
    let (stamps, compiles) = match compiled {
        Ok(compiled) => compiled,
        Err(Stopped::Cancelled) => return End::Cancelled,
        Err(Stopped::Failed(why)) => {
            let none = |unit: &u32| (ctx.infos[unit].path.clone(), why.clone());
            report.not_comparable = chosen.iter().map(none).collect();
            return End::Done(report, chosen);
        }
    };

    let mut again = Vec::new();
    for (&unit, compiles) in chosen.iter().zip(&compiles) {
        let mut verdict = judge(ctx, unit, compiles, &stamps);
        if verdict != Verdict::Equal {
            let mut confirmation = Confirmation {
                ctx,
                workers: &mut workers,
                restart: &restart,
                unit,
                stamps: &stamps,
            };
            let Some(confirmed) = confirmation.verdict() else {
                return End::Cancelled;
            };
            verdict = confirmed;
        }
        let path = ctx.infos[&unit].path.clone();
        match verdict {
            Verdict::Equal => report.compared += 1,
            Verdict::NotComparable(why) => {
                report.not_comparable.push((path, why));
                again.push(unit);
            }
            Verdict::Different(why) => {
                report.compared += 1;
                let kept = sample
                    .candidates
                    .iter()
                    .find(|(candidate, _)| *candidate == unit)
                    .map(|&(_, kept)| kept.clone())
                    .unwrap_or_default();
                report.different = Some(Difference { path, kept, why });
                let every = sample.candidates.iter().map(|&(unit, _)| unit).collect();
                return End::Done(report, every);
            }
        }
    }
    End::Done(report, again)
}

/// The units to compile. The units that a signature keeps and the ones that
/// only a schema key keeps are sampled apart, so that neither leaves the other
/// without a check.
fn chosen(ctx: &Ctx<'_>, sample: &Sample<'_>) -> Vec<u32> {
    let mut chosen = Vec::new();
    for by_signature in [true, false] {
        let group: Vec<(u32, &str)> = sample
            .candidates
            .iter()
            .filter(|(_, kept)| kept.classes.is_empty() != by_signature)
            .map(|&(unit, _)| (unit, ctx.infos[&unit].path.as_str()))
            .collect();
        let count = sample.rate.of(group.len());
        chosen.extend(
            choose(&group, sample.salt, count)
                .into_iter()
                .map(|(unit, _)| unit),
        );
    }
    chosen
}

/// Why the sample has no two compiles.
enum Stopped {
    Cancelled,
    Failed(String),
}

/// The time stamps of the tables, and two compiles of each unit of `chosen`
/// by two processes.
fn compile_twice(
    ctx: &Ctx<'_>,
    workers: &mut [&mut Worker],
    restart: &Restart,
    databases: &[String],
    chosen: &[u32],
) -> Result<(Vec<i32>, Vec<[Compile; 2]>), Stopped> {
    let stamps = match workers.first_mut() {
        Some(worker) => worker.stamps(databases, ctx.limits.unit_timeout),
        None => Err(WorkerError::Lost("no worker is left".into())),
    };
    let stamps = stamps.map_err(|error| match error {
        WorkerError::Cancelled => Stopped::Cancelled,
        error => Stopped::Failed(format!(
            "cannot read the time stamps of the tables: {error}"
        )),
    })?;
    let first = round(ctx, workers, restart, chosen, 0);
    if ctx.cancel.is_cancelled() {
        return Err(Stopped::Cancelled);
    }
    // With one worker, a new process makes the second compile another one.
    if let [worker] = workers
        && let Err(why) = worker.replace(restart)
    {
        return Err(match ctx.cancel.is_cancelled() {
            true => Stopped::Cancelled,
            false => Stopped::Failed(why),
        });
    }
    let second = round(ctx, workers, restart, chosen, 1);
    if ctx.cancel.is_cancelled() {
        return Err(Stopped::Cancelled);
    }
    let both = first.into_iter().zip(second);
    Ok((stamps, both.map(|(a, b)| [a, b]).collect()))
}

/// What a process compiled before the compile that counts.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Form {
    /// Nothing.
    Cold,
    /// The unit itself, so the process met every built-in type it names.
    Warm,
}

/// One unit that the check compiles again, each time in a new process.
struct Confirmation<'a, 'w> {
    ctx: &'a Ctx<'a>,
    workers: &'a mut [&'w mut Worker],
    restart: &'a Restart,
    unit: u32,
    stamps: &'a [i32],
}

impl Confirmation<'_, '_> {
    /// Judges the unit again, because r-code depends on what its process
    /// compiled before: a built-in generic type that the process did not meet,
    /// and that the worker did not load, makes it longer. The kept r-code can
    /// have either form. One that has neither, of a unit whose forms differ,
    /// can come from a process that met some of the types, so it is not
    /// comparable. So is one that names other built-in generic types than the
    /// compiles do: a type over a class of the workspace, which another unit
    /// brings and no compile of this one. `None`: the build was cancelled.
    fn verdict(&mut self) -> Option<Verdict> {
        let (cold, verdict) = self.judge_form(Form::Cold)?;
        if !matches!(verdict, Verdict::Different(_)) {
            return Some(verdict);
        }
        let (warm, warmed) = self.judge_form(Form::Warm)?;
        let one_form = same_form(&cold, &warm, self.stamps) && self.names_the_types_of(&cold);
        Some(match warmed {
            Verdict::Different(_) if one_form => verdict,
            Verdict::Different(_) => Verdict::NotComparable(
                "its r-code depends on what the compiler process compiled before".to_string(),
            ),
            warmed => warmed,
        })
    }

    /// Whether the kept r-code names the built-in generic types that the first
    /// of `compiles` names. A unit that does not compile names none.
    fn names_the_types_of(&self, compiles: &[Compile]) -> bool {
        match (compiles.first(), kept_rcode(self.ctx, self.unit)) {
            (Some(Compile::Rcode(now)), Ok(kept)) => same_generic_types(now, &kept),
            _ => true,
        }
    }

    /// Compiles of one `form` until the kept r-code is one of them or enough
    /// of them leave it different.
    fn judge_form(&mut self, form: Form) -> Option<(Vec<Compile>, Verdict)> {
        let mut compiles = vec![self.alone(form)];
        loop {
            compiles.push(self.alone(form));
            if self.ctx.cancel.is_cancelled() {
                return None;
            }
            let verdict = judge(self.ctx, self.unit, &compiles, self.stamps);
            if !matches!(verdict, Verdict::Different(_)) || compiles.len() == CONFIRMATIONS {
                return Some((compiles, verdict));
            }
        }
    }

    /// Compiles the unit in a new process, which is brought to `form` first.
    fn alone(&mut self, form: Form) -> Compile {
        let Some(worker) = self.workers.first_mut() else {
            return Compile::Lost("no worker is left".to_string());
        };
        if let Err(why) = worker.replace(self.restart) {
            return Compile::Lost(why);
        }
        if form == Form::Warm {
            compile(self.ctx, worker, self.restart, self.unit);
        }
        compile(self.ctx, worker, self.restart, self.unit)
    }
}

/// Whether the first compile of `warm` is one of the `cold` ones. A unit that
/// does not compile has one form.
fn same_form(cold: &[Compile], warm: &[Compile], stamps: &[i32]) -> bool {
    let rcodes: Vec<&[u8]> = cold
        .iter()
        .filter_map(|compile| match compile {
            Compile::Rcode(rcode) => Some(rcode.as_slice()),
            Compile::Fails | Compile::Lost(_) => None,
        })
        .collect();
    match warm.first() {
        Some(Compile::Rcode(rcode)) => compare(&rcodes, rcode, stamps) == Verdict::Equal,
        _ => true,
    }
}

/// The installed r-code of `unit`, or why there is none to compare.
fn kept_rcode(ctx: &Ctx<'_>, unit: u32) -> Result<Vec<u8>, String> {
    let kept = ctx.infos[&unit]
        .expected
        .iter()
        .find(|expected| expected.staged.starts_with("r/"))
        .ok_or("it has no r-code")?;
    std::fs::read(ctx.root.join(&kept.dest)).map_err(|error| format!("cannot read it: {error}"))
}

fn judge(ctx: &Ctx<'_>, unit: u32, compiles: &[Compile], stamps: &[i32]) -> Verdict {
    let kept = match kept_rcode(ctx, unit) {
        Ok(kept) => kept,
        Err(why) => return Verdict::NotComparable(why),
    };
    let mut rcodes: Vec<&[u8]> = Vec::with_capacity(compiles.len());
    for compile in compiles {
        match compile {
            Compile::Rcode(rcode) => rcodes.push(rcode),
            Compile::Fails => {}
            Compile::Lost(why) => return Verdict::NotComparable(why.clone()),
        }
    }
    if rcodes.is_empty() {
        Verdict::Different("it does not compile now".to_string())
    } else if rcodes.len() < compiles.len() {
        Verdict::NotComparable("one of the compiles failed".to_string())
    } else {
        compare(&rcodes, &kept, stamps)
    }
}

/// Compiles each unit of `units` once, shared over `workers`; `rotate` gives
/// each unit another worker.
fn round(
    ctx: &Ctx<'_>,
    workers: &mut [&mut Worker],
    restart: &Restart,
    units: &[u32],
    rotate: usize,
) -> Vec<Compile> {
    let count = workers.len();
    let mut compiles = vec![Compile::Lost("no worker is left".to_string()); units.len()];
    let done: Vec<(usize, Compile)> = thread::scope(|scope| {
        let threads: Vec<_> = workers
            .iter_mut()
            .enumerate()
            .map(|(number, worker)| {
                scope.spawn(move || {
                    units
                        .iter()
                        .enumerate()
                        .filter(|(at, _)| (at + rotate) % count == number)
                        .map(|(at, &unit)| (at, compile(ctx, worker, restart, unit)))
                        .collect::<Vec<_>>()
                })
            })
            .collect();
        threads
            .into_iter()
            .flat_map(|thread| match thread.join() {
                Ok(done) => done,
                Err(panic) => std::panic::resume_unwind(panic),
            })
            .collect()
    });
    for (at, compile) in done {
        compiles[at] = compile;
    }
    compiles
}

/// Compiles `unit` into the stage of `worker` and takes its r-code from
/// there. A worker that fails is replaced.
fn compile(ctx: &Ctx<'_>, worker: &mut Worker, restart: &Restart, unit: u32) -> Compile {
    if ctx.cancel.is_cancelled() || worker.is_dead() {
        return Compile::Lost("no compile".to_string());
    }
    let info = &ctx.infos[&unit];
    let stage = worker.stage().clone();
    let names = [info.name.clone()];
    let mut ok = false;
    let rebound = worker.rebind(
        ctx.next_request.fetch_add(1, Ordering::SeqCst),
        &ctx.options,
        ctx.xref,
        ctx.limits,
    );
    let result = rebound.and_then(|()| {
        let request = Job {
            req: ctx.next_request.fetch_add(1, Ordering::SeqCst),
            definitions: Definitions {
                propath: info.propath as u64 + 1,
                entries: &ctx.propaths[info.propath],
                options: 1,
                pairs: &ctx.options,
            },
            xref: ctx.xref,
            debug_list: ctx.debug_list,
            listing: ctx.listing,
            units: &names,
        };
        worker.run(&request, ctx.limits, &mut |compiled| ok = compiled.ok)
    });
    let rcode = info
        .expected
        .iter()
        .find(|expected| expected.staged.starts_with("r/"))
        .map(|expected| std::fs::read(stage.host().join(&expected.staged)));
    stage.clear();
    match result {
        Ok(()) if !ok => Compile::Fails,
        Ok(()) => match rcode {
            Some(Ok(rcode)) => Compile::Rcode(rcode),
            _ => Compile::Lost("the compile gave no r-code".to_string()),
        },
        Err(WorkerError::Cancelled) => {
            worker.kill();
            Compile::Lost("cancelled".to_string())
        }
        Err(error) => {
            let why = error.to_string();
            match worker.replace(restart) {
                Ok(()) => Compile::Lost(why),
                Err(replacement) => Compile::Lost(format!("{why}; {replacement}")),
            }
        }
    }
}
