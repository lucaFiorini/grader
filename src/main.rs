//! Grading TUI.
//!
//! Usage:
//!   grader <rubric.toml> <submissions_dir> [--all]
//!
//! * Every sub-folder of <submissions_dir> is one student.
//! * Students are served in random order, one grading session each.
//! * All results live in ONE file: <submissions_dir>/grades.json, updated whenever a
//!   student's session ends. Nothing is written inside the student folders.
//! * Students marked "completed" in grades.json are skipped unless --all is given.
//!
//! Rubric: a single list of [[sections]]. Each item takes a value from
//! -max_malus to points:
//!   * points = 0, max_malus = N  -> pure malus (scored from -N to 0, typed as e.g. "-3")
//!   * points = N                 -> normal section
//!   * points = N, max_malus = M  -> mixed item, scored from -M to N with signed input
//!
//! Final grade = min(sum of positive scores, max_grade) - sum of deductions, never below 0.
//! (See `totals()` if you want a different order of operations.)

use anyhow::{bail, Context, Result};
use rand::seq::SliceRandom;
use ratatui::{
    crossterm::event::{self, Event, KeyCode, KeyEvent, KeyEventKind, KeyModifiers},
    layout::{Constraint, Layout, Rect},
    style::{Color, Modifier, Style},
    text::{Line, Span},
    widgets::{Block, Cell, Clear, List, ListItem, Paragraph, Row, Table, TableState},
    DefaultTerminal, Frame,
};
use serde::{Deserialize, Serialize};
use std::{
    collections::BTreeMap,
    fs,
    path::{Path, PathBuf},
    process::{Command, Stdio},
    time::{SystemTime, UNIX_EPOCH},
};

// ===================================================================== data ==

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Rubric {
    max_grade: f64,
    sections: Vec<Item>,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Item {
    name: String,
    /// Highest positive score (0 for a pure malus).
    points: f64,
    /// Largest deduction allowed for this item (default: none).
    max_malus: Option<f64>,
}

/// One line of the grading sheet.
struct GradeRow {
    name: String,
    /// Highest positive score (0 for a pure malus).
    max: f64,
    /// Largest deduction allowed (0 = none).
    max_malus: f64,
    /// Signed: -max_malus..=max.
    value: Option<f64>,
    comment: String,
}

impl GradeRow {
    /// points = 0 and max_malus > 0: can only hold 0 or a negative value.
    fn malus_only(&self) -> bool {
        self.max == 0.0 && self.max_malus > 0.0
    }

    /// Allowed input range, for popups and the bulk editor.
    fn range(&self) -> String {
        if self.malus_only() {
            format!("-{}..0", num(self.max_malus))
        } else if self.max_malus > 0.0 {
            format!("-{}..{}", num(self.max_malus), num(self.max))
        } else {
            format!("0..{}", num(self.max))
        }
    }

    /// Text for the "Max" column.
    fn max_label(&self) -> String {
        if self.malus_only() {
            format!("-{}", num(self.max_malus))
        } else if self.max_malus > 0.0 {
            format!("-{}/{}", num(self.max_malus), num(self.max))
        } else {
            num(self.max)
        }
    }
}

// ---- grades.json (single file in the root of the submissions directory) ----

#[derive(Serialize, Deserialize, Default)]
struct GradeFile {
    #[serde(default)]
    max_grade: f64,
    /// keyed by student folder name
    #[serde(default)]
    students: BTreeMap<String, StudentGrade>,
}

fn is_false(b: &bool) -> bool {
    !*b
}

#[derive(Serialize, Deserialize, Clone)]
struct StudentGrade {
    #[serde(default)]
    completed: bool,
    /// Student marked as impossible to grade (no marks are stored for them).
    #[serde(default, skip_serializing_if = "is_false")]
    ungradeable: bool,
    /// Optional reason for `ungradeable`.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    note: Option<String>,
    #[serde(default)]
    updated_at_unix: u64,
    #[serde(default)]
    sections: Vec<Entry>,
    /// Legacy: older files stored maluses separately. Read, never written.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    maluses: Vec<Entry>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    totals: Option<TotalsOut>,
}

#[derive(Serialize, Deserialize, Clone)]
struct Entry {
    name: String,
    max_points: f64,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    max_malus: Option<f64>,
    /// Signed: -max_malus..=max_points (null = not graded).
    value: Option<f64>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    comment: Option<String>,
}

#[derive(Serialize, Deserialize, Default, Clone)]
struct TotalsOut {
    sections_total: f64,
    capped_total: f64,
    malus_total: f64,
    final_grade: f64,
}

struct Totals {
    raw: f64,
    capped: f64,
    malus: f64,
    final_: f64,
}

fn now_unix() -> u64 {
    SystemTime::now().duration_since(UNIX_EPOCH).map(|d| d.as_secs()).unwrap_or(0)
}

fn r6(x: f64) -> f64 {
    (x * 1e6).round() / 1e6
}

/// Positive scores are summed and capped at `max_grade`, then deductions are
/// subtracted. The result never goes below zero.
fn totals(rows: &[GradeRow], max_grade: f64) -> Totals {
    let raw: f64 = rows.iter().filter_map(|r| r.value).filter(|v| *v > 0.0).sum();
    let malus: f64 = rows.iter().filter_map(|r| r.value).filter(|v| *v < 0.0).map(|v| -v).sum();
    let capped = raw.min(max_grade);
    let final_ = (capped - malus).max(0.0);
    Totals { raw: r6(raw), capped: r6(capped), malus: r6(malus), final_: r6(final_) }
}

/// Compact number formatting: 1.0 -> "1", 0.5 -> "0.5".
fn num(x: f64) -> String {
    let s = format!("{:.3}", x);
    let s = s.trim_end_matches('0').trim_end_matches('.').to_string();
    if s.is_empty() || s == "-" || s == "-0" { "0".into() } else { s }
}

/// Parses a score typed by the user. Accepts "," as decimal separator.
/// The value is signed for every row: deductions are negative (e.g. "-3").
fn parse_score(text: &str, row: &GradeRow) -> Result<f64, String> {
    let t = text.trim().replace(',', ".");
    let v: f64 = t.parse().map_err(|_| format!("'{}' is not a number", text.trim()))?;
    if !v.is_finite() {
        return Err("not a finite number".into());
    }
    if v < -row.max_malus - 1e-9 || v > row.max + 1e-9 {
        return Err(format!("{} is outside {}", num(v), row.range()));
    }
    let v = v.clamp(-row.max_malus, row.max);
    Ok(if v == 0.0 { 0.0 } else { v }) // avoid -0
}

fn validate(r: &Rubric) -> Result<()> {
    if r.sections.is_empty() {
        bail!("the rubric has no [[sections]]");
    }
    if !(r.max_grade > 0.0) || !r.max_grade.is_finite() {
        bail!("max_grade must be a positive number");
    }
    for it in &r.sections {
        if !(it.points >= 0.0) || !it.points.is_finite() {
            bail!("'{}' has invalid points", it.name);
        }
        if let Some(m) = it.max_malus {
            if !(m >= 0.0) || !m.is_finite() {
                bail!("'{}' has invalid max_malus", it.name);
            }
        }
        if it.points == 0.0 && it.max_malus.unwrap_or(0.0) == 0.0 {
            bail!("'{}' has points = 0 and no max_malus, so nothing can be entered", it.name);
        }
    }
    if !r.sections.iter().any(|s| s.points > 0.0) {
        bail!("at least one section must have points > 0");
    }
    Ok(())
}

// ============================================================== text editor ==

/// Minimal multi-line text buffer with a cursor (char-indexed).
/// Used for the single-line popups and for the bulk editor.
struct TextBuf {
    lines: Vec<String>,
    row: usize,
    col: usize,
}

impl TextBuf {
    fn single(text: &str) -> Self {
        Self { lines: vec![text.to_string()], row: 0, col: text.chars().count() }
    }

    fn multi(lines: Vec<String>) -> Self {
        let col = lines.first().map(|l| l.chars().count()).unwrap_or(0);
        Self { lines, row: 0, col }
    }

    fn len(&self) -> usize {
        self.lines[self.row].chars().count()
    }

    fn byte(&self) -> usize {
        let l = &self.lines[self.row];
        l.char_indices().nth(self.col).map(|(i, _)| i).unwrap_or(l.len())
    }

    fn insert(&mut self, c: char) {
        let b = self.byte();
        self.lines[self.row].insert(b, c);
        self.col += 1;
    }

    fn backspace(&mut self) {
        if self.col > 0 {
            self.col -= 1;
            let b = self.byte();
            self.lines[self.row].remove(b);
        }
    }

    fn delete(&mut self) {
        if self.col < self.len() {
            let b = self.byte();
            self.lines[self.row].remove(b);
        }
    }

    fn up(&mut self) {
        if self.row > 0 {
            self.row -= 1;
            self.col = self.col.min(self.len());
        }
    }

    fn down(&mut self) {
        if self.row + 1 < self.lines.len() {
            self.row += 1;
            self.col = self.col.min(self.len());
        }
    }

    /// Move to the next line with the cursor at its end (used by Enter/Tab).
    fn next_line(&mut self) {
        if self.row + 1 < self.lines.len() {
            self.row += 1;
            self.col = self.len();
        }
    }

    fn handle_key(&mut self, key: KeyEvent) {
        let ctrl = key.modifiers.contains(KeyModifiers::CONTROL);
        match key.code {
            KeyCode::Char('u') if ctrl => {
                self.lines[self.row].clear();
                self.col = 0;
            }
            KeyCode::Char(c) if !ctrl && !key.modifiers.contains(KeyModifiers::ALT) => self.insert(c),
            KeyCode::Backspace => self.backspace(),
            KeyCode::Delete => self.delete(),
            KeyCode::Left => self.col = self.col.saturating_sub(1),
            KeyCode::Right => {
                if self.col < self.len() {
                    self.col += 1;
                }
            }
            KeyCode::Home => self.col = 0,
            KeyCode::End => self.col = self.len(),
            KeyCode::Up => self.up(),
            KeyCode::Down => self.down(),
            _ => {}
        }
    }
}

// ==================================================================== app ====

/// State of the comment popup: text buffer, whether to move to the next row
/// afterwards (set when reached via Space), and the highlighted suggestion.
struct CommentEdit {
    buf: TextBuf,
    advance: bool,
    sel: Option<usize>,
}

impl CommentEdit {
    fn new(text: &str, advance: bool) -> Self {
        Self { buf: TextBuf::single(text), advance, sel: None }
    }
}

enum Mode {
    Normal,
    EditValue(TextBuf),
    EditComment(CommentEdit),
    /// reason popup for marking the student non-gradeable
    Ungradeable(TextBuf),
    /// student search: text typed, and the highlighted match (index into search_matches)
    Search(TextBuf, Option<usize>),
    Bulk { buf: TextBuf, error: Option<String> },
}

struct App {
    rubric: Rubric,
    queue: Vec<PathBuf>,
    idx: usize,
    rows: Vec<GradeRow>,
    selected: usize,
    mode: Mode,
    status: String,
    confirm_finish: bool,
    loaded_completed: bool,
    loaded_ungradeable: bool,
    loaded_note: Option<String>,
    files: Vec<String>,
    table_state: TableState,
    finished: usize,
    quit: bool,
    /// submissions directory; grades.json lives here
    root: PathBuf,
    /// in-memory copy of grades.json (also the source of comment suggestions)
    file: GradeFile,
}

fn blank_rows(r: &Rubric) -> Vec<GradeRow> {
    r.sections
        .iter()
        .map(|it| GradeRow {
            name: it.name.clone(),
            max: it.points,
            max_malus: it.max_malus.unwrap_or(0.0),
            value: None,
            comment: String::new(),
        })
        .collect()
}

/// Reads grades.json. A missing file is fine; an unreadable/invalid one is an error
/// (so it can never be silently overwritten).
fn load_grade_file(path: &Path) -> Result<GradeFile> {
    if !path.exists() {
        return Ok(GradeFile::default());
    }
    let text = fs::read_to_string(path).with_context(|| format!("cannot read {}", path.display()))?;
    serde_json::from_str(&text)
        .with_context(|| format!("{} is not valid; fix or move it before grading", path.display()))
}

fn write_grade_file(root: &Path, file: &GradeFile) -> Result<()> {
    let tmp = root.join("grades.json.tmp");
    let fin = root.join("grades.json");
    fs::write(&tmp, serde_json::to_string_pretty(file)?)?;
    fs::rename(&tmp, &fin)?;
    Ok(())
}

fn human(n: u64) -> String {
    const U: [&str; 4] = ["B", "KB", "MB", "GB"];
    let mut x = n as f64;
    let mut i = 0;
    while x >= 1024.0 && i < 3 {
        x /= 1024.0;
        i += 1;
    }
    if i == 0 { format!("{n} B") } else { format!("{x:.1} {}", U[i]) }
}

fn list_files(dir: &Path) -> Vec<String> {
    let mut v: Vec<String> = match fs::read_dir(dir) {
        Ok(rd) => rd
            .filter_map(|e| e.ok())
            .filter_map(|e| {
                let name = e.file_name().to_string_lossy().into_owned();
                let meta = e.metadata().ok()?;
                Some(if meta.is_dir() {
                    format!("{name}/")
                } else {
                    format!("{name}  ({})", human(meta.len()))
                })
            })
            .collect(),
        Err(_) => Vec::new(),
    };
    v.sort();
    v
}

fn open_folder_or_file(path: &Path) {
    let opener = if cfg!(target_os = "macos") {
        "open"
    } else if cfg!(target_os = "windows") {
        "explorer"
    } else {
        "xdg-open"
    };
    let arg = if let Ok(mut dir) = fs::read_dir(path) {
        let first_file = dir.next();
        if let Some(Ok(file)) = first_file && dir.count() == 0 {
            file.path()
        } else {
            path.to_path_buf()
        }
    } else {
        path.to_path_buf()
    };
    let _ = Command::new(opener)
        .arg(arg)
        .stdin(Stdio::null())
        .stdout(Stdio::null())
        .stderr(Stdio::null())
        .spawn();
}

struct Suggestion {
    text: String,
    count: usize,
    marks: Vec<f64>,
    same_mark: bool,
}

impl App {
    fn new(rubric: Rubric, queue: Vec<PathBuf>, root: PathBuf, file: GradeFile) -> Self {
        Self {
            rubric,
            queue,
            idx: 0,
            rows: Vec::new(),
            selected: 0,
            mode: Mode::Normal,
            status: String::new(),
            confirm_finish: false,
            loaded_completed: false,
            loaded_ungradeable: false,
            loaded_note: None,
            files: Vec::new(),
            table_state: TableState::default(),
            finished: 0,
            quit: false,
            root,
            file,
        }
    }

    fn student_name(&self) -> String {
        self.queue[self.idx]
            .file_name()
            .map(|n| n.to_string_lossy().into_owned())
            .unwrap_or_default()
    }

    /// Sets up the grading sheet for the student at `self.idx`,
    /// pre-filling it from grades.json if the student has an entry there.
    fn load_student(&mut self) {
        let dir = self.queue[self.idx].clone();
        let mut rows = blank_rows(&self.rubric);
        let existing = self.file.students.get(&self.student_name()).cloned();
        self.loaded_completed = existing.as_ref().map(|g| g.completed).unwrap_or(false);
        self.loaded_ungradeable = existing.as_ref().map(|g| g.ungradeable).unwrap_or(false);
        self.loaded_note = existing.as_ref().and_then(|g| g.note.clone());
        if let Some(g) = &existing {
            for row in rows.iter_mut() {
                // `maluses` is only populated by files written by older versions
                if let Some(e) = g.sections.iter().chain(&g.maluses).find(|e| e.name == row.name) {
                    row.value = e.value.map(|v| v.clamp(-row.max_malus, row.max));
                    row.comment = e.comment.clone().unwrap_or_default();
                }
            }
        }
        self.rows = rows;
        self.selected = 0;
        self.files = list_files(&dir);
        self.mode = Mode::Normal;
        self.confirm_finish = false;
    }

    fn touched(&self) -> bool {
        self.rows.iter().any(|r| r.value.is_some() || !r.comment.is_empty())
    }

    fn build_grading(&self, completed: bool) -> StudentGrade {
        let t = totals(&self.rows, self.rubric.max_grade);
        let entry = |r: &GradeRow| Entry {
            name: r.name.clone(),
            max_points: r.max,
            max_malus: if r.max_malus > 0.0 { Some(r.max_malus) } else { None },
            value: r.value,
            comment: if r.comment.is_empty() { None } else { Some(r.comment.clone()) },
        };
        StudentGrade {
            completed,
            ungradeable: false,
            note: None,
            updated_at_unix: now_unix(),
            sections: self.rows.iter().map(entry).collect(),
            maluses: Vec::new(),
            totals: Some(TotalsOut {
                sections_total: t.raw,
                capped_total: t.capped,
                malus_total: if t.malus == 0.0 { 0.0 } else { -t.malus },
                final_grade: t.final_,
            }),
        }
    }

    /// Records the current student in grades.json (the only place results are stored).
    fn save(&mut self, completed: bool) -> Result<()> {
        let g = self.build_grading(completed);
        let name = self.student_name();
        self.file.max_grade = self.rubric.max_grade;
        self.file.students.insert(name, g);
        write_grade_file(&self.root, &self.file)
    }

    /// Ends the current student's session and moves to the next one.
    fn finish(&mut self, confirmed: bool) {
        // Already marked non-gradeable and nothing entered this session: just move on,
        // rather than re-saving them as a normal graded student and clearing the flag.
        if self.loaded_ungradeable && !self.touched() {
            self.advance("→ next student (left as non-gradeable)");
            return;
        }
        // Pure-malus rows don't have to be graded (no entry = no deduction).
        let ungraded = self.rows.iter().filter(|r| !r.malus_only() && r.value.is_none()).count();
        if ungraded > 0 && !confirmed {
            self.status = format!(
                "{ungraded} section(s) not graded yet (counted as 0). Press n again to finish anyway."
            );
            self.confirm_finish = true;
            return;
        }
        if let Err(e) = self.save(true) {
            self.status = format!("✗ save failed: {e}");
            return;
        }
        self.advance("✓ saved — next student");
    }

    /// Completed students stay "completed" when re-saved; a formerly non-gradeable one does not.
    fn keep_completed(&self) -> bool {
        self.loaded_completed && !self.loaded_ungradeable
    }

    /// Moves on to the next student in the queue (or ends the session after the last one).
    fn advance(&mut self, msg: &str) {
        self.finished += 1;
        self.idx += 1;
        if self.idx >= self.queue.len() {
            self.idx = self.queue.len() - 1; // keep indices valid for the summary
            self.quit = true;
        } else {
            self.load_student();
            self.status = msg.to_string();
        }
    }

    /// Jumps to another student in the queue (arrow keys / search), saving
    /// whatever has been entered for the current one first. Does not mark them
    /// completed and does not reorder the queue, so they'll be revisited normally.
    fn goto(&mut self, new_idx: usize, msg: String) {
        if new_idx == self.idx {
            self.status = msg;
            return;
        }
        if self.touched() {
            if let Err(e) = self.save(self.keep_completed()) {
                self.status = format!("✗ save failed: {e}");
                return;
            }
        }
        self.idx = new_idx;
        self.load_student();
        self.status = msg;
    }

    fn prev_student(&mut self) {
        if self.idx == 0 {
            self.status = "Already at the first student.".into();
        } else {
            let i = self.idx - 1;
            self.goto(i, "← previous student".into());
        }
    }

    fn next_student(&mut self) {
        if self.idx + 1 >= self.queue.len() {
            self.status = "Already at the last student.".into();
        } else {
            let i = self.idx + 1;
            self.goto(i, "→ next student".into());
        }
    }

    /// Students whose name matches every word typed, case-insensitively; current
    /// student first if it matches, then names starting with the query, then the rest.
    fn search_matches(&self, query: &str) -> Vec<usize> {
        let q = query.trim().to_lowercase();
        if q.is_empty() {
            return Vec::new();
        }
        let words: Vec<&str> = q.split_whitespace().collect();
        let names: Vec<String> = self
            .queue
            .iter()
            .map(|p| p.file_name().map(|n| n.to_string_lossy().into_owned()).unwrap_or_default())
            .collect();
        let mut hits: Vec<usize> = (0..names.len())
            .filter(|&i| {
                let n = names[i].to_lowercase();
                words.iter().all(|w| n.contains(w))
            })
            .collect();
        hits.sort_by_key(|&i| {
            let starts = !names[i].to_lowercase().starts_with(&q);
            (starts, names[i].to_lowercase())
        });
        hits.truncate(20);
        hits
    }

    /// Records the student as non-gradeable (no marks stored) and moves on.
    fn mark_ungradeable(&mut self, reason: String) {
        let reason = reason.trim().to_string();
        let name = self.student_name();
        self.file.max_grade = self.rubric.max_grade;
        self.file.students.insert(
            name,
            StudentGrade {
                completed: true,
                ungradeable: true,
                note: if reason.is_empty() { None } else { Some(reason) },
                updated_at_unix: now_unix(),
                sections: Vec::new(),
                maluses: Vec::new(),
                totals: None,
            },
        );
        if let Err(e) = write_grade_file(&self.root, &self.file) {
            self.status = format!("✗ save failed: {e}");
            return;
        }
        self.advance("✓ marked non-gradeable — next student");
    }

    fn save_and_quit(&mut self) {
        if self.touched() {
            if let Err(e) = self.save(self.keep_completed()) {
                self.status = format!("✗ save failed: {e}  (Ctrl+C quits without saving)");
                return;
            }
        }
        self.quit = true;
    }

    fn select_next(&mut self) {
        if self.selected + 1 < self.rows.len() {
            self.selected += 1;
        }
    }

    /// Previous comments for the selected section that match what has been typed.
    /// Comments that were given with the same mark come first.
    fn suggestions(&self, typed: &str) -> Vec<Suggestion> {
        let row = &self.rows[self.selected];
        let mark = row.value.map(r6);
        let typed = typed.trim();
        let q = typed.to_lowercase();
        let words: Vec<&str> = q.split_whitespace().collect();

        // every comment ever saved for this section, with the mark it was given with
        let hits = self
            .file
            .students
            .values()
            .flat_map(|g| g.sections.iter().chain(&g.maluses))
            .filter(|e| e.name == row.name)
            .filter_map(|e| {
                let c = e.comment.as_deref()?.trim();
                if c.is_empty() { None } else { Some((c, e.value.map(r6))) }
            });

        let mut agg: Vec<Suggestion> = Vec::new();
        for (text, hmark) in hits {
            if text == typed {
                continue;
            }
            let t = text.to_lowercase();
            if !words.iter().all(|w| t.contains(w)) {
                continue;
            }
            let same = matches!((mark, hmark), (Some(a), Some(b)) if (a - b).abs() < 1e-9);
            match agg.iter_mut().find(|s| s.text == text) {
                Some(s) => {
                    s.count += 1;
                    s.same_mark |= same;
                    if let Some(m) = hmark {
                        if !s.marks.iter().any(|x| (x - m).abs() < 1e-9) {
                            s.marks.push(m);
                        }
                    }
                }
                None => agg.push(Suggestion {
                    text: text.to_string(),
                    count: 1,
                    marks: hmark.into_iter().collect(),
                    same_mark: same,
                }),
            }
        }
        for s in agg.iter_mut() {
            s.marks.sort_by(|a, b| b.total_cmp(a));
        }
        agg.sort_by(|a, b| {
            let pa = a.text.to_lowercase().starts_with(&q);
            let pb = b.text.to_lowercase().starts_with(&q);
            b.same_mark
                .cmp(&a.same_mark)
                .then(pb.cmp(&pa))
                .then(b.count.cmp(&a.count))
                .then(a.text.cmp(&b.text))
        });
        agg.truncate(8);
        agg
    }

    // ------------------------------------------------------------ keys ----

    fn on_key(&mut self, key: KeyEvent) {
        let mode = std::mem::replace(&mut self.mode, Mode::Normal);
        match mode {
            Mode::Normal => self.key_normal(key),
            Mode::EditValue(buf) => self.key_value(buf, key),
            Mode::EditComment(ce) => self.key_comment(ce, key),
            Mode::Ungradeable(buf) => self.key_ungradeable(buf, key),
            Mode::Search(buf, sel) => self.key_search(buf, sel, key),
            Mode::Bulk { buf, error } => self.key_bulk(buf, error, key),
        }
    }

    fn key_normal(&mut self, key: KeyEvent) {
        let ctrl = key.modifiers.contains(KeyModifiers::CONTROL);
        let confirmed = self.confirm_finish;
        self.confirm_finish = false;
        self.status.clear();

        match key.code {
            KeyCode::Char('c') if ctrl => self.quit = true,
            KeyCode::Char('q') => self.save_and_quit(),
            KeyCode::Up | KeyCode::Char('k') => self.selected = self.selected.saturating_sub(1),
            KeyCode::Down | KeyCode::Char('j') => self.select_next(),
            KeyCode::Enter | KeyCode::Char('e') => {
                let text = self.rows[self.selected].value.map(num).unwrap_or_default();
                self.mode = Mode::EditValue(TextBuf::single(&text));
            }
            KeyCode::Char('c') => {
                let text = self.rows[self.selected].comment.clone();
                self.mode = Mode::EditComment(CommentEdit::new(&text, false));
            }
            KeyCode::Char('b') => {
                let lines = self
                    .rows
                    .iter()
                    .map(|r| {
                        let mut s = r.value.map(num).unwrap_or_default();
                        if !r.comment.is_empty() {
                            if !s.is_empty() {
                                s.push(' ');
                            }
                            s.push_str("# ");
                            s.push_str(&r.comment);
                        }
                        s
                    })
                    .collect();
                self.mode = Mode::Bulk { buf: TextBuf::multi(lines), error: None };
            }
            KeyCode::Char('f') => {
                // "full": the max score, or the max deduction for a pure malus
                let r = &mut self.rows[self.selected];
                r.value = Some(if r.malus_only() { -r.max_malus } else { r.max });
                self.select_next();
            }
            KeyCode::Char('z') => {
                self.rows[self.selected].value = Some(0.0);
                self.select_next();
            }
            KeyCode::Char('x') | KeyCode::Delete => self.rows[self.selected].value = None,
            KeyCode::Char('s') => match self.save(self.keep_completed()) {
                Ok(()) => self.status = "✓ saved".into(),
                Err(e) => self.status = format!("✗ save failed: {e}"),
            },
            KeyCode::Char('o') => open_folder_or_file(&self.queue[self.idx]),
            KeyCode::Left => self.prev_student(),
            KeyCode::Right => self.next_student(),
            KeyCode::Char('/') => self.mode = Mode::Search(TextBuf::single(""), None),
            KeyCode::Char('u') => {
                let t = self.loaded_note.clone().unwrap_or_default();
                self.mode = Mode::Ungradeable(TextBuf::single(&t));
            }
            KeyCode::Char('n') => self.finish(confirmed),
            KeyCode::Char(c) if c.is_ascii_digit() || c == '.' || c == ',' || c == '-' => {
                self.mode = Mode::EditValue(TextBuf::single(&c.to_string()));
            }
            _ => {}
        }
    }

    fn key_value(&mut self, mut buf: TextBuf, key: KeyEvent) {
        match key.code {
            KeyCode::Esc => self.status.clear(),
            // Enter: confirm and move to the next row.
            // Space: confirm and jump straight to this row's comment.
            KeyCode::Enter | KeyCode::Char(' ') => {
                let to_comment = key.code == KeyCode::Char(' ');
                let text = buf.lines[0].clone();
                let row = &mut self.rows[self.selected];
                let result = if text.trim().is_empty() {
                    Ok(None)
                } else {
                    parse_score(&text, row).map(Some)
                };
                match result {
                    Ok(v) => {
                        row.value = v;
                        self.status.clear();
                        if to_comment {
                            let c = self.rows[self.selected].comment.clone();
                            self.mode = Mode::EditComment(CommentEdit::new(&c, true));
                        } else if v.is_some() {
                            self.select_next();
                        }
                    }
                    Err(e) => {
                        self.status = format!("✗ {e}");
                        self.mode = Mode::EditValue(buf);
                    }
                }
            }
            KeyCode::Char(c)
                if !key.modifiers.contains(KeyModifiers::CONTROL)
                    && !(c.is_ascii_digit() || matches!(c, '.' | ',' | '-' | '+')) => {}
            _ => {
                buf.handle_key(key);
                self.mode = Mode::EditValue(buf);
            }
        }
    }

    fn key_comment(&mut self, mut ce: CommentEdit, key: KeyEvent) {
        let sugg = self.suggestions(&ce.buf.lines[0]);
        let n = sugg.len();
        match key.code {
            KeyCode::Esc => {
                self.status.clear();
                if ce.advance {
                    self.select_next();
                }
            }
            // Enter uses the highlighted suggestion if there is one, else the typed text.
            KeyCode::Enter => {
                let text = match ce.sel {
                    Some(i) if i < n => sugg[i].text.clone(),
                    _ => ce.buf.lines[0].trim().to_string(),
                };
                self.rows[self.selected].comment = text;
                self.status.clear();
                if ce.advance {
                    self.select_next();
                }
            }
            // Tab copies the highlighted (or best) suggestion into the editor so it can be tweaked.
            KeyCode::Tab => {
                let i = ce.sel.unwrap_or(0);
                if i < n {
                    ce.buf = TextBuf::single(&sugg[i].text);
                    ce.sel = None;
                }
                self.mode = Mode::EditComment(ce);
            }
            KeyCode::Down => {
                if n > 0 {
                    ce.sel = Some(match ce.sel {
                        None => 0,
                        Some(i) => (i + 1).min(n - 1),
                    });
                }
                self.mode = Mode::EditComment(ce);
            }
            KeyCode::Up => {
                ce.sel = match ce.sel {
                    Some(i) if i > 0 => Some(i - 1),
                    _ => None,
                };
                self.mode = Mode::EditComment(ce);
            }
            _ => {
                ce.buf.handle_key(key);
                ce.sel = None;
                self.mode = Mode::EditComment(ce);
            }
        }
    }

    fn key_search(&mut self, mut buf: TextBuf, sel: Option<usize>, key: KeyEvent) {
        let hits = self.search_matches(&buf.lines[0]);
        let n = hits.len();
        match key.code {
            KeyCode::Esc => self.status.clear(),
            KeyCode::Down => {
                let sel = Some(match sel {
                    None => 0,
                    Some(i) => (i + 1).min(n.saturating_sub(1)),
                });
                self.mode = Mode::Search(buf, sel);
            }
            KeyCode::Up => {
                let sel = match sel {
                    Some(i) if i > 0 => Some(i - 1),
                    _ => None,
                };
                self.mode = Mode::Search(buf, sel);
            }
            KeyCode::Enter => {
                let i = sel.unwrap_or(0);
                if let Some(&idx) = hits.get(i) {
                    let name = self.queue[idx]
                        .file_name()
                        .map(|n| n.to_string_lossy().into_owned())
                        .unwrap_or_default();
                    self.goto(idx, format!("→ jumped to {name}"));
                } else {
                    self.status = "No match.".into();
                }
            }
            _ => {
                buf.handle_key(key);
                self.mode = Mode::Search(buf, None);
            }
        }
    }

    fn key_ungradeable(&mut self, mut buf: TextBuf, key: KeyEvent) {
        match key.code {
            KeyCode::Esc => self.status = "cancelled".into(),
            KeyCode::Enter => {
                let reason = buf.lines[0].clone();
                self.mark_ungradeable(reason);
            }
            _ => {
                buf.handle_key(key);
                self.mode = Mode::Ungradeable(buf);
            }
        }
    }

    fn key_bulk(&mut self, mut buf: TextBuf, _error: Option<String>, key: KeyEvent) {
        let ctrl = key.modifiers.contains(KeyModifiers::CONTROL);
        if key.code == KeyCode::Esc {
            self.status = "bulk edit cancelled".into();
            return;
        }
        let on_last = buf.row + 1 == buf.lines.len();
        let apply = (ctrl && key.code == KeyCode::Char('s'))
            || key.code == KeyCode::F(2)
            || (key.code == KeyCode::Enter && on_last);
        if apply {
            match self.apply_bulk(&buf) {
                Ok(()) => self.status = "✓ bulk edit applied".into(),
                Err((line, msg)) => {
                    buf.row = line;
                    buf.col = buf.len();
                    self.mode = Mode::Bulk { buf, error: Some(msg) };
                }
            }
            return;
        }
        match key.code {
            KeyCode::Enter | KeyCode::Tab => buf.next_line(),
            KeyCode::BackTab => buf.up(),
            _ => buf.handle_key(key),
        }
        self.mode = Mode::Bulk { buf, error: None };
    }

    /// Validates every line first; nothing is applied unless all lines are valid.
    fn apply_bulk(&mut self, buf: &TextBuf) -> Result<(), (usize, String)> {
        let mut parsed: Vec<(Option<f64>, String)> = Vec::new();
        for (i, line) in buf.lines.iter().enumerate() {
            let row = &self.rows[i];
            let (val_part, comment) = match line.split_once('#') {
                Some((v, c)) => (v, c.trim().to_string()),
                None => (line.as_str(), String::new()),
            };
            let value = if val_part.trim().is_empty() {
                None
            } else {
                Some(parse_score(val_part, row).map_err(|e| {
                    (i, format!("line {} ({}): {}", i + 1, row.name, e))
                })?)
            };
            parsed.push((value, comment));
        }
        for (row, (v, c)) in self.rows.iter_mut().zip(parsed) {
            row.value = v;
            row.comment = c;
        }
        Ok(())
    }
}

// ===================================================================== ui ====

fn centered(area: Rect, w: u16, h: u16) -> Rect {
    let w = w.min(area.width);
    let h = h.min(area.height);
    Rect { x: area.x + (area.width - w) / 2, y: area.y + (area.height - h) / 2, width: w, height: h }
}

fn scroll_off(col: usize, width: usize) -> usize {
    if width > 0 && col >= width { col + 1 - width } else { 0 }
}

fn ui(f: &mut Frame, app: &mut App) {
    let area = f.area();
    let [header, main, totals_area, footer] = Layout::vertical([
        Constraint::Length(3),
        Constraint::Min(6),
        Constraint::Length(5),
        Constraint::Length(3),
    ])
    .areas(area);

    // ---- header ----
    let tag = if app.loaded_ungradeable {
        match &app.loaded_note {
            Some(n) => format!("   (marked non-gradeable: {n} — saving a grade clears this)"),
            None => "   (marked non-gradeable — saving a grade clears this)".to_string(),
        }
    } else if app.loaded_completed {
        "   (already graded — re-grading)".to_string()
    } else {
        String::new()
    };
    let hdr = Line::from(vec![
        Span::styled(
            app.student_name(),
            Style::new().fg(Color::Cyan).add_modifier(Modifier::BOLD),
        ),
        Span::raw(format!("   student {}/{}", app.idx + 1, app.queue.len())),
        Span::styled(tag, Style::new().fg(Color::Yellow)),
    ]);
    f.render_widget(Paragraph::new(hdr).block(Block::bordered().title(" Grading ")), header);

    // ---- rubric table + files ----
    let [left, right] =
        Layout::horizontal([Constraint::Percentage(70), Constraint::Percentage(30)]).areas(main);

    let rows: Vec<Row> = app
        .rows
        .iter()
        .map(|r| {
            let (score, style) = match r.value {
                None => ("–".to_string(), Style::new().fg(Color::DarkGray)),
                Some(v) if v < 0.0 => (num(v), Style::new().fg(Color::Red)),
                Some(v) if r.max > 0.0 && (v - r.max).abs() < 1e-9 => {
                    (num(v), Style::new().fg(Color::Green))
                }
                Some(v) => (num(v), Style::new()),
            };
            let name = if r.malus_only() { format!("− {}", r.name) } else { r.name.clone() };
            Row::new(vec![
                Cell::from(name),
                Cell::from(score),
                Cell::from(r.max_label()),
                Cell::from(r.comment.clone()),
            ])
            .style(style)
        })
        .collect();
    let table = Table::new(
        rows,
        [
            Constraint::Percentage(32),
            Constraint::Length(7),
            Constraint::Length(9),
            Constraint::Min(10),
        ],
    )
    .header(
        Row::new(vec!["Section", "Score", "Max", "Comment"])
            .style(Style::new().fg(Color::Cyan).add_modifier(Modifier::BOLD)),
    )
    .block(Block::bordered().title(" Rubric "))
    .row_highlight_style(Style::new().add_modifier(Modifier::REVERSED))
    .highlight_symbol("▶ ");
    app.table_state.select(Some(app.selected));
    f.render_stateful_widget(table, left, &mut app.table_state);

    let items: Vec<ListItem> = app.files.iter().map(|s| ListItem::new(s.clone())).collect();
    f.render_widget(List::new(items).block(Block::bordered().title(" Files (o = open folder) ")), right);

    // ---- totals ----
    let t = totals(&app.rows, app.rubric.max_grade);
    let sum_points: f64 = app.rubric.sections.iter().map(|s| s.points).sum();
    let max_grade = app.rubric.max_grade;
    let lines = vec![
        Line::from(format!(
            "Sections  {} / {}   → capped at {} (max grade {})",
            num(t.raw),
            num(sum_points),
            num(t.capped),
            num(max_grade)
        )),
        Line::from(format!("Maluses   {}", if t.malus == 0.0 { "0".to_string() } else { format!("-{}", num(t.malus)) })),
        Line::from(Span::styled(
            format!("FINAL     {} / {}", num(t.final_), num(max_grade)),
            Style::new().fg(Color::Green).add_modifier(Modifier::BOLD),
        )),
    ];
    f.render_widget(Paragraph::new(lines).block(Block::bordered().title(" Totals ")), totals_area);

    // ---- footer ----
    let help: Vec<&str> = match &app.mode {
        Mode::Normal => vec![
            "↑↓ select · Enter/digits score · c comment · b bulk edit · f full · z zero · x clear",
            "←→ prev/next student · / search · u non-gradeable · o open folder · s save · n finish+next · q quit",
        ],
        Mode::EditValue(_) => vec!["Enter confirm · Space confirm + comment · Esc cancel · Ctrl+U clear"],
        Mode::EditComment(..) => vec!["Enter confirm · Tab fill suggestion · ↑↓ choose · Esc cancel · Ctrl+U clear"],
        Mode::Ungradeable(_) => vec!["Enter confirm (marks entered so far are discarded) · Esc cancel · Ctrl+U clear"],
        Mode::Search(..) => vec!["Enter jump to highlighted/first match · ↑↓ choose · Esc cancel"],
        Mode::Bulk { .. } => vec!["Enter/Tab next line · Ctrl+S / F2 / Enter on last line = apply · Esc cancel"],
    };
    let mut footer_lines = vec![Line::styled(app.status.clone(), Style::new().fg(Color::Yellow))];
    footer_lines.extend(help.into_iter().map(|h| Line::styled(h, Style::new().fg(Color::DarkGray))));
    f.render_widget(Paragraph::new(footer_lines), footer);

    // ---- overlays ----
    match &app.mode {
        Mode::Normal => {}
        Mode::EditValue(buf) => {
            let r = &app.rows[app.selected];
            let title = if r.malus_only() {
                format!(" {} — deduction ({}) ", r.name, r.range())
            } else {
                format!(" {} — score ({}) ", r.name, r.range())
            };
            render_line_popup(f, area, title, buf);
        }
        Mode::EditComment(ce) => {
            let title = format!(" Comment — {} ", app.rows[app.selected].name);
            render_line_popup(f, area, title, &ce.buf);
            let sugg = app.suggestions(&ce.buf.lines[0]);
            render_suggestions(f, area, &sugg, ce.sel, app.rows[app.selected].value);
        }
        Mode::Ungradeable(buf) => render_line_popup(
            f,
            area,
            " Mark as NON-GRADEABLE — reason (optional) ".to_string(),
            buf,
        ),
        Mode::Search(buf, sel) => {
            render_line_popup(f, area, " Search student — type a name ".to_string(), buf);
            let hits = app.search_matches(&buf.lines[0]);
            let names: Vec<String> = hits
                .iter()
                .map(|&i| {
                    app.queue[i]
                        .file_name()
                        .map(|n| n.to_string_lossy().into_owned())
                        .unwrap_or_default()
                })
                .collect();
            render_name_matches(f, area, &names, *sel);
        }
        Mode::Bulk { buf, error } => render_bulk(f, area, &app.rows, buf, error),
    }
}

fn render_line_popup(f: &mut Frame, area: Rect, title: String, buf: &TextBuf) {
    let rect = centered(area, 72, 3);
    f.render_widget(Clear, rect);
    let block = Block::bordered().title(title);
    let inner = block.inner(rect);
    let off = scroll_off(buf.col, inner.width as usize);
    f.render_widget(
        Paragraph::new(buf.lines[0].as_str()).block(block).scroll((0, off as u16)),
        rect,
    );
    f.set_cursor_position((inner.x + (buf.col - off) as u16, inner.y));
}

fn render_suggestions(
    f: &mut Frame,
    area: Rect,
    sugg: &[Suggestion],
    sel: Option<usize>,
    mark: Option<f64>,
) {
    if sugg.is_empty() {
        return;
    }
    let input = centered(area, 72, 3);
    let top = input.y + input.height;
    let avail = (area.y + area.height).saturating_sub(top);
    if avail < 3 {
        return;
    }
    let rect = Rect {
        x: input.x,
        y: top,
        width: input.width,
        height: ((sugg.len() + 2) as u16).min(avail),
    };
    f.render_widget(Clear, rect);
    let items: Vec<ListItem> = sugg
        .iter()
        .enumerate()
        .map(|(i, s)| {
            let marks = s.marks.iter().map(|m| num(*m)).collect::<Vec<_>>().join(", ");
            let line = Line::from(vec![
                Span::styled(if s.same_mark { "✓ " } else { "  " }, Style::new().fg(Color::Green)),
                Span::raw(s.text.clone()),
                Span::styled(format!("   ×{} · {}", s.count, marks), Style::new().fg(Color::DarkGray)),
            ]);
            let item = ListItem::new(line);
            if sel == Some(i) { item.style(Style::new().add_modifier(Modifier::REVERSED)) } else { item }
        })
        .collect();
    let title = match mark {
        Some(m) => format!(" Previous comments (✓ = given with mark {}) · Tab fill · ↑↓ pick ", num(m)),
        None => " Previous comments · Tab fill · ↑↓ pick ".to_string(),
    };
    f.render_widget(List::new(items).block(Block::bordered().title(title)), rect);
}

fn render_name_matches(f: &mut Frame, area: Rect, names: &[String], sel: Option<usize>) {
    if names.is_empty() {
        return;
    }
    let input = centered(area, 72, 3);
    let top = input.y + input.height;
    let avail = (area.y + area.height).saturating_sub(top);
    if avail < 3 {
        return;
    }
    let rect = Rect {
        x: input.x,
        y: top,
        width: input.width,
        height: ((names.len() + 2) as u16).min(avail),
    };
    f.render_widget(Clear, rect);
    let items: Vec<ListItem> = names
        .iter()
        .enumerate()
        .map(|(i, n)| {
            let item = ListItem::new(n.clone());
            if sel == Some(i) || (sel.is_none() && i == 0) {
                item.style(Style::new().add_modifier(Modifier::REVERSED))
            } else {
                item
            }
        })
        .collect();
    f.render_widget(List::new(items).block(Block::bordered().title(" Matches — Enter to jump ")), rect);
}

fn render_bulk(f: &mut Frame, area: Rect, rows: &[GradeRow], buf: &TextBuf, error: &Option<String>) {
    let rect = centered(area, area.width.saturating_sub(2), area.height.saturating_sub(2));
    f.render_widget(Clear, rect);
    let block = Block::bordered().title(" Bulk edit — one row per line:  <score> # <comment>  (deductions are negative) ");
    let inner = block.inner(rect);
    f.render_widget(block, rect);
    let [body, foot] = Layout::vertical([Constraint::Min(1), Constraint::Length(2)]).areas(inner);

    let labels: Vec<String> = rows
        .iter()
        .map(|r| format!("{}{} [{}]", if r.malus_only() { "− " } else { "" }, r.name, r.range()))
        .collect();
    let gw = labels.iter().map(|l| l.chars().count()).max().unwrap_or(0);
    let h = body.height as usize;
    let scroll = if h > 0 && buf.row >= h { buf.row + 1 - h } else { 0 };

    let lines: Vec<Line> = labels
        .iter()
        .zip(&buf.lines)
        .enumerate()
        .map(|(i, (label, text))| {
            let style = if i == buf.row {
                Style::new().fg(Color::Cyan).add_modifier(Modifier::BOLD)
            } else {
                Style::new().fg(Color::DarkGray)
            };
            Line::from(vec![
                Span::styled(format!("{:<gw$} │ ", label), style),
                Span::raw(text.clone()),
            ])
        })
        .collect();
    f.render_widget(Paragraph::new(lines).scroll((scroll as u16, 0)), body);

    let err = error.clone().unwrap_or_default();
    f.render_widget(
        Paragraph::new(vec![
            Line::styled(err, Style::new().fg(Color::Red)),
            Line::styled(
                "Empty score = ungraded · Ctrl+U clears the line · nothing is applied until every line is valid",
                Style::new().fg(Color::DarkGray),
            ),
        ]),
        foot,
    );

    let x = body.x + (gw + 3 + buf.col) as u16;
    let y = body.y + (buf.row - scroll) as u16;
    f.set_cursor_position((x, y));
}

// =================================================================== main ====

fn find_students(root: &Path) -> Result<Vec<PathBuf>> {
    let mut v = Vec::new();
    for e in fs::read_dir(root).with_context(|| format!("cannot read {}", root.display()))? {
        let e = e?;
        let name = e.file_name().to_string_lossy().into_owned();
        if e.path().is_dir() && !name.starts_with('.') && !name.starts_with('_') {
            v.push(e.path());
        }
    }
    Ok(v)
}

fn run(terminal: &mut DefaultTerminal, app: &mut App) -> Result<()> {
    while !app.quit {
        terminal.draw(|f| ui(f, app))?;
        if let Event::Key(key) = event::read()? {
            if key.kind == KeyEventKind::Press {
                app.on_key(key);
            }
        }
    }
    Ok(())
}

fn main() -> Result<()> {
    let args: Vec<String> = std::env::args().skip(1).collect();
    let all = args.iter().any(|a| a == "--all");
    let pos: Vec<&String> = args.iter().filter(|a| !a.starts_with("--")).collect();
    if pos.len() != 2 {
        eprintln!("Usage: grader <rubric.toml> <submissions_dir> [--all]");
        std::process::exit(2);
    }

    let text = fs::read_to_string(pos[0]).with_context(|| format!("cannot read {}", pos[0]))?;
    let rubric: Rubric = toml::from_str(&text).context("invalid rubric TOML")?;
    validate(&rubric)?;

    let root = PathBuf::from(pos[1]);
    let grades = load_grade_file(&root.join("grades.json"))?;
    let mut all_students = find_students(&root)?;

    let total = all_students.len();

    let done_students : Vec<PathBuf> = all_students.extract_if(..,|s| {
        let name = s.file_name().map(|n| n.to_string_lossy().into_owned()).unwrap_or_default();
        grades.students.get(&name).map(|g| g.completed).unwrap_or(false)
    }).collect();

    let wip_students : Vec<PathBuf> = all_students.extract_if(..,|s| {
        let name = s.file_name().map(|n| n.to_string_lossy().into_owned()).unwrap_or_default();
        grades.students.contains_key(&name)
    }).collect();

    all_students.shuffle(&mut rand::thread_rng());
    // Always have dones tudents in the front, followed by work in progress students
    let students : Vec<PathBuf> = vec![if all {done_students} else {vec![]} ,wip_students, all_students].into_iter().flatten().collect();

    println!(
        "{} student folder(s), {} to grade{}",
        total,
        students.len(),
        if all { "" } else { " (use --all to include graded / non-gradeable ones)" }
    );
    if students.is_empty() {
        println!("Nothing to grade.");
        return Ok(());
    }

    let mut app = App::new(rubric, students, root.clone(), grades);
    app.load_student();

    let mut terminal = ratatui::init();
    let result = run(&mut terminal, &mut app);
    ratatui::restore();
    result?;

    println!(
        "Finished {} of {} student(s) this session. Results are in {}",
        app.finished,
        app.queue.len(),
        root.join("grades.json").display()
    );
    Ok(())
}
