// A model of forge-guard: editing a post in Forge while it changes upstream.
//
// Versions of the post are numbers.  The draft started from the version that Forge's database had then, which is what
// the user saw.  A submit that overwrites a later version without the user answering y loses an update.
module forge_guard {
  type Draft = { saved: bool, alive: bool }

  // The post on GitHub, and its copy in Forge's database
  var upstream: int
  var db: int
  var nextVersion: int

  // The draft: its file and its buffer
  var draft: Draft
  // The versions that the text of the draft's buffer and of its file started from, ghosts that the package cannot see
  var startedFrom: int
  var fileFrom: int
  // What forge-guard compares against: the base in the buffer, and the one kept in `forge-guard-directory'
  var bufferBase: int
  var savedBase: int

  var lostUpdate: bool

  pure val NONE = -1

  action init = all {
    upstream' = 0,
    db' = 0,
    nextVersion' = 1,
    draft' = { saved: false, alive: false },
    startedFrom' = NONE,
    fileFrom' = NONE,
    bufferBase' = NONE,
    savedBase' = NONE,
    lostUpdate' = false,
  }

  action unchangedDraft = all {
    draft' = draft, startedFrom' = startedFrom, fileFrom' = fileFrom, bufferBase' = bufferBase, savedBase' = savedBase,
  }

  // Someone edits the post in the browser
  action browserEdit = all {
    upstream' = nextVersion,
    nextVersion' = nextVersion + 1,
    db' = db,
    unchangedDraft,
    lostUpdate' = lostUpdate,
  }

  // Forge pulls the post, as opening it or gr does
  action pull = all {
    db' = upstream,
    upstream' = upstream, nextVersion' = nextVersion,
    unchangedDraft,
    lostUpdate' = lostUpdate,
  }

  // C-c C-e on a post without a draft, or discarding one: a new draft of what the database has, whose file and kept
  // base keep the old draft's until it is saved
  action startFresh = all {
    not(draft.alive),
    draft' = draft.with("alive", true),
    startedFrom' = db,
    fileFrom' = fileFrom,
    bufferBase' = db,
    savedBase' = savedBase,
    upstream' = upstream, db' = db, nextVersion' = nextVersion,
    lostUpdate' = lostUpdate,
  }

  // C-c C-e on a saved draft whose buffer is gone, answering resume: the kept base, if any, else the database's
  action resume = all {
    not(draft.alive),
    draft.saved,
    draft' = { saved: true, alive: true },
    startedFrom' = fileFrom,
    fileFrom' = fileFrom,
    bufferBase' = if (savedBase != NONE) savedBase else db,
    savedBase' = savedBase,
    upstream' = upstream, db' = db, nextVersion' = nextVersion,
    lostUpdate' = lostUpdate,
  }

  action save = all {
    draft.alive,
    draft' = draft.with("saved", true),
    startedFrom' = startedFrom, fileFrom' = startedFrom, bufferBase' = bufferBase, savedBase' = bufferBase,
    upstream' = upstream, db' = db, nextVersion' = nextVersion,
    lostUpdate' = lostUpdate,
  }

  // Emacs exits: the buffer and its base go, the file and the kept base stay
  action restart = all {
    draft.alive,
    draft' = draft.with("alive", false),
    bufferBase' = NONE,
    startedFrom' = NONE,
    fileFrom' = fileFrom,
    // The buffer of a draft that was never saved goes with its kept base
    savedBase' = if (draft.saved) savedBase else NONE,
    upstream' = upstream, db' = db, nextVersion' = nextVersion,
    lostUpdate' = lostUpdate,
  }

  // The user merges the upstream change into the draft, as after declining
  action merge = all {
    draft.alive,
    startedFrom' = upstream,
    draft' = draft, fileFrom' = fileFrom, bufferBase' = bufferBase, savedBase' = savedBase,
    upstream' = upstream, db' = db, nextVersion' = nextVersion,
    lostUpdate' = lostUpdate,
  }

  // Sending the draft overwrites the post, and the draft goes
  action write(confirmed: bool): bool = all {
    upstream' = nextVersion,
    nextVersion' = nextVersion + 1,
    db' = db,
    draft' = { saved: false, alive: false },
    startedFrom' = NONE, fileFrom' = NONE, bufferBase' = NONE, savedBase' = NONE,
    lostUpdate' = (lostUpdate or (not(confirmed) and upstream != startedFrom)),
  }

  // C-c C-c: fetch the post, and ask when it differs from the base
  action submit = all {
    draft.alive,
    if (upstream == bufferBase) write(false)
    else any {
      write(true),
      // Declined: nothing changes
      all { upstream' = upstream, db' = db, nextVersion' = nextVersion, unchangedDraft, lostUpdate' = lostUpdate },
    }
  }

  action step = any { browserEdit, pull, startFresh, resume, save, restart, merge, submit }

  // No submit overwrites a version that the user had not seen without their y
  val noLostUpdate = not(lostUpdate)
}
