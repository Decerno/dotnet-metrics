/// What a node of a syntax tree does, as its front end reads it, and what that
/// means to the term being built. docs/effects-design.md has the reasons.
module DotnetMetrics.Acts

/// What the code around an expression does with its value, or with its place.
type Use =
    /// It computes with it.
    | Computed
    /// It calls it, or takes an element of it.
    | Called
    /// It keeps it, or hands it on, as a method that may be called later.
    | HandedOn
    /// It gives the place a new value.
    | Assigned
    /// It changes the object the place holds.
    | Changed
    /// It only names it, as nameof does.
    | Mentioned

/// What a name that is no local of the body stands for.
type Outside =
    /// This, Me, or the type or module around the code.
    | Instance
    /// A field, property or event of the instance's.
    | Member of name: string
    /// A method, or a name that may be one.
    | Method of name: string
    /// Another type or a namespace, by its full name, or a static member, by its type's.
    | Foreign of fullName: string

type Meaning =
    /// The local whose leaf starts at an offset.
    | LocalAt of start: int
    /// The local of a name in sight at the node, which needs no leaf of its own.
    | LocalNamed of name: string
    /// The latest node, a leaf that reads as a local but stands for something else.
    | NoLocal of Outside
    /// A value the language keeps without a name, as a With's target, by where it starts.
    | Unnamed of start: int
    | Outside of Outside

type Callee =
    /// A method of an operand's: it may change what it is handed.
    | OfOperand
    /// A method of the instance's, a delegate, or one not known: it may change the instance too.
    | OfInstance

/// One thing a node's own code does, apart from its children's.
type Act =
    | Names of Meaning * Use
    | Assumes of Assumption
    | Calls of Callee
    /// It runs code no call shows: an enumerator, a Dispose, a lock, a query's operators.
    | Runs
    /// Other code may change the instance meanwhile, as during an await. What is awaited also Runs.
    | Suspends
    /// Its code may run later, as a lambda's or a query's.
    | Defers
    /// It leaves by return, goto and the like.
    | Jumps
    | Throws
    /// It throws again what the catch around it caught.
    | Rethrows
    /// A check of the language's may throw here.
    | Checks
    /// A jump may land here.
    | Lands
    /// Nothing under it is run, as under nameof.
    | Quotes
    /// Syntax the front end doesn't know.
    | Unknown

/// Which of its children's exits a node holds back. Its own always leave it.
type Boundary =
    | Open
    /// A bare throw, as a catch does.
    | Catch
    /// Every exit: its code runs later.
    | Function

type Reading = { Acts: Act list; Boundary: Boundary }

let private name (b: Terms.Builder) meaning (used: Use) =
    let local place =
        match used with
        | Assigned -> b.Tell (Access.Rebinds, place)
        | Changed -> b.Tell (Access.Mutates, place)
        | Computed | Called | HandedOn | Mentioned -> ()
    let targetOf outside =
        match outside with
        | Instance -> Terms.Instance
        | Member name
        | Method name
        | Foreign name -> Terms.Outside (Terms.label name)
    let changesInstance () = b.Tell (Access.Mutates, Terms.Instance)
    let handsOn outside =
        match outside, used with
        | Method _, HandedOn ->
            b.RunsLater ()
            changesInstance ()
        | (Instance | Member _ | Method _ | Foreign _), _ -> ()
    match meaning, used with
    | _, Mentioned -> ()
    | LocalAt start, _ -> local (Terms.LocalAt start)
    | LocalNamed name, _ ->
        let place = Terms.LocalNamed (Terms.label (Terms.localText name))
        b.Tell (Access.Reads, place)
        local place
    | NoLocal outside, _ ->
        let leaf = b.Latest
        b.NamesMember (leaf, targetOf outside)
        local (Terms.LocalAt (b.StartOf leaf))
        handsOn outside
    | Unnamed start, _ ->
        let place = Terms.Outside (Terms.label $"With {start}")
        b.Tell (Access.Reads, place)
        if used = Assigned || used = Changed then b.Tell (Access.Mutates, place)
    | Outside outside, _ ->
        let place = targetOf outside
        b.Tell (Access.Reads, place)
        match used with
        | Assigned ->
            changesInstance ()
            b.Tell (Access.Mutates, place)
        | Changed -> b.Tell (Access.Mutates, place)
        | Computed | Called | HandedOn | Mentioned -> ()
        handsOn outside

/// What an act comes to, for the builder to be told.
type private Consequence =
    { Place: (Meaning * Use) option
      /// What it says of the code the node runs, if it does.
      Conduct: Conduct option
      Exits: Exits
      ChangesInstance: bool
      RunsLater: bool }

let private consequenceOf act =
    let nothing = { Place = None; Conduct = None; Exits = Exits.None; ChangesInstance = false; RunsLater = false }
    let unseen = { nothing with Conduct = Some Unseen; Exits = Exits.MayThrow }
    match act with
    | Names (meaning, used) -> { nothing with Place = Some (meaning, used) }
    | Assumes a -> { nothing with Conduct = Some (Assumed a) }
    | Calls OfOperand
    | Runs -> unseen
    | Calls OfInstance
    | Unknown -> { unseen with ChangesInstance = true }
    | Suspends -> { nothing with ChangesInstance = true }
    | Defers -> { nothing with RunsLater = true }
    | Quotes -> { nothing with Conduct = Some Naming }
    | Jumps -> { nothing with Exits = Exits.Leaves }
    | Throws -> { nothing with Exits = Exits.Throws }
    | Rethrows -> { nothing with Exits = Exits.Throws ||| Exits.Rethrows }
    | Checks -> { nothing with Exits = Exits.MayThrow }
    | Lands -> { nothing with Exits = Exits.Entered }

let private heldBack boundary =
    match boundary with
    | Open -> Exits.None
    | Catch -> Exits.Rethrows
    | Function -> Exits.Leaves ||| Exits.Throws ||| Exits.Rethrows ||| Exits.MayThrow ||| Exits.Entered

/// Tells a builder what its latest node does, around the building of the
/// node's children: what they may exit by is known only once they are in.
let tell (b: Terms.Builder) (node: Reading) (children: unit -> unit) =
    let consequences = node.Acts |> List.map consequenceOf
    // of several, unseen code says the most
    match consequences |> List.choose _.Conduct with
    | [] -> ()
    | conducts -> b.Conduct (if List.contains Unseen conducts then Unseen else conducts.Head)
    for c in consequences do
        c.Place |> Option.iter (fun (meaning, used) -> name b meaning used)
        if c.ChangesInstance then b.Tell (Access.Mutates, Terms.Instance)
        if c.RunsLater then b.RunsLater ()
    children ()
    b.Contain (heldBack node.Boundary)
    for c in consequences do b.Exit c.Exits
