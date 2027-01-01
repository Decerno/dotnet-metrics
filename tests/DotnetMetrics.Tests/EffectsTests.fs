/// What statements do to the places they reach, as terms record it, and
/// when one can move ahead of others.
module DotnetMetrics.Tests.EffectsTests

open Fuchu
open FsCheck
open DotnetMetrics
open DotnetMetrics.Tests.Support

let private local name = Terms.label (Terms.localText name)

let private outer name = Outer (Terms.label name)

let private effects (reads: Ref list) (rebinds: Ref list) (mutates: Ref list) =
    { Effects.none with Reads = Array.ofList reads; Rebinds = Array.ofList rebinds; Mutates = Array.ofList mutates }

/// Places of every kind, two of each but This, so that some overlap and some don't.
let private places = [ Bound 1; Bound 2; Free (local "x"); Free (local "y"); This; outer "Total"; outer "Count" ]

let private someOf (xs: 'a list) = Gen.subListOf xs |> Gen.map Array.ofList

/// What a statement may do, as any front end could tell it.
let private anyEffects =
    gen {
        let! reads = someOf places
        let! declares = someOf [ Bound 1; Bound 2 ]
        let! rebinds = someOf places
        let! mutates = someOf places
        let! exits = Gen.elements [ Exits.None; Exits.None; Exits.None; Exits.Leaves; Exits.Throws; Exits.Rethrows; Exits.MayThrow; Exits.Leaves ||| Exits.MayThrow ]
        return { Reads = reads; Declares = declares; Rebinds = rebinds; Mutates = mutates; Exits = exits }
    }

/// What two statements do together.
let private union (a: Effects) (b: Effects) =
    { Reads = Array.append a.Reads b.Reads
      Declares = Array.append a.Declares b.Declares
      Rebinds = Array.append a.Rebinds b.Rebinds
      Mutates = Array.append a.Mutates b.Mutates
      Exits = a.Exits ||| b.Exits }

/// A term of a scope holding the binder x, an inner scope binding x again, and uses of x around it.
let private shadowing () =
    let b = Terms.Builder ()
    let leaf start flags = b.Finish (b.Add (ValueSome { OffsetSpan.Offset = start; OffsetSpan.Length = 1 }), local "x", 0, flags)
    let top = b.Add (ValueSome { OffsetSpan.Offset = 0; OffsetSpan.Length = 100 })
    leaf 0 TermFlags.Local
    let scope = b.Add (ValueSome { OffsetSpan.Offset = 10; OffsetSpan.Length = 50 })
    leaf 10 (TermFlags.Local ||| TermFlags.Binder)
    leaf 20 TermFlags.Local
    let inner = b.Add (ValueSome { OffsetSpan.Offset = 30; OffsetSpan.Length = 20 })
    leaf 30 (TermFlags.Local ||| TermFlags.Binder)
    leaf 40 TermFlags.Local
    b.Finish (inner, Terms.label "Inner", 2, TermFlags.Scope)
    leaf 55 TermFlags.Local
    b.Finish (scope, Terms.label "Outer", 4, TermFlags.Scope)
    leaf 70 TermFlags.Local
    b.Finish (top, Terms.label "Top", 3, TermFlags.None)
    b.Term

/// Where each local leaf of a term reads, by where it starts.
let private readsOf (t: Term) =
    [ for touch in t.Touches do
          if touch.Access = Access.Reads then t.Starts[touch.Node], touch.Ref ]

/// A definition's term, and what each statement of its first block does.
let private statementsWith resolved path source name =
    let t = (Core.analyzeSourceWith Syntax.testAttributes resolved path source |> unitNamed name).Term.Value
    let ends = Terms.ends t
    let kids k = [ let mutable c = k + 1 in for _ in 1 .. t.Children[k] do yield c; c <- ends[c] ]
    /// The statements of a block, or of a chain, each of whose nodes ends with the rest of it.
    let rec statements k =
        match t.Statements with
        | Listed -> kids k
        | Chained when t.Flags[k].HasFlag TermFlags.Sequence ->
            let parts = kids k
            List.take (parts.Length - 1) parts @ statements (List.last parts)
        | Chained -> [ k ]
    t, [ for k in statements (t.Flags |> Array.findIndex (fun f -> f.HasFlag TermFlags.Sequence)) -> Terms.effects t ends k ]

let private statementsIn path source name = statementsWith Resolved.none path source name

/// What each statement of a definition's first block does, as words: each
/// local a body declares by its name and which binder of that name it is,
/// as x#2, this as this, and any other name as itself.
let private described path source name =
    let t, effects = statementsIn path source name
    let text label = let s = Terms.labelText label in if s.StartsWith "Local " then s.Substring 6 else s
    let binders = t.Starts |> Array.indexed |> Array.filter (fun (i, _) -> t.Flags[i].HasFlag TermFlags.Binder)
    let named (r: Ref) =
        match r with
        | Bound start ->
            let i = binders |> Array.findIndex (fun (_, s) -> s = start)
            let label = t.Labels[fst binders[i]]
            let nth = binders[.. i] |> Array.filter (fun (j, _) -> t.Labels[j] = label) |> Array.length
            $"{text label}#{nth}"
        | Free label -> text label
        | This -> "this"
        | Outer label -> text label
    [ for e in effects do
          let words verb (refs: Ref array) = if refs.Length = 0 then [] else [ verb + " " + String.concat " " (refs |> Array.map named |> Array.sort) ]
          let exits = if e.Exits = Exits.None then [] else [ $"exits {e.Exits}" ]
          yield String.concat "; " (words "reads" e.Reads @ words "declares" e.Declares @ words "rebinds" e.Rebinds @ words "mutates" e.Mutates @ exits) ]

/// What each statement of a C# method M does.
let private csStatements parameters (statements: string list) =
    described "A.cs" ("class A\n{\n    void M(" + parameters + ")\n    {\n" + String.concat "" [ for s in statements -> $"        {s}\n" ] + "    }\n}\n") "M"

/// An async C# method M of a class with fields, its body these statements.
let private csMethod parameters (statements: string list) =
    "A.cs",
    "class A\n{\n    object Total;\n    List<int> _items;\n    async Task M(" + parameters + ")\n    {\n"
    + String.concat "" [ for s in statements -> $"        {s}\n" ] + "    }\n}\n"

/// Can statement i of the body move ahead of statement j, or j of i?
let commuteWith resolved (path, source) name i j =
    let _, effects = statementsWith resolved path source name
    Effects.commutes effects[i] (effects[j]), Effects.commutes effects[j] (effects[i])

let private commuteIn file name i j = commuteWith Resolved.none file name i j

/// A test that statements i and j of a body never trade places.
let private apart label (file: string * string) name i j =
    test label {
        let ahead, behind = commuteIn file name i j
        Check.isFalse ahead $"{snd file}: statement {i} ahead of {j}"
        Check.isFalse behind $"{snd file}: statement {j} ahead of {i}"
    }

/// Unseen code that may change what the statement after it reads.
let private csGaps =
    let pair label (first: string) (reader: string) = apart $"C#: {label}" (csMethod "Order o, List<int> items, Log log, Task pending, Reader reader, object gate, Point point, (int, int) pair, Shape shape, int seed" [ first; reader ]) "M" 0 1
    [ pair "a receiver's method may change what it is handed" "log.Write(items);" "var n = items.Count;"
      pair "a method may change what it is handed through a member" "Save(o.Lines);" "var n = o.Lines.Count;"
      pair "a constructor may change what it is handed" "var a = new Audit(items);" "var n = items.Count;"
      pair "an await may change the task it awaits" "await pending;" "var done = pending.IsCompleted;"
      pair "a foreach's enumerator may change what it enumerates" "foreach (var x in items) { }" "var n = items.Count;"
      pair "a using's Dispose may change its resource" "using (reader) { }" "var closed = reader.IsClosed;"
      pair "a lock may change what it locks" "lock (gate) { }" "var same = gate == o;"
      pair "a query's operators may change their source" "var q = from x in items select x;" "var n = items.Count;"
      pair "a collection expression's spread may change what it spreads" "List<int> c = [.. items];" "var n = items.Count;"
      pair "a deconstruction's Deconstruct may change what it takes apart" "var (a, b) = point;" "var x = point.X;"
      pair "a positional pattern's Deconstruct may change what it matches" "if (shape is Point(var x, var y)) { }" "var s = shape.Name;"
      pair "a with expression's copy may change what it copies" "var p = point with { X = 1 };" "var x = point.X;"
      pair "an event raised by ?. may change what its handlers are handed" "Changed?.Invoke(this, items);" "var n = items.Count;"
      pair "a call may throw, so a write moves past it no more" "items.Add(seed);" "o.Total = 1;"
      apart "C#: a delegate may run a lambda's writes" (csMethod "Order o" [ "var count = 0;"; "Action bump = () => count++;"; "bump();"; "var c = count;" ]) "M" 2 3
      apart "C#: a local function may write what it captures" (csMethod "Order o" [ "var count = 0;"; "Bump();"; "var c = count;"; "void Bump() => count++;" ]) "M" 1 2 ]

/// Statements that never trade places, though what parts them isn't plain to see.
let private csApart =
    let parameters = "Order o, Order p, List<int> items, int seed, Runner runner, bool flag, object x, Point point, int k"
    let at i j label statements = apart $"C#: {label}" (csMethod parameters statements) "M" i j
    let pair = at 0 1
    [ // writes through more than a path
      pair "a cast's member is written" [ "((Order)x).Total = 1;"; "var n = ((Order)x).Total;" ]
      pair "an as cast's member is written" [ "(x as Order).Total = 1;"; "var n = (x as Order).Total;" ]
      pair "either branch's member is written" [ "(flag ? o : p).Total = 1;"; "var n = p.Total;" ]
      pair "either side of a ??'s member is written" [ "(o ?? p).Total++;"; "var n = p.Total;" ]
      pair "any arm's member is written" [ "(k switch { 1 => o, _ => p }).Total = 1;"; "var n = p.Total;" ]
      pair "either ref is written" [ "(flag ? ref seed : ref k) = 1;"; "var n = k;" ]
      pair "an assigned value's member is written" [ "(o = p).Total = 1;"; "var n = p.Total;" ]
      pair "a member past ?. and parentheses is written" [ "(o?.Inner).Total = 1;"; "var n = o.Inner.Total;" ]
      pair "a member of an array's element is written" [ "(new[] { o, p })[0].Total = 1;"; "var n = p.Total;" ]
      pair "a cast's member is written in a deconstruction" [ "(((Order)x).Total, seed) = (1, 2);"; "var n = ((Order)x).Total;" ]
      at 1 2 "what a pointer refers to is written" [ "int* q = null;"; "*q = 1;"; "var n = *q;" ]
      pair "what a worked out address refers to is written" [ "*(q + 1) = 1;"; "var n = q[1];" ]
      pair "a member of an anonymous object's member is written" [ "new { A = o }.A.Total = 1;"; "var n = o.Total;" ]
      pair "a member through an address is written" [ "(&point)->X = 1;"; "var n = point.X;" ]
      pair "a generic type's static member is written" [ "Cache<int>.Count = 1;"; "var n = Cache<int>.Count;" ]
      pair "a member is written from the root namespace" [ "global::Cfg.Count = 1;"; "var n = global::Cfg.Count;" ]
      pair "the type's own static member is written by its name" [ "A.Total = 1;"; "var n = Total;" ]
      // declarations that can't move
      pair "an out variable of an if that returns" [ "if (!int.TryParse(k, out var v)) return;"; "var n = v;" ]
      pair "a pattern's variable of an if that returns" [ "if (x is not Order ord) return;"; "var n = ord.Total;" ]
      pair "a constant" [ "const int z = 3;"; "var n = z;" ]
      pair "a using's variable" [ "using var r = runner;"; "var n = r.Count;" ]
      pair "a ref local" [ "ref var r = ref items.X;"; "var n = r;" ]
      pair "a local that a local function captures" [ "var c = 0;"; "var n = c;"; "void B() => c++;" ]
      // code that runs later
      at 1 2 "a delegate runs a lambda's calls" [ "Action a = () => items.Add(1);"; "a();"; "var n = items.Count;" ]
      at 1 2 "a handler runs a lambda's calls" [ "runner.Done += () => items.Add(1);"; "runner.Run();"; "var n = items.Count;" ]
      at 1 2 "a delegate reads what its lambda does" [ "Func<int> a = () => seed + 1;"; "var z = a();"; "seed = 2;" ]
      at 2 3 "a query's code runs where it is enumerated" [ "var c = 0;"; "var q = from i in items select (c = i);"; "q.ToList();"; "var n = c;" ]
      at 1 2 "a query's calls run where it is enumerated" [ "var q = from i in items where o.Take(i) select i;"; "q.ToList();"; "var n = o.Total;" ]
      // code that reaches this
      pair "a method handed on changes this" [ "items.ForEach(Add);"; "var n = Total;" ]
      pair "a method handed on through this changes it" [ "items.ForEach(this.Add);"; "var n = Total;" ]
      pair "a generic method handed on changes this" [ "runner.Run(Go<int>);"; "var n = Total;" ]
      at 1 2 "a method that handles an event changes this" [ "runner.Done += Add;"; "runner.Run();"; "var n = Total;" ]
      pair "a local function handed on changes this" [ "items.ForEach(Bump);"; "var n = Total;"; "void Bump(int i) { Total = i; }" ]
      at 1 2 "a generic method handed on through this changes it" [ "runner.Done += this.Go<int>;"; "runner.Run();"; "var n = Total;" ]
      at 1 2 "a base's method handed on changes this" [ "runner.Done += base.Go;"; "runner.Run();"; "var n = Total;" ]
      at 1 2 "a base's generic method handed on changes this" [ "runner.Done += base.Go<int>;"; "runner.Run();"; "var n = Total;" ]
      at 1 2 "a method handed on through a cast of this changes it" [ "runner.Done += ((IRunner)this).Go;"; "runner.Run();"; "var n = Total;" ]
      at 1 2 "a delegate may hand on what its lambda captures" [ "Func<Order> get = () => o;"; "get().Total = 1;"; "var n = o.Total;" ]
      at 1 2 "a delegate may hand on a field its lambda reads" [ "Func<Order> get = () => { return _order; };"; "get().Total = 1;"; "var n = _order.Total;" ]
      pair "whoever enumerates may change this" [ "yield return 1;"; "var n = Total;" ]
      pair "whoever enumerates may change what is yielded" [ "yield return items;"; "var n = items.Count;" ]
      pair "others may change this during an await" [ "await Task.Yield();"; "var n = Total;" ]
      at 1 2 "a method added to a delegate changes this" [ "runner.H = runner.H + Add;"; "runner.Run();"; "var n = Total;" ]
      pair "a method handed on with ! changes this" [ "items.ForEach(Add!);"; "var n = Total;" ]
      at 1 2 "a method handed on changes this, though a local elsewhere has its name" [ "{ int Add = 0; }"; "items.ForEach(Add);"; "var n = Total;" ]
      pair "a delegate's DynamicInvoke may change this" [ "Changed.DynamicInvoke(1);"; "var n = Total;" ]
      pair "a delegate's Invoke may change this" [ "Changed.Invoke(1);"; "var n = Total;" ]
      pair "an event's Invoke may change this" [ "Changed?.Invoke(1);"; "var n = Total;" ]
      pair "a catch that rethrows may exit" [ "try { var z = o.Total; } catch { throw; }"; "seed = 1;" ]
      // names
      pair "a local declared with an @ is read" [ "var @event = o;"; "var n = @event.X;" ]
      pair "an out variable declared with an @ is read" [ "o.Get(out var @params);"; "var n = @params.X;" ]
      pair "a local declared with an @ is written" [ "var @new = 1;"; "@new++;" ]
      at 1 2 "a field named as a local of another block" [ "{ int Total = 0; }"; "Total = 2;"; "var n = this.Total;" ]
      at 1 2 "a field named as a lambda's parameter" [ "items.ForEach(Total => {});"; "Total = 2;"; "var n = this.Total;" ]
      // jumps and exceptions
      pair "a goto may run a label's statement again" [ "seed++;"; "again: k++;" ]
      pair "a switch expression may throw where no arm fits" [ "var n = k switch { 1 => 2 };"; "seed = 1;" ]
      pair "checked code may throw" [ "var z = checked(seed + k);"; "o.Total = 1;" ]
      pair "an array's size may be negative" [ "var z = new int[k];"; "seed = 1;" ]
      pair "a nested deconstruction may change what it takes apart" [ "(seed, (k, flag)) = (1, point);"; "var n = point.X;" ] ]

/// An F# file whose function m has these parameters and lines.
let private fsMethod parameters (lines: string list) =
    "A.fs",
    "module Shop\nlet mutable total = 0\nlet items = ResizeArray<int> ()\nlet bump () = total <- total + 1\nlet bumpBy n = total <- total + n\nlet bumpAll (ns: int list) = total <- total + ns.Length\nmodule State =\n    let mutable count = 0\n    let step () = count <- count + 1\n"
    + $"let m {parameters} =\n" + String.concat "" [ for l in lines -> $"    {l}\n" ]

/// What each statement of an F# function does, as words.
let private fsStatements parameters lines =
    let path, source = fsMethod parameters lines
    described path source "m"

/// F# statements that never trade places.
let private fsApart =
    let at i j label lines = apart $"F#: {label}" (fsMethod "(o: Order) (p: Order) (xs: List<int>) (seed: int) (log: Log) f flag" lines) "m" i j
    let pair = at 0 1
    [ // writes
      pair "a receiver's method may change what it is handed" [ "log.Write xs"; "let n = xs.Count"; "n" ]
      pair "a function may change what it is handed" [ "save o"; "let n = o.Total"; "n" ]
      pair "a function piped into may change what it is handed" [ "o |> save"; "let n = o.Total"; "n" ]
      pair "a function applied by <| may change what it is handed" [ "save <| o"; "let n = o.Total"; "n" ]
      pair "a member set is a write" [ "o.Total <- 1"; "let n = o.Total"; "n" ]
      pair "a member's member set is a write" [ "o.Inner.Total <- 1"; "let n = o.Inner.Total"; "n" ]
      pair "a cast's member set is a write" [ "(o :?> Sub).Total <- 1"; "let n = o.Total"; "n" ]
      pair "either branch's member set is a write" [ "(if flag then o else p).Total <- 1"; "let n = p.Total"; "n" ]
      pair "an element set is a write" [ "xs[0] <- 1"; "let n = xs[0]"; "n" ]
      pair "an element set by .[] is a write" [ "xs.[0] <- 1"; "let n = xs.[0]"; "n" ]
      pair "an element's member set is a write" [ "xs[0].Total <- 1"; "let n = xs[0].Total"; "n" ]
      pair "an indexed property set is a write" [ "o.Item(1) <- 2"; "let n = o.Item(1)"; "n" ]
      at 1 2 "a ref cell assigned by := is written" [ "let r = ref 0"; "r := 1"; "let n = r.Value"; "n" ]
      at 1 2 "a mutable local assigned is written" [ "let mutable c = 0"; "c <- 1"; "let n = c"; "n" ]
      at 1 2 "a local passed by address is written" [ "let mutable c = 0"; "read &c"; "let n = c"; "n" ]
      // names
      at 2 3 "a value's own name in it is the earlier one" [ "let mutable c = 0"; "c <- 1"; "c <- 2"; "let c = c + 1"; "c" ]
      at 1 2 "a loop's collection is named outside the loop" [ "let mutable c = xs"; "c <- [ 1 ]"; "for c in c do printfn \"%d\" c"; "()" ]
      pair "a capitalized local" [ "let X = seed"; "let n = X"; "n" ]
      pair "a capitalized local of a tuple" [ "let (X, y) = pair"; "let n = X"; "n" ]
      at 1 2 "a module's value named as a local of another scope" [ "(let total = 1 in printfn \"%d\" total)"; "total <- 2"; "let n = total"; "n" ]
      pair "a value that hides a parameter used before it" [ "let before = o.Total"; "let o = p"; "before + o.Total" ]
      pair "a value that hides a parameter written before it" [ "o.Total <- 5"; "let o = p"; "o.Total" ]
      pair "a value that hides another" [ "let x = 1"; "let x = 2"; "x" ]
      pair "a value that hides one a local function uses" [ "let g () = seed"; "let seed = 2"; "g () + seed" ]
      pair "a value that hides the module's" [ "let n = total"; "let total = 6"; "n + total" ]
      pair "a value that hides a function" [ "let n = not flag"; "let not = 5"; "not" ]
      pair "a use that hides a parameter" [ "let n = o"; "use o = p"; "n" ]
      at 0 2 "a member's parameter named as one around it" [ "let n = o.Total"; "let d = { new I with member _.F o = 1 }"; "o.Total <- 5"; "n" ]
      // the module
      pair "a function may change its module's values" [ "bump ()"; "let n = total"; "n" ]
      pair "a module's function may change its values" [ "State.step ()"; "let n = State.count"; "n" ]
      pair "a module's value is one place however it is reached" [ "State.count <- 1"; "let n = Shop.State.count"; "n" ]
      pair "a module's value assigned" [ "total <- 1"; "let n = Shop.total"; "n" ]
      pair "a function handed on may change its module's values" [ "List.iter (ignore >> bump) xs"; "let n = total"; "n" ]
      at 1 2 "a function kept by an event may change its module's values" [ "o.Done.Add bump"; "o.Finish ()"; "let n = total"; "n" ]
      at 1 2 "a qualified function kept by an event may change its module's values" [ "o.Done.Add State.step"; "o.Finish ()"; "let n = State.count"; "n" ]
      pair "a parameter that is a function may change the module's values" [ "f ()"; "let n = total"; "n" ]
      // code that runs later
      at 1 2 "a lambda's writes run when it is called" [ "log.Done.Add (fun () -> o.Total <- 1)"; "log.Finish ()"; "let n = o.Total"; "n" ]
      at 1 2 "a local function writes what it captures" [ "let add x = o.Total <- x"; "add 1"; "let n = o.Total"; "n" ]
      pair "a local function is declared before it is called" [ "let add x = o.Total <- x"; "add 1"; "()" ]
      at 1 2 "a local function handed on writes what it captures" [ "let add x = o.Total <- x"; "List.iter add xs"; "let n = o.Total"; "n" ]
      at 1 2 "a function that keeps an argument changes it when called" [ "let add = addTo o"; "add 1"; "let n = o.Total"; "n" ]
      at 1 2 "either function that keeps an argument changes it when called" [ "let add = if flag then addTo o else takeFrom o"; "add 1"; "let n = o.Total"; "n" ]
      at 1 2 "a matched function that keeps an argument changes it when called" [ "let add = match seed with 0 -> addTo o | _ -> takeFrom o"; "add 1"; "let n = o.Total"; "n" ]
      at 1 2 "a method kept as a value changes its instance when called" [ "let add = o.Add"; "add 1"; "let n = o.Total"; "n" ]
      at 1 2 "functions of a tuple change what they keep" [ "let add, take = addTo o, takeFrom o"; "add 1"; "let n = o.Total"; "n" ]
      at 2 3 "a function assigned changes what it keeps" [ "let mutable add = ignore"; "add <- addTo o"; "add 1"; "let n = o.Total"; "n" ]
      at 2 3 "a function by another name changes what it keeps" [ "let add = addTo o"; "let again = add"; "again 1"; "let n = o.Total"; "n" ]
      at 1 2 "a function that a match binds changes what it keeps" [ "let some = Some (addTo o)"; "(match some with Some add -> add 1 | None -> ())"; "let n = o.Total"; "n" ]
      at 1 2 "a function of a table changes what it keeps" [ "let adds = [ addTo o ]"; "adds[0] 1"; "let n = o.Total"; "n" ]
      at 1 2 "a function of a table read by .[] changes what it keeps" [ "let adds = [ addTo o ]"; "adds.[0] 1"; "let n = o.Total"; "n" ]
      at 1 2 "a function that a match gives changes what it keeps" [ "let add = addTo o"; "(match seed with 0 -> add | _ -> ignore) 1"; "let n = o.Total"; "n" ]
      at 1 2 "a function that a try gives changes what it keeps" [ "let add = addTo o"; "(try add with _ -> ignore) 1"; "let n = o.Total"; "n" ]
      at 1 2 "a composed function changes what it keeps" [ "let add = addTo o"; "(add >> ignore) 1"; "let n = o.Total"; "n" ]
      at 1 2 "a function given two arguments by ||> changes what it keeps" [ "let add = addBoth o"; "(1, 2) ||> add"; "let n = o.Total"; "n" ]
      at 1 2 "a prefix operator that keeps an argument changes it" [ "let (!!) = addTo o"; "!!1"; "let n = o.Total"; "n" ]
      at 1 2 "an operator applied as a function changes what it keeps" [ "let (+.) = combine o"; "let k = (+.) 1 2"; "let n = o.Total"; "k" ]
      at 1 2 "an operator that keeps an argument changes it" [ "let (+.) = combine o"; "let k = 1 +. 2"; "let n = o.Total"; "k" ]
      at 1 2 "an operator bound anew may change the module's values" [ "let (+) = combine o"; "let k = 1 + 2"; "let n = total"; "k" ]
      at 1 2 "a lambda may hand on what it captures" [ "let get = Func<Order> (fun () -> o)"; "get.Invoke().Total <- 1"; "let n = o.Total"; "n" ]
      at 1 2 "an object expression's members run later" [ "let d = { new IDisposable with member _.Dispose () = o.Total <- 1 }"; "d.Dispose ()"; "let n = o.Total"; "n" ]
      at 1 2 "a sequence runs where it is enumerated" [ "let s = seq { o.Total <- 1; yield 1 }"; "Seq.iter ignore s"; "let n = o.Total"; "n" ]
      at 1 2 "a lazy's Value runs its code" [ "let l = lazy (save o)"; "let k = l.Value"; "let n = o.Total"; "k" ]
      at 1 2 "a lazy's Value runs its code, though read further" [ "let l = lazy (string o.Total)"; "o.Total <- 500"; "let k = l.Value.Length"; "k" ]
      at 1 2 "a lazy's Value runs its code, though assigned further" [ "let l = lazy (save o; p)"; "l.Value.Total <- 3"; "let n = o.Total"; "n" ]
      at 1 2 "a lazy's Value runs its code, though its element is assigned" [ "let l = lazy (save o; xs)"; "l.Value[0] <- 3"; "let n = o.Total"; "n" ]
      at 1 2 "a Lazy pattern runs the code" [ "let l = lazy (save o; 2)"; "let k = match l with Lazy v -> v"; "let n = o.Total"; "k" ]
      at 2 3 "a local function captures a quoted name" [ "let ``my cell`` = ref 0"; "let step () = ``my cell``.Value <- 1"; "step ()"; "let n = ``my cell``.Value"; "n" ]
      at 1 2 "a lazy's Value runs its code, whatever gives it" [ "let l = lazy o.Total"; "o.Total <- 1"; "let k = [ l ].[0].Value"; "k" ]
      at 1 2 "a local function writes what it captures between strings of backticks" [ "let step () = (printf \"```\"; o.Total <- 1; printf \"```\")"; "step ()"; "let n = o.Total"; "n" ]
      // functions handed on
      at 1 2 "a function kept by an object expression may change the module's values" [ "let r = { new Runner (Callback = bump) with member _.X = 1 }"; "r.Run ()"; "let n = total"; "n" ]
      pair "a function given by name may change the module's values" [ "o.Run (callback = bump)"; "let n = total"; "n" ]
      at 1 2 "a function kept by a property may change the module's values" [ "let r = Runner (Callback = bump)"; "r.Run ()"; "let n = total"; "n" ]
      pair "a function handed on, though a later local has its name" [ "xs |> List.iter bumpBy"; "let n = total"; "let bumpBy = n"; "bumpBy" ]
      pair "a function given a list without a space" [ "let k = bumpAll[seed]"; "let n = total"; "n" ]
      pair "a function that a table holds" [ "xs[0] ()"; "let n = total"; "n" ]
      pair "a function that is matched on" [ "(match bumpBy with g -> List.iter g xs)"; "let n = total"; "n" ]
      // active patterns
      at 1 2 "an active pattern reads its arguments" [ "let mutable d = 2"; "d <- 5"; "let k = match seed with DivBy d y -> y | _ -> 0"; "k" ]
      at 1 2 "an active pattern may be given its only argument" [ "let mutable d = 2"; "d <- 5"; "let k = match seed with MultipleOf d -> 1 | _ -> 0"; "k" ]
      pair "an active pattern may be given a member alone" [ "o.Total <- 5"; "let k = match seed with Over o.Total -> 1 | _ -> 0"; "k" ]
      pair "an active pattern reads a member it is given" [ "o.Total <- 5"; "let k = match seed with DivBy o.Total y -> y | _ -> 0"; "k" ]
      pair "an active pattern reads a module's value" [ "total <- 5"; "let k = match seed with DivBy total y -> y | _ -> 0"; "k" ]
      // exits
      pair "a function may throw, so a write moves past it no more" [ "save p"; "o.Total <- 1"; "()" ]
      pair "a raise" [ "if flag then raise (Failure \"\")"; "o.Total <- 1"; "()" ]
      pair "an assert may throw" [ "assert flag"; "o.Total <- 1"; "()" ]
      pair "a match may have no case that fits" [ "(match seed with 1 -> () | 2 -> ())"; "o.Total <- 1"; "()" ]
      pair "a pattern may not fit" [ "let (Paid x) = p"; "o.Total <- 1"; "x" ]
      pair "a use disposes what it holds" [ "use r = o"; "p.Total <- 1"; "()" ]
      pair "a chain's value, which comes last" [ "save o"; "seed" ]
      pair "a chain's value that is a function" [ "save o"; "(fun () -> seed)" ]
      pair "a rethrow" [ "(try ignore o.Total with _ -> reraise ())"; "p.Total <- 1"; "()" ] ]

/// Statements i and j of a computation expression's body that never trade places.
let private fsCeApart =
    let pair label builder lines = apart $"F#: {label}" (fsMethod "(o: Order) (seed: int) x" (builder + " {" :: List.map ((+) "    ") lines @ [ "}" ])) "m" 0 1
    [ pair "an awaited value's binding" "task" [ "let! n = x"; "o.Total <- 1"; "return n" ]
      pair "values awaited together" "task" [ "let! n = x"; "and! k = x"; "return n + k" ]
      pair "an awaited value that is disposed" "task" [ "use! r = x"; "o.Total <- 1"; "return seed" ]
      pair "others may change the module during an await" "task" [ "do! x"; "let n = total"; "return n" ]
      pair "a yield" "seq" [ "yield 1"; "o.Total <- 1"; "yield 2" ]
      pair "an implicit yield" "seq" [ "seed"; "o.Total <- 1"; "seed" ]
      pair "an implicit yield of a branch" "seq" [ "if seed > 1 then seed"; "o.Total <- 1"; "seed" ] ]

/// A VB file whose Function M has these lines, in a class with fields and beside a module.
let vbMethod (lines: string list) =
    "A.vb",
    "Imports System\nImports System.Collections.Generic\nImports System.Linq\nImports System.Threading.Tasks\nImports System.Xml.Linq\nNamespace Shop\n"
    + "Module Globals\n    Public Counter As Integer\n    Sub Bump()\n        Counter += 1\n    End Sub\n    Function Mk(Of T)() As Integer\n        Counter += 1\n        Return Counter\n    End Function\nEnd Module\n"
    + "Class A\n    Inherits Base\n    Private Total As Integer\n    Private Count As Integer\n    Private _order As Order\n    Private idx As Integer\n    Private WithEvents Btn As Order\n    Private Shared Hits As Integer\n    Private Event Changed(xs As List(Of Integer))\n"
    + "    Private Sub OnDone() Handles Btn.Done\n        Total += 1\n    End Sub\n"
    + "    Private Sub Bounce()\n        Total += 1\n    End Sub\n"
    + "    Public Property Main As Order\n    Private act As Action = Sub() Total += 1\n"
    + "    Private Function Fn() As Integer\n        Total += 1\n        Return Total\n    End Function\n"
    + "    Private Shared Function HitFn() As Integer\n        Hits += 1\n        Return Hits\n    End Function\n"
    + "    Private Shared Sub Hit()\n        Hits += 1\n    End Sub\n"
    + "    Function M(o As Order, p As Order, items As List(Of Integer), seed As Integer, k As Integer, flag As Boolean, x As Object, run As Action, doc As XElement) As Integer\n"
    + String.concat "" [ for l in lines -> $"        {l}\n" ]
    + "    End Function\nEnd Class\nEnd Namespace\n"

/// VB statements i and j of a body that never trade places.
let vbApart =
    let at i j label lines = label, lines, i, j
    let pair = at 0 1
    [ // calls, which VB writes as it does a property or an element
      pair "a receiver's method may change what it is handed" [ "o.Save(items)"; "Dim n = items" ]
      pair "a method may change the instance" [ "Bounce()"; "Dim n = Total" ]
      pair "a method called by its name alone may change the instance" [ "Bounce"; "Dim n = Total" ]
      pair "a name the file doesn't tell of may be a method" [ "k = Inherited"; "Dim n = Total" ]
      pair "a member read may be a method that changes its receiver" [ "k = o.NextOne"; "Dim n = o.NextOne" ]
      pair "a member past another may be a method that changes its receiver" [ "k = o.Inner.NextOne"; "Dim n = o.Inner.NextOne" ]
      pair "a name before parentheses may be a method" [ "k = Inherited(1)"; "Dim n = Total" ]
      pair "a creation may change what it is handed" [ "x = New Audit(items)"; "Dim n = items" ]
      pair "a delegate may change the instance" [ "run()"; "Dim n = Total" ]
      pair "a delegate's Invoke may change the instance" [ "run.Invoke()"; "Dim n = Total" ]
      pair "an event's handlers may change what they are handed" [ "RaiseEvent Changed(items)"; "Dim n = items" ]
      pair "a call may throw, so a write moves past it no more" [ "items.Add(seed)"; "o.Total = 1" ]
      pair "a call past ?. may change its receiver" [ "o?.Save(items)"; "Dim n = o!Key" ]
      pair "the base's method may change the instance" [ "MyBase.Keep(Nothing)"; "Dim n = Total" ]
      pair "a handler of a WithEvents field's changes the instance" [ "Btn.Fire()"; "Dim n = Total" ]
      pair "a handler of Me's WithEvents field's changes the instance" [ "Me.Btn.Fire()"; "Dim n = Total" ]
      // writes
      pair "a local is assigned" [ "seed = 1"; "k = seed" ]
      pair "a name in another case is the same local" [ "SEED = 1"; "k = seed" ]
      pair "a field is assigned" [ "Total = 1"; "k = Total" ]
      pair "a field is assigned through Me" [ "Me.Total = 1"; "k = total" ]
      pair "a field is added to" [ "Total += 1"; "k = Total" ]
      pair "a member is assigned" [ "o.Total = 1"; "k = o.Total" ]
      pair "an element is assigned" [ "items(0) = 1"; "k = items(0)" ]
      pair "a cast's member is assigned" [ "CType(x, Order).Total = 1"; "k = CType(x, Order).Total" ]
      pair "either branch's member is assigned" [ "CType(If(flag, o, p), Order).Total = 1"; "k = p.Total" ]
      pair "an argument may be passed by reference" [ "o.Up(seed)"; "Dim n = seed" ]
      pair "a member may be passed by reference" [ "o.Up(p.Total)"; "Dim n = p!Key" ]
      pair "an argument in parentheses may be changed, though not replaced" [ "o.Save((items))"; "Dim n = items" ]
      at 1 2 "Mid is assigned to" [ "Dim s = \"abc\""; "Mid(s, 1, 1) = \"X\""; "Dim n = s" ]
      at 1 2 "an array is given a new size" [ "Dim a(1) As Integer"; "ReDim a(3)"; "Dim n = a" ]
      at 1 2 "an array is erased" [ "Dim a(1) As Integer"; "Erase a"; "Dim n = a" ]
      pair "a handler is added" [ "AddHandler o.Done, run"; "Dim n = o" ]
      pair "the function's result is assigned by its name" [ "M = 1"; "k = M" ]
      pair "a module's field is one place however it is named" [ "Counter = 1"; "k = Globals.Counter" ]
      pair "a module's method may change its fields" [ "Globals.Bump()"; "Dim n = Counter" ]
      pair "a shared field is one place however it is named" [ "A.Hits = 1"; "k = Hits" ]
      at 1 2 "a Static local outlives the call, so a method may come back to it" [ "Static kept As Integer"; "Bounce()"; "Dim n = kept" ]
      pair "the base's property is assigned" [ "MyBase.Text = \"a\""; "Dim n = Text" ]
      pair "a property of the base's is assigned twice" [ "MyBase.Text = \"a\""; "MyBase.Text = \"b\"" ]
      pair "the base's property isn't assigned past a return" [ "MyBase.Text = \"a\""; "If flag Then Return 1" ]
      pair "a field is assigned through MyClass" [ "MyClass.Total = 1"; "k = Total" ]
      pair "a field is assigned through a cast of Me" [ "DirectCast(Me, A).Total = 1"; "k = Total" ]
      pair "the instance's own default property is assigned" [ "Me(\"a\") = 1"; "Me(\"a\") = 2" ]
      pair "a method past a cast of Me and ?. changes the instance" [ "Call TryCast(Me, A)?.Bounce()"; "Dim n = Total" ]
      pair "a delegate called past ? may change the instance" [ "run?()"; "Dim n = Total" ]
      pair "a Static local is given its value once, so not past a return" [ "If flag Then Return 1"; "Static kept As Integer = seed" ]
      pair "a Static local is given its value once, so not past a call" [ "o.Save(Nothing)"; "Static kept As Integer = seed" ]
      pair "a WithEvents field is handed on, and its handler changes the instance" [ "p.Save(Btn)"; "Dim n = Total" ]
      pair "a handler of a WithEvents field's runs past ?." [ "Btn?.Fire()"; "Dim n = Total" ]
      pair "a handler of a WithEvents field's runs past a cast" [ "Call CType(Btn, Order).Fire()"; "Dim n = Total" ]
      pair "a handler of a WithEvents field's runs past another member" [ "Btn.Inner.Fire()"; "Dim n = Total" ]
      pair "a handler of a WithEvents field's runs when its method is called for an argument" [ "o.Save(Btn.NextOne)"; "Dim n = Total" ]
      pair "a handler of a WithEvents field's runs when its method gives what is changed" [ "Btn.MakeIt.Total = 1"; "Dim n = Total" ]
      at 1 2 "a handler of a WithEvents field's runs when its method is kept as a delegate" [ "AddHandler o.Done, AddressOf Btn.Fire"; "o.Fire()"; "Dim n = Total" ]
      pair "a handler of a With's target runs" [ "With Btn : .Fire() : End With"; "Dim n = Total" ]
      pair "a handler of a With's target in a With runs" [ "With Btn : With .Inner : .Fire() : End With : End With"; "Dim n = Total" ]
      // loops and blocks
      pair "a loop over the function's result assigns it" [ "For M = 0 To 3 : Next"; "Dim n = M" ]
      pair "a loop over the function's result assigns it for each element" [ "For Each M In items : Next"; "Dim n = M" ]
      pair "a loop over a field assigns it" [ "For idx = 0 To 3 : Next"; "Dim n = idx" ]
      pair "a loop over a parameter assigns it" [ "For seed = 0 To 3 : Next"; "Dim n = seed" ]
      pair "a loop over a field assigns it for each element" [ "For Each idx In items : Next"; "Dim n = idx" ]
      pair "a For Each's enumerator may change what it enumerates" [ "For Each i In items : Next"; "Dim n = items" ]
      pair "a Using's Dispose may change its resource" [ "Using o : End Using"; "Dim n = o!Key" ]
      pair "a SyncLock may change what it locks" [ "SyncLock x : End SyncLock"; "Dim same = x Is o" ]
      pair "a With's member is its target's" [ "With o : .Total = 1 : End With"; "Dim n = o!Key" ]
      pair "a With's target may be a field" [ "With _order : .Total = 1 : End With"; "Dim n = _order!Key" ]
      pair "a With in a With reaches the outer target" [ "With o : With .Inner : .Total = 1 : End With : End With"; "Dim n = o!Key" ]
      pair "a With's method may change its target" [ "With o : .Save(Nothing) : End With"; "Dim n = o!Key" ]
      pair "an argument past ?. is the With's member, by reference" [ "With p : o?.Up(.Total) : End With"; "Dim n = p!Key" ]
      pair "an argument past ?. is a method of the With's" [ "With p : o?.Save(.NextOne()) : End With"; "Dim n = p!Key" ]
      pair "a ?. alone follows on from the With's target" [ "With o : ?.Fire() : End With"; "Dim n = o!Key" ]
      pair "a ?. alone in an argument follows on from the With's target" [ "With o : p?.Save(?.NextOne()) : End With"; "Dim n = o!Key" ]
      pair "a With's target may be cast" [ "With CObj(o) : .Total = 1 : End With"; "Dim n = o!Key" ]
      pair "a With's target may be either" [ "With If(flag, o, p) : .Total = 1 : End With"; "Dim n = p!Key" ]
      pair "an XML member by a dot alone is the With's target's" [ "With doc : .@id = \"5\" : End With"; "Dim n = doc" ]
      // names
      at 1 2 "a field named as a local of another block" [ "If flag Then : Dim Total = 1 : End If"; "Total = 2"; "k = Me.Total" ]
      at 1 2 "a field named as a lambda's parameter" [ "Dim f = Function(Total As Integer) Total + 1"; "Total = 2"; "k = Me.Total" ]
      // code that runs later
      at 1 2 "a delegate runs a lambda's writes" [ "Dim f As Action = Sub() seed += 1"; "f()"; "k = seed" ]
      at 1 2 "a delegate runs a lambda's calls" [ "Dim f As Action = Sub() items.Add(1)"; "f()"; "Dim n = items" ]
      at 1 2 "a delegate reads what its lambda does" [ "Dim f = Function() seed + 1"; "x = f()"; "seed = 2" ]
      at 1 2 "a query's calls run where it is enumerated" [ "Dim q = From i In items Where o.Take(i) Select i"; "q.ToList()"; "Dim n = o!Key" ]
      at 1 2 "a method handed on changes the instance" [ "AddHandler o.Done, AddressOf Bounce"; "o.Fire()"; "Dim n = Total" ]
      at 1 2 "a method handed on through Me changes the instance" [ "AddHandler o.Done, AddressOf Me.Bounce"; "o.Fire()"; "Dim n = Total" ]
      at 1 2 "a base's method handed on changes the instance" [ "AddHandler o.Done, AddressOf MyBase.Rebound"; "o.Fire()"; "Dim n = Total" ]
      at 1 2 "a shared method handed on through its type changes its type" [ "AddHandler o.Done, AddressOf A.Hit"; "o.Fire()"; "Dim n = Hits" ]
      at 1 2 "a method kept as a delegate changes its receiver" [ "Dim f As Action = AddressOf o.Fire"; "f()"; "Dim n = o!Key" ]
      at 1 2 "a module's method kept as a delegate changes its module" [ "AddHandler o.Done, AddressOf Globals.Bump"; "o.Fire()"; "Dim n = Counter" ]
      at 1 2 "a function that hands itself on may change the instance" [ "x = New Func(Of Order, Order, List(Of Integer), Integer, Integer, Boolean, Object, Action, XElement, Integer)(AddressOf M)"; "o.Save(x)"; "Dim n = Total" ]
      at 1 2 "an Aggregate Into a sequence runs where that is enumerated" [ "Dim q = Aggregate i In items Where o.Take(i) Into Distinct()"; "q.ToList()"; "Dim n = o!Key" ]
      pair "an Aggregate runs where it stands, and may throw" [ "k = Aggregate v In items Into Sum(v \\ seed)"; "o.Total = 1" ]
      // jumps and exceptions
      pair "a branch that returns" [ "If flag Then Return 1"; "seed = 2" ]
      pair "a Throw" [ "If flag Then Throw New Exception()"; "seed = 2" ]
      pair "a Catch that rethrows" [ "Try : k = 1 : Catch : Throw : End Try"; "seed = 2" ]
      pair "an End" [ "If flag Then End"; "seed = 2" ]
      pair "a new size may be negative" [ "Dim a(k) As Integer"; "seed = 1" ]
      at 1 2 "a GoTo may land in a block" [ "GoTo Inside"; "seed = 1"; "If flag Then\n        Inside: k = 2\n        End If" ]
      at 1 2 "an error may resume at any statement" [ "On Error Resume Next"; "seed = 1"; "k = 2" ]
      // declarations
      pair "a local is declared before it is read" [ "Dim n = seed"; "Dim r = n" ] ]

/// Every way of writing a thing in every place it can stand, each as a
/// statement beside one that reads the place the two share, and may not exit.
let vbCrossed =
    let cross kind (ways: string list) (places: string list) (reader: string) =
        [ for way in ways do
              for place in places do
                  let statement = place.Replace ("@", way)
                  kind, [ statement; reader ] ]
    let valuePlaces =
        [ "Dim r = @"; "k = @"; "k += @"; "o.Save(@)"; "o.Up(@)"; "o?.Save(@)"; "items(@) = 1"; "x = New Audit(@)"; "x = If(flag, @, 1)"
          "x = New Order With {.Total = @}"; "x = {1, @}"; "x = $\"{@}\""; "If @ > 1 Then k = 1"; "While @ < 0 : End While"
          "Select Case @ : Case 1 : End Select"; "For i = @ To 3 : Next"; "With o : .Save(@) : End With"; "Return @" ]
    List.concat
        [ cross "a call changes the instance" [ "Fn()"; "Fn"; "Me.Fn()"; "Me.Fn"; "MyClass.Fn()"; "MyClass.Fn"; "DirectCast(Me, A).Fn()" ] valuePlaces "Dim n = Total"
          cross "a WithEvents field's call changes the instance" [ "Btn.NextOne()"; "Btn.NextOne"; "Me.Btn.NextOne()"; "_Btn.NextOne()"; "CType(Btn, Order).NextOne()"; "Btn.Inner.NextOne()" ] valuePlaces "Dim n = Total"
          cross "a call changes its type" [ "HitFn()"; "A.HitFn()"; "Shop.A.HitFn()"; "Global.Shop.A.HitFn()" ] valuePlaces "Dim n = Hits"
          cross "a call changes its module"
              [ "Mk(Of Integer)()"; "Globals.Mk(Of Integer)()"; "Shop.Mk(Of Integer)()"; "Shop.Globals.Mk(Of Integer)()"; "Global.Shop.Mk(Of Integer)()" ]
              valuePlaces
              "Dim n = Counter"
          cross "a call changes its receiver" [ "o.NextOne()"; "o.NextOne"; "o.Inner.NextOne()"; "CType(o, Order).NextOne()"; "If(flag, o, p).NextOne()" ] valuePlaces "Dim n = o!Key"
          cross "a statement calls"
              [ "Bounce()"; "Bounce"; "Me.Bounce()"; "Me.Bounce"; "MyClass.Bounce()"; "act()"; "Me.act()"; "act.Invoke()"; "Me.act.Invoke()"; "act?.Invoke()"
                "act?()"; "Me.act?()"; "Btn.Fire()"; "Btn?.Fire()"; "Me.Btn?.Fire()"; "TryCast(Me, A)?.Bounce()" ]
              [ "Call @"; "If flag Then Call @"; "Using o : Call @ : End Using"; "Try : Call @ : Finally : End Try"; "SyncLock x : Call @ : End SyncLock" ]
              "Dim n = Total"
          cross "a field is assigned" [ "Total"; "Me.Total"; "TOTAL"; "MyClass.Total" ] [ "@ = 1"; "@ += 1"; "o.Up(@)"; "If flag Then @ = 1"; "With o : @ = .Total : End With" ] "Dim n = total"
          cross "a part of an auto-property is changed"
              [ "Main"; "Me.Main"; "_Main"; "Me._Main"; "_MAIN" ]
              [ "@.Total = 1"; "@.Inner.Total = 1"; "o.Up(@.Total)"; "k = @.NextOne()"; "With @ : .Total = 1 : End With" ]
              "Dim n = Main!Key"
          cross "a part of an auto-property is changed, read by its other name" [ "Main"; "Me.Main" ] [ "@.Total = 1"; "@.Fire()" ] "Dim n = _Main!Key"
          cross "a module's field is assigned" [ "Counter"; "Globals.Counter"; "Shop.Globals.Counter"; "Shop.Counter"; "Global.Shop.Globals.Counter" ] [ "@ = 1"; "@ += 1"; "o.Up(@)" ] "Dim n = Counter"
          cross "a shared field is assigned" [ "Hits"; "A.Hits"; "Shop.A.Hits"; "Global.Shop.A.Hits" ] [ "@ = 1"; "@ += 1"; "o.Up(@)" ] "Dim n = Hits"
          cross "an object is changed"
              [ "o"; "(o)"; "CType(o, Order)"; "TryCast(o, Order)"; "CObj(o)"; "If(flag, o, p)"; "If(o, p)" ]
              [ "With @ : .Total = 1 : End With"; "With @ : .Fire() : End With"; "With @ : ?.Fire() : End With"; "With @ : .Inner.Total = 1 : End With"
                "With @ : With .Inner : .Total = 1 : End With : End With"; "With @ : p?.Up(.Total) : End With"; "With @ : p?.Inner?.Up(.Total) : End With"
                "Call @.Fire()"; "Call @?.Fire()"; "x = New Audit(@)" ]
              "Dim n = o!Key" ]

/// VB statements i and j of a body that may trade places.
let vbTogether =
    let at i j label lines = label, lines, i, j
    let pair = at 0 1
    [ pair "two locals" [ "seed = 1"; "k = 2" ]
      pair "arithmetic is taken not to overflow, as in C#" [ "seed = seed + 1"; "k = k * 2" ]
      pair "a conversion is taken not to throw, as in C#" [ "seed = CInt(x)"; "k = 2" ]
      pair "a field and a local" [ "Total = 1"; "k = seed" ]
      pair "a field the file declares is no method" [ "k = Total"; "seed = 1" ]
      pair "a field through Me is no method" [ "k = Me.Total"; "seed = 1" ]
      pair "members of two locals, which are taken to be two objects" [ "o.Total = 1"; "p.Total = 2" ]
      pair "a call and a read of what it isn't handed" [ "items.Add(1)"; "Dim n = seed" ]
      pair "NameOf only names" [ "Total = 1"; "x = NameOf(Total)" ]
      pair "locals of one name in two blocks" [ "If flag Then : Dim n = seed : End If"; "If flag Then : Dim n = k : End If" ]
      pair "two loops' variables of one name" [ "For i = 0 To 3 : Next"; "For i = 0 To 5 : Next" ]
      pair "a lambda's exits are its own" [ "Dim f = Function() 1"; "seed = 2" ]
      pair "a lambda's Throw is its own" [ "Dim f As Action = Sub() Throw New Exception()"; "seed = 2" ] ]

let private vbPairs =
    [ for label, lines, i, j in vbApart -> apart $"VB: {label}" (vbMethod lines) "M" i j
      for kind, bodies in List.groupBy fst vbCrossed ->
          test $"VB: {kind}, however it is written" {
              let traded = bodies |> List.map snd |> List.filter (fun lines -> commuteIn (vbMethod lines) "M" 0 1 <> (false, false))
              Check.equal traded [] "bodies whose two statements may trade places"
          }
      for label, lines, i, j in vbTogether ->
          test $"VB may trade places: {label}" {
              Check.equal (commuteIn (vbMethod lines) "M" i j) (true, true) (snd (vbMethod lines))
          } ]

/// Each statement and what it does, as described has it.
let private table (rows: (string * string) list) describe =
    Check.equal (describe (List.map fst rows)) (List.map snd rows) ""

[<Tests>]
let tests =
    testList "effects" [
        test "hasAny tells whether any of the flags asked for is set" {
            Check.isTrue (hasAny (TermFlags.Hole ||| TermFlags.Binder) (TermFlags.Binder ||| TermFlags.Root)) "one of the two"
            Check.isFalse (hasAny TermFlags.None TermFlags.Local) "none asked for"
            Check.isTrue (hasAny Exits.Entered (Exits.Leaves ||| Exits.Entered)) "another enum"
        }
        test "This overlaps every Outer place, which overlap only themselves" {
            Check.isTrue (Ref.overlaps This (outer "Total")) ""
            Check.isTrue (Ref.overlaps (outer "Total") This) ""
            Check.isFalse (Ref.overlaps (outer "Total") (outer "Count")) ""
            Check.isFalse (Ref.overlaps (Bound 3) (Free (local "x"))) ""
            Check.isFalse (Ref.overlaps (Bound 3) (Bound 4)) "two binders of one name"
            Check.isFalse (Ref.overlaps This (Free (local "x"))) "a local is no field"
        }
        test "a statement moves ahead of others only if neither changes what the other reads" {
            let items, seed, log = Free (local "items"), Free (local "seed"), Free (local "log")
            let prior = (effects [ items; seed; log ] [] [ log ])
            Check.isFalse (Effects.commutes (effects [ items; seed ] [] [ items ]) prior) "items.Add(seed) changes what they read"
            Check.isTrue (Effects.commutes (effects [ Free (local "other"); seed ] [] [ Free (local "other") ]) prior) "other.Add(seed) changes nothing they read"
            Check.isFalse (Effects.commutes (effects [ log ] [] [ log ]) prior) "log.Mark() reorders two changes of log"
            Check.isFalse (Effects.commutes (effects [] [] [ This ]) ((effects [ outer "Total" ] [] []))) "a bare call may change a field they read"
            Check.isTrue (Effects.commutes (effects [ outer "Clock" ] [] [ outer "Clock" ]) ((effects [ outer "Total" ] [] []))) "two names that are no locals"
        }
        test "a statement can't read what those before it declare or rebind" {
            let tax = Bound 40
            Check.isFalse (Effects.commutes (effects [ tax ] [] []) ({ Effects.none with Declares = [| tax |] })) "declared"
            Check.isFalse (Effects.commutes (effects [ tax ] [] []) ((effects [] [ tax ] []))) "rebound"
            Check.isTrue (Effects.commutes (effects [ tax ] [] []) ((effects [ tax ] [] []))) "only read"
        }
        test "a statement that may exit moves only past ones that neither exit nor write, and one that writes never past one that may exit" {
            let x = Free (local "x")
            Check.isTrue (Effects.commutes { Effects.none with Exits = Exits.Throws } ((effects [ x ] [] []))) "they only read"
            Check.isFalse (Effects.commutes { Effects.none with Exits = Exits.Throws } ((effects [] [] [ x ]))) "they write"
            Check.isFalse (Effects.commutes { Effects.none with Exits = Exits.Throws } ({ Effects.none with Exits = Exits.Leaves })) "they may exit too"
            let leaving = { Effects.none with Exits = Exits.Leaves }
            Check.isFalse (Effects.commutes (effects [] [] [ x ]) leaving) "it changes x"
            Check.isTrue (Effects.commutes (effects [ x ] [] []) leaving) "it only reads"
        }
        testProperty "commuting is symmetric: a moves ahead of b exactly when b moves ahead of a" <| Prop.forAll (Arb.fromGen (Gen.two anyEffects)) (fun (a, b) ->
            Effects.commutes a b = Effects.commutes b a)
        testProperty "a statement moves ahead of several exactly when it moves ahead of each" <| Prop.forAll (Arb.fromGen (Gen.three anyEffects)) (fun (s, p, q) ->
            Effects.commutes s (union p q) = (Effects.commutes s p && Effects.commutes s q))
        testProperty "one that rebinds or mutates a place never commutes with one that reads, rebinds or mutates a place overlapping it" <| Prop.forAll (Arb.fromGen (Gen.zip (Gen.two (Gen.elements places)) (Gen.zip (Gen.elements [ 0; 1 ]) (Gen.elements [ 0; 1; 2 ])))) (fun ((r, other), (writeKind, useKind)) ->
            Ref.overlaps r other ==> lazy (
                let writer = if writeKind = 0 then effects [] [ r ] [] else effects [] [] [ r ]
                let user = match useKind with 0 -> effects [ other ] [] [] | 1 -> effects [] [ other ] [] | _ -> effects [] [] [ other ]
                not (Effects.commutes writer user) && not (Effects.commutes user writer)))
        testProperty "adding effects to either side never makes a pair commute that didn't" <| Prop.forAll (Arb.fromGen (Gen.four anyEffects)) (fun (a, b, moreA, moreB) ->
            not (Effects.commutes a b) ==> lazy (not (Effects.commutes (union a moreA) (union b moreB)) && not (Effects.commutes (union b moreB) (union a moreA))))
        testProperty "a statement whose unseen code may throw never commutes with one that writes or may exit" <| Prop.forAll (Arb.fromGen (Gen.two anyEffects)) (fun (a, b) ->
            (Effects.writes b || b.Exits <> Exits.None) ==> lazy (
                let throwing = { a with Exits = a.Exits ||| Exits.MayThrow }
                not (Effects.commutes throwing b) && not (Effects.commutes b throwing)))
        test "a statement whose unseen code may throw commutes with one that only reads elsewhere" {
            let call = { (effects [ Free (local "x") ] [] [ Free (local "x") ]) with Exits = Exits.MayThrow }
            Check.isTrue (Effects.commutes call (effects [ Free (local "y") ] [] [])) "ahead"
            Check.isTrue (Effects.commutes (effects [ Free (local "y") ] [] []) call) "behind"
        }
        test "a node holds back what its boundary says of its children's exits, and never its own" {
            let exitsWith boundary acts =
                let b = Terms.Builder ()
                let outer = b.Add ValueNone
                Acts.tell b { Acts = acts; Boundary = boundary } (fun () ->
                    let inner = b.Add ValueNone
                    Acts.tell b { Acts = [ Acts.Jumps; Acts.Rethrows ]; Boundary = Acts.Open } ignore
                    b.Finish (inner, Terms.label "Inner", 0, TermFlags.None))
                b.Finish (outer, Terms.label "Outer", 1, TermFlags.None)
                b.Term.Exits[0]
            Check.equal (exitsWith Acts.Open []) (Exits.Leaves ||| Exits.Throws ||| Exits.Rethrows) "open"
            Check.equal (exitsWith Acts.Catch []) (Exits.Leaves ||| Exits.Throws) "a catch"
            Check.equal (exitsWith Acts.Function []) Exits.None "a lambda"
            Check.equal (exitsWith Acts.Function [ Acts.Checks ]) Exits.MayThrow "a lambda whose own code throws"
        }
        test "of several acts unseen code says the most, whatever their order" {
            let mutates acts =
                let b = Terms.Builder ()
                let node = b.Add (ValueSome { OffsetSpan.Offset = 0; OffsetSpan.Length = 9 })
                Acts.tell b { Acts = acts; Boundary = Acts.Open } (fun () ->
                    b.Finish (b.Add (ValueSome { OffsetSpan.Offset = 1; OffsetSpan.Length = 1 }), local "x", 0, TermFlags.Local))
                b.Finish (node, Terms.label "Node", 1, TermFlags.None)
                let t = b.Term
                (Terms.effects t (Terms.ends t) 0).Mutates
            let assumes = Acts.Assumes Assumption.Getter
            Check.equal (mutates [ Acts.Runs; assumes ]) [| Free (local "x") |] "runs first"
            Check.equal (mutates [ assumes; Acts.Runs ]) [| Free (local "x") |] "runs last"
            Check.equal (mutates [ assumes ]) [||] "a getter alone"
        }
        test "VB's effects know every kind of statement and expression that Roslyn has in a body, but for XML" {
            let declares =
                set [ "Option"; "Imports"; "Namespace"; "Inherits"; "Implements"; "Module"; "Structure"; "Interface"; "Class"; "Enum"; "Sub"
                      "Function"; "SubNew"; "DeclareSub"; "DeclareFunction"; "DelegateSub"; "DelegateFunction"; "Event"; "Operator"; "Property"
                      "GetAccessor"; "SetAccessor"; "AddHandlerAccessor"; "RemoveHandlerAccessor"; "RaiseEventAccessor"; "Attributes" ]
            let isInBody (kind: string) =
                kind.EndsWith "Expression"
                || kind.EndsWith "Statement" && not (declares.Contains (kind.Substring (0, kind.Length - 9)) || kind.StartsWith "End" && kind <> "EndStatement")
            let unknown =
                System.Enum.GetValues<Microsoft.CodeAnalysis.VisualBasic.SyntaxKind> ()
                |> Seq.distinct
                |> Seq.filter (fun k -> isInBody (string k) && not (VisualBasic.knowsKind k))
                |> Seq.map string
                |> List.ofSeq
            // Print stands alone only in scripts
            Check.equal
                unknown
                [ "PrintStatement"; "GetXmlNamespaceExpression"; "XmlElementAccessExpression"; "XmlDescendantAccessExpression"
                  "XmlAttributeAccessExpression"; "XmlEmbeddedExpression" ]
                ""
        }
        test "a VB type's shared member is reached through its name, though a parameter has that in another case" {
            let source = "Class Order\n    Shared NextId As Integer\n    Shared Sub Copy(order As Order)\n        Order.NextId = 5\n        Dim n = NextId\n    End Sub\nEnd Class\n"
            Check.equal (commuteIn ("A.vb", source) "Copy" 0 1) (false, false) ""
        }
        test "a loop over the Value a VB Set is given assigns it" {
            let source = "Class A\n    Private Total As Integer\n    WriteOnly Property P As Integer\n        Set\n            For Value = 0 To 3 : Next\n            Dim n = Value\n        End Set\n    End Property\nEnd Class\n"
            Check.equal (commuteIn ("A.vb", source) "P" 0 1) (false, false) ""
        }
        test "a name after Me is no member of a VB module, but may be a base's method" {
            Check.equal (commuteIn (vbMethod [ "k = Me.Counter"; "Dim n = Total" ]) "M" 0 1) (false, false) ""
        }
        test "syntax VB's effects don't know may do anything" {
            let file = vbMethod [ "x = <a><%= seed %></a>"; "k = Total" ]
            Check.equal (commuteIn file "M" 0 1) (false, false) ""
        }
        test "a local reads the innermost binder in sight, else its label's Free" {
            let x = local "x"
            Check.equal (readsOf (shadowing ())) [ 0, Free x; 20, Bound 10; 40, Bound 30; 55, Bound 10; 70, Free x ] ""
        }
        test "what a front end tells of a node lands on it, its local resolved" {
            let b = Terms.Builder ()
            let top = b.Add (ValueSome { OffsetSpan.Offset = 0; OffsetSpan.Length = 100 })
            b.Finish (b.Add (ValueSome { OffsetSpan.Offset = 0; OffsetSpan.Length = 1 }), local "o", 0, TermFlags.Local ||| TermFlags.Binder ||| TermFlags.Outlives)
            let call = b.Add (ValueSome { OffsetSpan.Offset = 10; OffsetSpan.Length = 20 })
            b.Finish (b.Add (ValueSome { OffsetSpan.Offset = 10; OffsetSpan.Length = 1 }), local "o", 0, TermFlags.Local)
            b.Tell (Access.Mutates, Terms.LocalAt 10)
            b.Tell (Access.Mutates, Terms.Instance)
            b.Tell (Access.Reads, Terms.Outside (Terms.label "Total"))
            b.Finish (call, Terms.label "Call", 1, TermFlags.None)
            b.Finish (top, Terms.label "Top", 2, TermFlags.None)
            let t = b.Term
            let ends = Terms.ends t
            let call = Terms.effects t ends 2
            Check.equal (set call.Reads, set call.Mutates, call.Rebinds, call.Declares) (set [ Bound 0; outer "Total" ], set [ Bound 0; This ], [||], [||]) "the call"
            Check.equal (Terms.effects t ends 1).Declares [| Bound 0 |] "the binder outlives its statement"
        }
        test "exits reach every node above, unless a node contains the exits" {
            let b = Terms.Builder ()
            let top = b.Add (ValueSome { OffsetSpan.Offset = 0; OffsetSpan.Length = 100 })
            let lambda = b.Add (ValueSome { OffsetSpan.Offset = 0; OffsetSpan.Length = 50 })
            let inner = b.Add (ValueSome { OffsetSpan.Offset = 0; OffsetSpan.Length = 10 })
            b.Exit Exits.Leaves
            b.Finish (inner, Terms.label "Return", 0, TermFlags.None)
            Check.equal b.Exiting Exits.Leaves "before it is contained"
            b.Contain Exits.Leaves
            b.Finish (lambda, Terms.label "Lambda", 1, TermFlags.None)
            let thrown = b.Add (ValueSome { OffsetSpan.Offset = 60; OffsetSpan.Length = 10 })
            b.Exit Exits.Throws
            b.Finish (thrown, Terms.label "Throw", 0, TermFlags.None)
            b.Finish (top, Terms.label "Top", 2, TermFlags.None)
            let t = b.Term
            Check.equal t.Exits [| Exits.Throws; Exits.None; Exits.Leaves; Exits.Throws |] ""
        }
        test "unseen code mutates every place read under it, short of what Naming or OutOfReach keeps out" {
            let b = Terms.Builder ()
            let top = b.Add (ValueSome { OffsetSpan.Offset = 0; OffsetSpan.Length = 100 })
            let call = b.Add (ValueSome { OffsetSpan.Offset = 0; OffsetSpan.Length = 50 })
            b.Conduct Unseen
            b.Finish (b.Add (ValueSome { OffsetSpan.Offset = 2; OffsetSpan.Length = 1 }), local "o", 0, TermFlags.Local)
            let named = b.Add (ValueSome { OffsetSpan.Offset = 10; OffsetSpan.Length = 10 })
            b.Conduct Naming
            b.Finish (b.Add (ValueSome { OffsetSpan.Offset = 12; OffsetSpan.Length = 1 }), local "n", 0, TermFlags.Local)
            b.Finish (named, Terms.label "Nameof", 1, TermFlags.None)
            let body = b.Add (ValueSome { OffsetSpan.Offset = 30; OffsetSpan.Length = 10 })
            b.Tell (Access.Reads, Terms.Outside (Terms.label "Total"))
            b.Finish (body, Terms.label "Body", 0, TermFlags.None)
            b.OutOfReach body
            b.Finish (call, Terms.label "Call", 3, TermFlags.None)
            b.Finish (top, Terms.label "Top", 1, TermFlags.None)
            let t = b.Term
            let e = Terms.effects t (Terms.ends t) 1
            Check.equal (set e.Mutates) (set [ Free (local "o") ]) "o only"
            Check.equal e.Exits Exits.MayThrow "it may throw"
        }
        test "unseen code above a lambda reaches what the lambda reads, but the lambda's own statements don't take its mutations" {
            let b = Terms.Builder ()
            let top = b.Add (ValueSome { OffsetSpan.Offset = 0; OffsetSpan.Length = 100 })
            let call = b.Add (ValueSome { OffsetSpan.Offset = 0; OffsetSpan.Length = 50 })
            b.Conduct Unseen
            let lambda = b.Add (ValueSome { OffsetSpan.Offset = 5; OffsetSpan.Length = 40 })
            b.RunsLater ()
            let statement = b.Add (ValueSome { OffsetSpan.Offset = 10; OffsetSpan.Length = 5 })
            b.Finish (b.Add (ValueSome { OffsetSpan.Offset = 10; OffsetSpan.Length = 1 }), local "o", 0, TermFlags.Local)
            b.Finish (statement, Terms.label "Statement", 1, TermFlags.None)
            b.Finish (lambda, Terms.label "Lambda", 1, TermFlags.None)
            b.Finish (call, Terms.label "Call", 1, TermFlags.None)
            b.Finish (top, Terms.label "Top", 1, TermFlags.None)
            let t = b.Term
            let ends = Terms.ends t
            Check.equal (Terms.effects t ends 1).Mutates [| Free (local "o") |] "the call"
            Check.equal (Terms.effects t ends 3).Mutates [||] "the lambda's statement"
        }
        test "what code run later writes outside itself, any unseen code may write" {
            let b = Terms.Builder ()
            let top = b.Add (ValueSome { OffsetSpan.Offset = 0; OffsetSpan.Length = 100 })
            b.Finish (b.Add (ValueSome { OffsetSpan.Offset = 0; OffsetSpan.Length = 1 }), local "count", 0, TermFlags.Local ||| TermFlags.Binder ||| TermFlags.Outlives)
            let lambda = b.Add (ValueSome { OffsetSpan.Offset = 10; OffsetSpan.Length = 20 })
            b.RunsLater ()
            b.Finish (b.Add (ValueSome { OffsetSpan.Offset = 12; OffsetSpan.Length = 1 }), local "y", 0, TermFlags.Local ||| TermFlags.Binder)
            let step = b.Add (ValueSome { OffsetSpan.Offset = 15; OffsetSpan.Length = 10 })
            b.Finish (b.Add (ValueSome { OffsetSpan.Offset = 15; OffsetSpan.Length = 5 }), local "count", 0, TermFlags.Local)
            b.Tell (Access.Rebinds, Terms.LocalAt 15)
            b.Finish (b.Add (ValueSome { OffsetSpan.Offset = 21; OffsetSpan.Length = 1 }), local "y", 0, TermFlags.Local)
            b.Tell (Access.Rebinds, Terms.LocalAt 21)
            b.Finish (step, Terms.label "Step", 2, TermFlags.None)
            b.Finish (lambda, Terms.label "Lambda", 2, TermFlags.Scope)
            let call = b.Add (ValueSome { OffsetSpan.Offset = 40; OffsetSpan.Length = 10 })
            b.Conduct Unseen
            b.Finish (call, Terms.label "Call", 0, TermFlags.None)
            b.Finish (top, Terms.label "Top", 3, TermFlags.None)
            let t = b.Term
            Check.equal (Terms.effects t (Terms.ends t) call).Rebinds [| Bound 0 |] "count, not the lambda's own y"
        }
        test "a local named at a node is the one in sight there" {
            let b = Terms.Builder ()
            let top = b.Add (ValueSome { OffsetSpan.Offset = 0; OffsetSpan.Length = 100 })
            b.Finish (b.Add (ValueSome { OffsetSpan.Offset = 0; OffsetSpan.Length = 1 }), local "count", 0, TermFlags.Local ||| TermFlags.Binder)
            let helper = b.Add (ValueSome { OffsetSpan.Offset = 10; OffsetSpan.Length = 20 })
            b.Tell (Access.Rebinds, Terms.LocalNamed (local "count"))
            b.Tell (Access.Rebinds, Terms.LocalNamed (local "other"))
            b.Finish (helper, Terms.label "Helper", 0, TermFlags.None)
            b.Finish (top, Terms.label "Top", 2, TermFlags.Scope)
            let t = b.Term
            Check.equal (set (Terms.effects t (Terms.ends t) helper).Rebinds) (set [ Bound 0; Free (local "other") ]) ""
        }
        test "nodes are finished innermost first" {
            let b = Terms.Builder ()
            let outer = b.Add (ValueSome { OffsetSpan.Offset = 0; OffsetSpan.Length = 10 })
            b.Add (ValueSome { OffsetSpan.Offset = 0; OffsetSpan.Length = 5 }) |> ignore
            Check.throws (fun () -> b.Finish (outer, Terms.label "Top", 1, TermFlags.None)) ""
        }
        test "a rewrite keeps each local's reads at its leaf" {
            let term = (csharp "class A { void M(Order o, int a, int b) { if (!(a == b)) Hold(o); else Ship(o); } }" |> unitNamed "M").Term.Value
            let locals =
                term.Touches |> Array.filter (fun t -> t.Access = Access.Reads && (match t.Ref with Bound _ | Free _ -> true | _ -> false))
            for touch in locals do
                Check.isTrue (term.Flags[touch.Node].HasFlag TermFlags.Local) (Terms.labelText term.Labels[touch.Node])
            Check.equal locals.Length 4 "a, b and o twice"
        }
        test "C#: each statement's effects, from what its syntax does to each place" {
            table
                [ "items.Add(seed);", "reads items seed; mutates items seed; exits MayThrow"
                  "o.Total = 0;", "reads o; mutates o"
                  "Normalize(items);", "reads Normalize items; mutates Normalize items this; exits MayThrow"
                  "log.Mark();", "reads log; mutates log; exits MayThrow"
                  "Total = seed;", "reads Total seed; mutates Total this"
                  "this.Total++;", "reads Total; mutates Total this"
                  "items[0] = seed;", "reads items seed; mutates items"
                  "seed++;", "reads seed; rebinds seed"
                  "(o.Lines[0], seed) = Split();", "reads Split o seed; rebinds seed; mutates Split o seed this; exits MayThrow"
                  "Swap(ref seed, out var m);", "reads Swap seed; declares m#1; rebinds seed; mutates Swap seed this; exits MayThrow"
                  "var n = o?.Lines.Count();", "reads o; declares n#1; mutates o; exits MayThrow"
                  "n = n + 1;", "reads n#1; rebinds n#1"
                  "Log.Write(o.Lines, seed + 1);", "reads Log o seed; mutates Log o seed; exits MayThrow"
                  "Use(nameof(items));", "reads Use items; mutates Use this; exits MayThrow"
                  "Run(x => { x.Save(); return; });", "reads Run x#1; declares x#1; mutates Run this x#1; exits MayThrow"
                  "try { Work(); } catch { Log.Write(o); throw; }", "reads Log Work o; mutates Log Work o this; exits Throws, MayThrow"
                  "if (seed > 0) return;", "reads seed; exits Leaves"
                  "throw new Failure(o);", "reads o; mutates o; exits Throws, MayThrow" ]
                (csStatements "Order o, List<int> items, int seed, Log log")
        }
        test "C#: statements that only share what neither changes trade places" {
            for a, b in
                [ "o.Total = 1;", "p.Total = 2;"
                  "seed++;", "var n = o.Total;"
                  "(seed, k) = (k, seed);", "var n = o.Total;"
                  "items[seed] = 1;", "var n = seed;"
                  "log.Write(o);", "var n = p.Total;"
                  "var z = seed switch { 1 => 2, _ => 3 };", "k = 1;"
                  "{ again: k++; }", "seed = 1;" ] do
                let ahead, behind = commuteIn (csMethod "Order o, Order p, List<int> items, int seed, int k, Log log" [ a; b ]) "M" 0 1
                Check.isTrue (ahead && behind) $"{a} {b}"
        }
        test "C#: a type's member is one place however the type is named, and one's own type is this" {
            let source statements = "A.cs", "using C = Ns.Cfg; using static Ns.Cfg; namespace Ns { class Cfg { public static int Count; } class Base { protected static int Limit; protected int Named; }\nclass A : Base { int Total; void Add(int i) { Total = i; }\nvoid M(List<int> items) { " + statements + " } } }"
            for a, b in [ "Ns.Cfg.Count = 1;", "var n = Cfg.Count;"; "global::Ns.Cfg.Count = 1;", "var n = Cfg.Count;"; "Base.Limit = 1;", "var n = Limit;"; "Ns.A.Total = 1;", "var n = Total;"; "Ns.Base.Limit = 1;", "var n = Limit;"; "C.Count = 1;", "var n = Cfg.Count;"; "Cfg.Count = 1;", "var n = Count;"; "items.ForEach(Add);", "var n = Total;" ] do
                let ahead, behind = commuteIn (source (a + b)) "M" 0 1
                Check.isFalse (ahead || behind) $"{a} {b}"
            // a field the file declares is no method, whatever takes it
            let ahead, behind = commuteIn (source "items.Remove(Named);var n = Total;") "M" 0 1
            Check.isTrue (ahead && behind) "an inherited field handed on"
        }
        test "C#: a nested or generic type's member is one place however the type is reached" {
            let source usings statements = "A.cs", usings + " namespace Ns { class Cfg { public class Inner { public static int Count; public class Deep { public static int Size; } } } class Sub : Cfg { } class Order { public int Count; } class Mid : Cfg { static Order Inner; } class Private : Mid { } class Hiding : Cfg { public new static Order Inner; } interface I0 { public class Inner { public static int Count; } } interface J : I0 { } class Cache<T> { public static int Hits; public class Slot { public static int Uses; } } class A { public class Own { public static int Q; } class Hidden { public static int R; } class Within : A { } int f; void M() { " + statements + " } } }"
            for usings, a, b in
                [ "using I = Ns.Cfg.Inner;", "Cfg.Inner.Count = 1;", "var n = I.Count;"
                  "using I = Ns.Cfg.Inner;", "Ns.Cfg.Inner.Count = 1;", "var n = I.Count;"
                  "using I = Ns.Cfg.Inner;", "global::Ns.Cfg.Inner.Count = 1;", "var n = I.Count;"
                  "using I = Ns.Cfg.Inner; using N = Ns;", "N::Cfg.Inner.Count = 1;", "var n = I.Count;"
                  "using N = Ns;", "Cfg.Inner.Count = 1;", "var n = N::Cfg.Inner.Count;"
                  "using N = Ns;", "N::Cfg.Inner.Count = 1;", "var n = N.Cfg.Inner.Count;"
                  "using N = Ns;", "N::Cfg.Inner.Count = 1;", "var n = global::Ns.Cfg.Inner.Count;"
                  "using I = Ns.I0.Inner;", "J.Inner.Count = 1;", "var n = I.Count;"
                  "using I = Ns.Cfg.Inner;", "Private.Inner.Count = 1;", "var n = I.Count;"
                  "using static Ns.Hiding;", "Hiding.Inner.Count = 1;", "var n = Inner.Count;"
                  "using I = Ns.Cfg.Inner;", "I.Deep.Size = 1;", "var n = Cfg.Inner.Deep.Size;"
                  "using I = Ns.Cfg.Inner;", "Sub.Inner.Count = 1;", "var n = I.Count;"
                  "using static Ns.Cfg;", "Cfg.Inner.Count = 1;", "var n = Inner.Count;"
                  "using static Ns.Cfg.Inner;", "Ns.Cfg.Inner.Count = 1;", "var n = Count;"
                  "using O = Ns.A.Own;", "A.Own.Q = 1;", "var n = O.Q;"
                  "", "Within.Hidden.R = 1;", "var n = Hidden.R;"
                  "", "Ns.A.Within.Hidden.R = 1;", "var n = Hidden.R;"
                  "", "A.Own.Q = 1;", "var n = Own.Q;"
                  "using C = Ns.Cache<int>;", "C.Hits = 1;", "var n = Cache<int>.Hits;"
                  "using static Ns.Cache<int>;", "Cache<int>.Hits = 1;", "var n = Hits;"
                  "using S = Ns.Cache<int>.Slot;", "Cache<int>.Slot.Uses = 1;", "var n = S.Uses;" ] do
                Check.equal (commuteIn (source usings (a + b)) "M" 0 1) (false, false) $"{usings} {a} {b}"
            Check.equal (commuteIn (source "" "Cfg.Inner.Count = 1; var n = Cfg.Inner.Deep.Size;") "M" 0 1) (true, true) "two types"
            Check.equal (commuteIn (source "" "global::Ns.Cfg.Inner.Count = 1; var n = f;") "M" 0 1) (true, true) "global names no member of this"
        }
        test "C#: a type's member is one place, though a local elsewhere has a name in its path" {
            let source statements = "A.cs", "using static Ns.Cfg; namespace Ns { class Cfg { public static int Count; } class A { static int Total; void M() { { int Count = 0, Cfg = 0, A = 0, Ns = 0; } " + statements + " } } }"
            for a, b in [ "Ns.Cfg.Count = 1;", "var n = Cfg.Count;"; "Cfg.Count = 1;", "var n = Count;"; "Count = 1;", "var n = Ns.Cfg.Count;"; "A.Total = 1;", "var n = Total;" ] do
                let ahead, behind = commuteIn (source (a + b)) "M" 1 2
                Check.isFalse (ahead || behind) $"{a} {b}"
        }
        test "C#: a local is one place, with an @ or without" {
            table
                [ "int @count = 0;", "declares count#1"
                  "var n = count;", "reads count#1; declares n#1"
                  "@count++;", "reads count#1; rebinds count#1" ]
                (csStatements "")
        }
        test "C#: a setter's value is a local" {
            let source body = "class A { int total; int P { set { " + body + " } } }"
            Check.equal (described "A.cs" (source "var n = value; value = 1; Log.Write(value);") "P") [ "reads value; declares n#1"; "reads value; rebinds value"; "reads Log value; mutates Log value; exits MayThrow" ] ""
            Check.equal (commuteIn ("A.cs", source "var n = value; total = 1;") "P" 0 1) (true, true) "apart from fields"
            Check.equal (commuteIn ("A.cs", source "F(); var n = value; void F() { value = 1; }") "P" 0 1) (false, false) "captured"
        }
        test "C#: a local function's code reaches the locals around it as it does fields" {
            let source body = "A.cs", "class A { int total; void M(int k, List<int> items) { void F(int i) { " + body + " } void G() { k++; } } }"
            Check.equal (described "A.cs" (snd (source "var n = k; k = 1;")) "F") [ "reads k this; declares n#1"; "reads k this; mutates k this" ] "no method"
            Check.equal (commuteIn (source "var n = k; var m = total;") "F" 0 1) (true, true) "two reads"
            for call in [ "G();"; "items.ForEach(G);"; "items.ForEach(F);" ] do
                Check.equal (commuteIn (source (call + " var n = k;")) "F" 0 1) (false, false) call
        }
        test "C#: what a captured local holds may change this and the other captured locals" {
            let source around body = "A.cs", "class A { int Total; void M(int k, Order o, List<int> items) { " + around + " void F() { " + body + " } } }"
            for around, call, read in
                [ "Action<int> a = i => Total = i;", "items.ForEach(a);", "Total"
                  "Action<int> a = Add;", "items.ForEach(a);", "Total"
                  "Action a = () => k++;", "new Thread(a).Start();", "k"
                  "var c = 0; var q = from i in items select (c = i);", "q.ToList();", "c"
                  "var q = items.Select(i => { Total = i; return i; });", "q.ToList();", "Total"
                  "var r = new Runner(); r.Done += () => k++;", "r.Run();", "k"
                  "Func<Order> g = () => o;", "Change(g);", "o.Total" ] do
                Check.equal (commuteIn (source around $"{call} var n = {read};") "F" 0 1) (false, false) $"{around} {call} {read}"
            for first in [ "items.ForEach(k => {});"; "var q = from k in items select 1;"; "{ int k = 0; }" ] do
                for call in [ "G();"; "items.ForEach(G);" ] do
                    Check.equal (commuteIn (source "void G() { k++; }" $"{first} {call} var n = k;") "F" 1 2) (false, false) $"{first} {call}"
            Check.equal (commuteIn ("A.cs", "class A { int t; void M() { void F(int k) { G(); var n = k; } void G() { t++; } } }") "F" 0 1) (true, true) "its own parameter"
        }
        test "C#: a static method handed on through its type's name changes the type" {
            let source statements = "A.cs", "using N = Ns; using X = Ns.A; namespace Ns { class A { static int S; static Order Last; static void Go() { S++; } void M(Runner runner, Order o) { " + statements + " } } }"
            for handed in [ "A.Go"; "Ns.A.Go"; "N.A.Go"; "N::A.Go"; "global::Ns.A.Go"; "X.Go" ] do
                Check.equal (commuteIn (source ("runner.Done += " + handed + "; runner.Run(); var n = S;")) "M" 1 2) (false, false) handed
            for data in [ "A.S"; "Ns.A.S"; "A.Last.Total" ] do
                Check.equal (commuteIn (source ("var z = " + data + "; var n = S;")) "M" 0 1) (true, true) data
        }
        test "C#: a base's or an interface's method handed on changes this, though a field has its name" {
            for handed in [ "base.Go"; "((IRunner)this).Go"; "this!.Go"; "(this!).Run<int>"; "(p ?? this).Run"; "(flag ? this : p).Run"; "(true switch { _ => this }).Run" ] do
                let source = "class A : B, IRunner { int Go; int Total; void M(Runner runner, A p, bool flag) { runner.Done += " + handed + "; runner.Run(); var n = Total; } }"
                Check.equal (commuteIn ("A.cs", source) "M" 1 2) (false, false) handed
        }
        test "C#: a local of one switch section is the same place in the next" {
            let source = "class A { void M(int k) { Action a = null; switch (k) { case 1: int c = 0; goto case 2; case 2: c = 5; Use(c); break; } } }"
            let t = (csharp source |> unitNamed "M").Term.Value
            let places = [ for f in t.Touches do if t.Labels[f.Node] = local "c" then f.Ref ] |> List.distinct
            Check.equal places.Length 1 ""
        }
        test "C#: a field named as a pattern's variable of another switch section is the field" {
            let source = "A.cs", "class A { int total; void M(object x) { switch (x) { case Order total: break; default: { total = 2; var n = this.total; } break; } } }"
            let t = (Core.analyzeSource (fst source) (snd source) |> unitNamed "M").Term.Value
            let ends = Terms.ends t
            let writer = t.Labels |> Array.findIndex (fun l -> (Terms.labelText l).StartsWith "SimpleAssignmentExpression")
            let reader = t.Labels |> Array.findIndexBack (fun l -> (Terms.labelText l).StartsWith "LocalDeclarationStatement")
            Check.isFalse (Effects.commutes (Terms.effects t ends writer) (Terms.effects t ends reader)) ""
        }
        test "C#: a swapped else takes the exits of its new branch" {
            let t = (csharp "class A { void M(int k, int seed) { if (k != seed) return; else seed = 1; } }" |> unitNamed "M").Term.Value
            let at kind = t.Labels |> Array.findIndex (fun l -> (Terms.labelText l).StartsWith (kind: string))
            Check.equal (t.Exits[at "ElseClause"], t.Exits[at "IfStatement"]) (Exits.Leaves, Exits.Leaves) ""
        }
        test "C#: a lambda in parentheses or a cast keeps its return from the statement around it" {
            let term statement = (csharp $"class A {{ void M() {{ {statement} }} }}" |> unitNamed "M").Term.Value
            let first kind (t: Term) = t.Flags[t.Labels |> Array.findIndex (fun l -> (Terms.labelText l).StartsWith (kind: string))]
            Check.isTrue ((term "Run((() => { return 1; }));" |> first "ExpressionStatement").HasFlag TermFlags.Root) "in parentheses"
            Check.isTrue ((term "var f = (Func<int>)(() => { return 1; }); Run(f);" |> first "LocalDeclarationStatement").HasFlag TermFlags.Declares) "cast"
        }
        test "what code run later does is kept once, however many calls may run it" {
            let body n = String.concat "\n" [ for i in 1 .. n -> $"int v{i} = 0; void F{i}() => v{i}++; F{i}();" ]
            let term n = (csharp ("class A { void M() { " + body n + " } }") |> unitNamed "M").Term.Value
            let size n = let t = term n in t.Touches.Length + t.LaterTouches.Length
            Check.isTrue (size 200 < 3 * size 100) $"{size 100} and {size 200}"
        }
        test "C#: a lambda's parameter is a place apart from the local it shadows" {
            table
                [ "x = 1;", "reads x; rebinds x"
                  "Consume(x => x.Save());", "reads Consume x x#1; declares x#1; mutates Consume this x x#1; exits MayThrow" // the other lambda may run
                  "Consume(y => x.Save());", "reads Consume x; declares y#1; mutates Consume this x; exits MayThrow" ]
                (csStatements "Order x")
        }
        test "F#: each statement's effects, from what its syntax does to each place" {
            for line, effects in
                [ "let n = o.Total", "reads o; declares n#1"
                  "let n = seed + 1", "reads seed; declares n#1"
                  "let a, b = o, seed", "reads o seed; declares a#1 b#1"
                  "o.Total <- seed", "reads o seed; mutates o"
                  "total <- seed", "reads seed total; mutates this total"
                  "log.Mark ()", "reads log; mutates log; exits MayThrow"
                  "Log.write o", "reads Log o; mutates Log o; exits MayThrow"
                  "let n = List.length xs", "reads List xs; declares n#1; mutates List xs; exits MayThrow"
                  "let s = Some seed", "reads seed; declares s#1"
                  "let b = not flag", "reads flag; declares b#1"
                  "let n = xs[seed]", "reads seed xs; declares n#1"
                  "for i in 1 .. seed do o.Total <- i", "reads i#1 o seed; declares i#1; mutates o"
                  "let g = Some (fun () -> raise e)", "reads e; declares g#1; mutates e this"
                  "let l = [ for x in 1 .. 2 -> x ]", "reads x#1; declares l#1 x#1; mutates this x#1; exits MayThrow"
                  "let k = match s with Some v -> v | None -> 0", "reads s v#1; declares k#1 v#1" ] do
                let got = fsStatements "(o: Order) (seed: int) (log: Log) (xs: List<int>) flag s" [ line; "()" ]
                Check.equal got.Head effects line
        }
        test "F#: statements that only share what neither changes trade places" {
            for a, b in
                [ "o.Total <- 1", "p.Total <- 2"
                  "let a = o.Total", "let b = o.Total"
                  "log.Write o", "let n = p.Total"
                  "xs[0] <- seed", "let n = seed"
                  "let k = match flag with true -> 1 | false -> 2", "p.Total <- 1"
                  "let g = fun x -> x + 1", "p.Total <- 1"
                  "for i in 1 .. 3 do o.Total <- i", "p.Total <- 1"
                  "let c = Some o", "let n = total"
                  "bump ()", "let c = Some seed"
                  "bump ()", "let c = not flag"
                  "(if flag then (o.Total <- 1; o.Total <- 2))", "p.Total <- 1" ] do
                let ahead, behind = commuteIn (fsMethod "(o: Order) (p: Order) (xs: List<int>) (seed: int) (log: Log) flag" [ a; b; "()" ]) "m" 0 1
                Check.isTrue (ahead && behind) $"{a} | {b}"
            let task = fsMethod "(o: Order) (p: Order) (log: Log)" [ "task {"; "    log.Write o"; "    let n = p.Total"; "    return n"; "}" ]
            Check.equal (commuteIn task "m" 0 1) (true, true) "a body's own computation expression runs once"
        }
        test "F#: a member's name is its instance's, however the instance is named" {
            let source body = "A.fs", "type A () =\n    let mutable total = 0\n    let keep = ResizeArray<int> ()\n    member val Count = 0 with get, set\n    member _.Total = total\n    member this.Add x = total <- x\n    member this.M (runner: Runner, o: Order) =\n" + String.concat "" [ for l in body -> $"        {l}\n" ]
            for lines, i, j in
                [ [ "this.Count <- 1"; "let n = this.Count"; "n" ], 0, 1
                  [ "this.Add 1"; "let n = total"; "n" ], 0, 1
                  [ "total <- 1"; "let n = this.Total"; "n" ], 0, 1
                  [ "runner.Done.Add this.Add"; "runner.Run ()"; "let n = total"; "n" ], 1, 2
                  [ "runner.Done.Add (this :> IA).Add"; "runner.Run ()"; "let n = total"; "n" ], 1, 2
                  [ "save this"; "let n = total"; "n" ], 0, 1 ] do
                Check.equal (commuteIn (source lines) "M" i j) (false, false) $"%A{lines}"
            Check.equal (commuteIn (source [ "let n = this.Count"; "let k = total"; "n" ]) "M" 0 1) (true, true) "two reads"
            Check.equal (commuteIn (source [ "keep.Add 1"; "let n = o.Total"; "n" ]) "M" 0 1) (true, true) "a field and a parameter"
        }
        test "F#: a function parameter applied to a list without a space may throw" {
            let source = fsMethod "(f: int list -> unit) (o: int ref)" [ "f[1]"; "o.Value <- 1"; "()" ]
            Check.equal (commuteIn source "m" 0 1) (false, false) "f[1] calls f"
        }
        test "F#: a local function applied to a list without a space may change what it uses" {
            for g in [ "let g (ns: int list) = o.Value <- ns.Length"; "let g = fun (ns: int list) -> o.Value <- ns.Length" ] do
                Check.equal (commuteIn (fsMethod "(o: int ref)" [ g; "g[1]"; "let n = o.Value"; "n" ]) "m" 1 2) (false, false) g
            Check.equal (commuteIn (fsMethod "(xs: int list) (o: int ref)" [ "let ys = xs"; "let k = ys[0]"; "let n = o.Value"; "k + n" ]) "m" 1 2) (true, true) "ys is a list"
        }
        test "F#: a list can shadow a function with the same name" {
            let source = fsMethod "(bumpAll: int list) (o: int ref)" [ "let k = bumpAll[0]"; "let n = o.Value"; "k + n" ]
            Check.equal (commuteIn source "m" 0 1) (true, true) "parameter shadows module function"
            let inner = fsMethod "(xs: int list) (o: int ref)" [ "let g ns = ignore ns"; "let g = xs"; "let k = g[0]"; "let n = o.Value"; "k + n" ]
            Check.equal (commuteIn inner "m" 2 3) (true, true) "local shadows helper"
        }
        test "F#: a lambda's function parameter applied to a list without a space may throw" {
            let path, _ = fsMethod "" []
            let lambda = "module Shop\nlet m = fun (f: int list -> unit) (o: int ref) ->\n    f[1]\n    o.Value <- 1\n    ()\n"
            Check.equal (commuteIn (path, lambda) "m" 0 1) (false, false) "the definition's own lambda"
            let inner = fsMethod "(o: int ref)" [ "let run = fun (f: int list -> unit) ->"; "    f[1]"; "    o.Value <- 1"; "    ()"; "run ignore" ]
            Check.equal (commuteIn inner "run" 0 1) (false, false) "a local one's"
        }
        test "F#: a function of the code around it, applied to a list without a space, may change what it uses" {
            for step in [ "let step (ns: int list) = o.Value <- 1"; "let step = fun (ns: int list) -> o.Value <- 1"; "let step: int list -> unit = pick o" ] do
                let source = fsMethod "(o: int ref) (pick: int ref -> int list -> unit)" [ step; "let go (k: int) ="; "    step[k]"; "    let n = o.Value"; "    n"; "go 1" ]
                Check.equal (commuteIn source "go" 0 1) (false, false) step
            let recursive = fsMethod "(o: int ref)" [ "let rec step (ns: int list) = o.Value <- 1"; "and go (k: int) ="; "    step[k]"; "    let n = o.Value"; "    n"; "go 1" ]
            Check.equal (commuteIn recursive "go" 0 1) (false, false) "let rec"
        }
        test "F#: what a lazy value's pattern hands an active pattern may change when it is forced" {
            let source = fsMethod "l" [ "let z = lazy 1"; "let k = match l with Foo (Lazy (Bar total)) -> 1 | _ -> z.Value"; "let n = total"; "k + n" ]
            Check.equal (commuteIn source "m" 1 2) (false, false) ""
        }
        test "F#: a function that is a parameter may change the module's values wherever it is handed" {
            for parameters, body in [ "(f: int -> unit) (xs: List<int>)", [ "List.iter f xs"; "let n = total"; "n" ]; "f (xs: List<int>)", [ "xs |> List.iter f"; "let n = total"; "f n"; "n" ] ] do
                Check.equal (commuteIn (fsMethod parameters body) "m" 0 1) (false, false) parameters
            let source parameter = "A.fs", $"type A ({parameter}) =\n    let mutable k = 0\n    member _.M (xs: List<int>) =\n        List.iter onDone xs\n        let n = k\n        n\n"
            for parameter in [ "onDone: int -> unit"; "onDone" ] do Check.equal (commuteIn (source parameter) "M" 0 1) (false, false) parameter
            let path, handing = source "onDone: Log"
            Check.equal (commuteIn (path, handing.Replace("List.iter onDone xs", "xs.Add onDone").Replace ("List<int>", "ResizeArray<Log>")) "M" 0 1) (true, true) "no function"
        }
        test "F#: a value handed to a function of FSharp.Core's that calls it may change the module's values" {
            for parameters, first, call in
                [ "(o: Order) (xs: int list)", "let f: int -> unit = o.Callback", "List.iter f xs"
                  "(o: Order) (xs: int list)", "let f = o.Callback", "List.iter f xs"
                  "(o: Order) (xs: int list)", "let f = o.Callback", "xs |> Seq.map string |> Seq.iter f"
                  "(o: Order) (xs: int list)", "let f = o.Callback", "f |> List.iter <| xs"
                  "(o: Order) (xs: int list)", "let f = o.Callback", "Option.defaultWith f None"
                  "(o: Order) (xs: int list)", "let f = o.Callback", "let k = List.fold f 0 xs"
                  "(o: Order) (xs: int list)", "let f = o.Callback", "lock o f"
                  "(o: Order) (xs: int list)", "let f = add 1", "List.iter f xs"
                  "(o: Order) (xs: int list)", "()", "List.iter o.Callback xs"
                  "(o: Order) (xs: int list)", "()", "List.iter (o.Handler 1) xs"
                  "(hs: (int -> unit) list) (xs: int list)", "()", "List.iter (List.head hs) xs" ] do
                Check.equal (commuteIn (fsMethod parameters [ first; call; "let n = total"; "n" ]) "m" 1 2) (false, false) $"{first}; {call}"
        }
        test "F#: a parameter whose type abbreviates a function's may change the instance when FSharp.Core calls it" {
            let source = "A.fs", "type Handler = int -> unit\ntype A (onDone: Handler) =\n    let mutable k = 0\n    member _.M (xs: List<int>) =\n        List.iter onDone xs\n        let n = k\n        n\n"
            Check.equal (commuteIn source "M" 0 1) (false, false) ""
        }
        test "F#: a function made of a local may change that local when FSharp.Core calls it" {
            let source = fsMethod "(o: Order) (xs: int list)" [ "let f = add o"; "List.iter f xs"; "let n = o.Total"; "n" ]
            Check.equal (commuteIn source "m" 1 2) (false, false) ""
        }
        test "F#: a local with a function's type may change the module's values wherever it is handed" {
            let source = fsMethod "(o: Order) (log: Log)" [ "let f: int -> unit = o.Callback"; "log.Each f"; "let n = total"; "n" ]
            Check.equal (commuteIn source "m" 1 2) (false, false) ""
        }
        test "F#: what FSharp.Core's functions are handed changes nothing when the file shows that" {
            for call in
                [ "let k = List.map string xs"; "let k = List.map (fun x -> x + 1) xs"; "let k = List.map ((+) 1) xs"; "let k = List.map (max 1) xs"; "let k = List.map String.length ys"
                  "let k = List.map Some xs"; "let k = List.map (List.map string) zs"; "let k = List.sum xs"; "let k = List.length xs"
                  "let k = float seed"; "let k = List.fold (+) seed xs"; "let k = Option.defaultValue seed None" ] do
                Check.equal (commuteIn (fsMethod "(xs: int list) (ys: string list) (zs: int list list) (seed: int)" [ call; "let n = total"; "n" ]) "m" 0 1) (true, true) call
        }
        test "F#: a list indexed elsewhere is no function where it is handed on" {
            for xs, index in [ "int list", "xs[0]"; "int list", "xs.[0]"; "int[]", "xs[0]"; "Map<string list, int>", "xs[[]]" ] do
                let source = fsMethod $"(xs: {xs}) (runner: Runner)" [ "runner.Take xs"; "let n = total"; $"{index} + n" ]
                Check.equal (commuteIn source "m" 0 1) (true, true) $"{xs} {index}"
            let table = fsMethod "(fs: (int -> unit) list) (runner: Runner)" [ "runner.Take fs"; "let n = total"; "fs[0] n"; "n" ]
            Check.equal (commuteIn table "m" 0 1) (false, false) "what it holds is called"
            for f, calls in [ "f", "f[1]"; "(f: (int -> unit) list)", "let g = f[0] in g n"; "(f: Handler list)", "let g = f[0] in g n"
                              "(f: (int list -> unit) list)", "runner.Each f[0]"; "(f: (int list -> unit)[])", "let r = Some f[0] in runner.Go r"
                              "(f: Map<int, int list -> unit>)", "runner.Each f[0]"; "(f: Handler)", "f[1]" ] do
                let source = fsMethod $"{f} (runner: Runner)" [ "runner.Take f"; "let n = total"; calls; "()" ]
                Check.equal (commuteIn source "m" 0 1) (false, false) $"{f} {calls}"
        }
        test "F#: a function that FSharp.Core's functions pass on or give back may change the module's values" {
            for call in
                [ "List.iter2 (|>) xs hs"; "List.iter2 (<|) hs xs"; "List.iter2 List.iter hs xss"; "let k = List.fold (|>) 1 fs"; "List.iter (printfn \"%t\") ts"
                  "id f 1"; "List.head hs 1"; "(List.head hs) 1"; "1 |> List.head hs"; "Map.find 1 hm 2"; "List.reduce (>>) fs 1 |> ignore" ] do
                let parameters = "(xs: int list) (xss: int list list) (hs: (int -> unit) list) (fs: (int -> int) list) (ts: (System.IO.TextWriter -> unit) list) (hm: Map<int, int -> unit>) (f: int -> unit)"
                Check.equal (commuteIn (fsMethod parameters [ call; "let n = total"; "n" ]) "m" 0 1) (false, false) call
        }
        test "F#: a local function changes no local its own names hide" {
            for save in
                [ "let save (o: Order) = o.Total <- 1"; "let save = fun (o: Order) -> o.Total <- 1"; "let save q = (let o: Order = q in o.Total <- 1)"
                  "let save q = match Some q with Some (o: Order) -> o.Total <- 1 | None -> ()"; "let save q = for (o: Order) in [ q ] do o.Total <- 1" ] do
                Check.equal (commuteIn (fsMethod "(o: Order) (p: Order)" [ save; "save p"; "let n = o.Total"; "n" ]) "m" 1 2) (true, true) save
        }
        test "F#: a local function may change a local it uses beside or before one it hides it with" {
            for save in
                [ "let save q = o.Total <- 1"; "let save q = (o.Total <- 1; let o: Order = q in o.Total <- 2)"; "let save q = (let o = o in o.Total <- 1)"
                  "let save q = match Some q with Some (o: Order) -> o.Total <- 1 | None -> o.Total <- 1"; "let save q = match q with By o n -> n | _ -> 0" ] do
                Check.equal (commuteIn (fsMethod "(o: Order) (p: Order)" [ save; "save p"; "let n = o.Total"; "n" ]) "m" 1 2) (false, false) save
        }
        test "F#: a type's static member is one place, and its code may change it, however the type is written" {
            let source body = "A.fs", "module Shop\nlet mutable total = 0\ntype G<'T> () =\n    static let mutable hits = 0\n    do total <- total + 1\n    static member Hits with get () = hits and set v = hits <- v\n    static member Reset () = hits <- 0\n    static member M (o: Order) =\n" + String.concat "" [ for l in body -> $"        {l}\n" ]
            for a, b in [ "G<'T>.Reset ()", "hits"; "G<'T>.Hits <- 1", "hits"; "G<'T>.Hits <- 1", "G<'T>.Hits"; "G.Reset ()", "hits"; "let c = new G<int> ()", "total"; "let c = G<int> ()", "total"; "o.Done.Add G<int>.Reset", "o.Total" ] do
                Check.equal (commuteIn (source [ a; $"let n = {b}"; "n" ]) "M" 0 1) (false, false) $"{a} {b}"
        }
        test "F#: a pattern's names are its own unless an active pattern may be given them" {
            let source pattern = "A.fs", $"module Shop\nlet mutable total = 0\nlet bump () = total <- 1\nlet (|Int|_|) (s: string) = parse s\nlet (|Even|Odd|) = function 0 -> Even | _ -> Odd\nlet (|DivBy|_|) d n = divide d n\nlet m x =\n    bump ()\n    let k = match x with {pattern} -> 1 | _ -> 0\n    k\n"
            for pattern in [ "Int n"; "Even"; "Failure text"; "Paid amount" ] do Check.equal (commuteIn (source pattern) "m" 0 1) (true, true) pattern
            for pattern in [ "DivBy total"; "DivBy total n"; "Over total" ] do Check.equal (commuteIn (source pattern) "m" 0 1) (false, false) pattern
        }
        test "F#: a capitalized value is a place, though a case is none" {
            let source body = "A.fs", "module Shop\nlet mutable Count = 0\nlet Table = [| 1; 2 |]\nlet lower = Map.ofList [ 1, 2 ]\ntype Email = Email of string\nmodule Email =\n    let empty = Email \"\"\nlet m (o: Order) =\n" + String.concat "" [ for l in body -> $"    {l}\n" ] + "    n\n"
            for a, b in [ "Count <- 1", "Count"; "Table[1] <- 2", "Table[1]"; "System.Array.Sort Table", "Table[0]" ] do
                Check.equal (commuteIn (source [ a; $"let n = {b}" ]) "m" 0 1) (false, false) a
            for a in [ "let n = Email \"x\""; "let n = lower[1]" ] do
                Check.equal (commuteIn (source [ a; "o.Total <- 1" ]) "m" 0 1) (true, true) a
        }
        test "F#: a constructor may throw, though a case has its name" {
            let source = "A.fs", "module Shop\ntype Event = Made of int | Gone\ntype Made (n: int) =\n    do if n < 0 then failwith \"\"\n    member _.N = n\nlet m (o: Order) n =\n    let e = Made (n)\n    o.Total <- 1\n    e\n"
            Check.equal (commuteIn source "m" 0 1) (false, false) ""
        }
        test "F#: a match on cases the file declares may have none that fits" {
            let source cases = "A.fs", $"module Shop\ntype Status = {cases}\nlet m (o: Order) (s: Status) =\n    let k = match s with Ok -> 1 | Error -> 2\n    o.Total <- 5\n    k\n"
            Check.equal (commuteIn (source "Ok | Error | Pending") "m" 0 1) (false, false) ""
        }
        test "F#: an operator or sizeof the file declares runs its code" {
            let source declared value = "A.fs", $"module Shop\nlet mutable total = 0\nlet {declared}\nlet m () =\n    let k = {value}\n    let n = total\n    k - n\n"
            for declared, value in [ "(+) = combine", "1 + 2"; "sizeof (x: int) = (total <- x; 4)", "sizeof 3" ] do
                Check.equal (commuteIn (source declared value) "m" 0 1) (false, false) declared
        }
        test "F#: a module's list of functions may change its values when handed on" {
            let source items = "A.fs", $"module Shop\nlet mutable total = 0\nlet bump () = total <- 1\nlet steps = {items}\nlet m (r: Runner) =\n    r.RunAll steps\n    let n = total\n    n\n"
            Check.equal (commuteIn (source "[ bump ]") "m" 0 1) (false, false) "functions"
            Check.equal (commuteIn (source "[ 1; 2 ]") "m" 0 1) (true, true) "numbers"
        }
        test "F#: a local function's code reaches the values around it as it does the module's" {
            let source body = "A.fs", "module A\nlet m (o: Order) (xs: List<int>) =\n    let cell = ref 0\n    let step () = cell.Value <- 1\n    let g (k: Order) =\n" + String.concat "" [ for l in body -> $"        {l}\n" ] + "    g o\n"
            for call in [ "step ()"; "List.iter step xs"; "cell.Value <- 2" ] do
                Check.equal (commuteIn (source [ call; "let n = cell.Value"; "n" ]) "g" 0 1) (false, false) call
            Check.equal (commuteIn (source [ "let n = cell.Value"; "let j = k.Total"; "n" ]) "g" 0 1) (true, true) "two reads"
        }
    ]

[<Tests>]
let gaps = testList "effects of unseen code" (csGaps @ csApart @ fsApart @ fsCeApart @ vbPairs)
