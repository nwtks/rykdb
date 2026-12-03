// ===========================================================================
// PlanBuilderPredicates — WHERE述語の分類、走査、残り述語の組み立て。
// ===========================================================================

namespace RykDb.Core

/// WHERE述語を参照テーブルの数で分類したもの。
type internal ClassifiedPredicates =
    {
        /// 述語と参照テーブル集合（判定できないときはNone）の対。
        All: (Expr * Set<string> option) list
        /// 2つ以上のテーブルを参照する述語（結合順の解析で取り込む）。
        JoinPredicates: (Set<string> * Expr) list
        /// 参照テーブルが空の述語（FROMなしのときだけ先頭に張る）。
        ConstantPreds: Expr list
        /// 参照集合を判定できなかった述語（最後にFilterで張る）。
        UnmovablePreds: Expr list
    }

/// 束縛・分類・統計・LEFT JOIN情報。
type internal BindingSetup =
    {
        Classified: ClassifiedPredicates
        StatsOf: string -> TableStats option
        LeftRightTables: Set<string>
        LeftRightPreds: Expr list
        JoinPredicates: (Set<string> * Expr) array
    }

module internal PlanBuilderPredicates =
    /// 述語と参照テーブル集合の対を作る。
    let private classifiedOf (bindingNames: Set<string>) (predicates: Expr list) =
        predicates
        |> List.map (fun p ->
            let refs =
                JoinPlanning.referencedTables p
                |> Option.filter (fun s -> Set.isSubset s bindingNames)

            p, refs)

    /// 複数テーブルを参照する述語。
    let private joinPredsOf (classified: (Expr * Set<string> option) list) =
        classified
        |> List.choose (fun (p, refs) ->
            match refs with
            | Some s when Set.count s >= 2 -> Some(s, p)
            | _ -> None)

    /// 参照テーブルが空の述語。
    let private constantPredsOf (classified: (Expr * Set<string> option) list) =
        classified
        |> List.choose (fun (p, refs) ->
            match refs with
            | Some s when Set.isEmpty s -> Some p
            | _ -> None)

    /// 参照集合を判定できなかった述語。
    let private unmovablePredsOf (classified: (Expr * Set<string> option) list) =
        classified
        |> List.choose (fun (p, refs) ->
            match refs with
            | None -> Some p
            | _ -> None)

    /// WHEREを述語ごとに分類する。
    let private classifyPredicates (bindingNames: Set<string>) (predicates: Expr list) =
        let classified = classifiedOf bindingNames predicates

        {
            All = classified
            JoinPredicates = joinPredsOf classified
            ConstantPreds = constantPredsOf classified
            UnmovablePreds = unmovablePredsOf classified
        }

    /// LEFT JOINの右側になるテーブル名（小文字）の集合。
    let private leftRightTableNames (bindings: SourceBinding list) (stmt: SelectStatement) =
        stmt.Joins
        |> List.indexed
        |> List.choose (fun (i, j) ->
            if j.Kind = JoinKind.Left then
                Some(JoinPlanning.lowerName bindings.[i + 1])
            else
                None)
        |> Set.ofList

    /// LEFT JOINの右側テーブルに割り当てる述語
    /// （LEFT JOINの右にWHEREを置くとNULL拡張行の扱いが変わるので置けない）。
    let private leftRightPredicates (classified: ClassifiedPredicates) (leftRightTables: Set<string>) =
        List.filter (fun b -> Set.contains (JoinPlanning.lowerName b) leftRightTables)
        >> List.collect (fun b -> JoinPlanning.localPreds (JoinPlanning.bindingName b) classified.All)

    /// 束縛に割り当てるローカル述語（先頭なら定数述語も）。
    let private localPredsForOf (classified: ClassifiedPredicates) (i: int) (b: SourceBinding) =
        let local = JoinPlanning.localPreds (JoinPlanning.bindingName b) classified.All
        if i = 0 then local @ classified.ConstantPreds else local

    /// 各束縛の走査に割り当てる述語。
    /// 先頭の束縛には定数述語も割り当てる（それ以外の置き場が無いため）。
    let private scanPredicates
        (classified: ClassifiedPredicates)
        (leftRightTables: Set<string>)
        (i: int)
        (b: SourceBinding)
        =
        if Set.contains (JoinPlanning.lowerName b) leftRightTables then
            []
        else
            localPredsForOf classified i b

    /// 束縛から統計を引く（実テーブルだけ）。
    let private statsOfBinding (ctx: ExecContext) (b: SourceBinding) =
        match b with
        | Base tb -> Catalog.findStats tb.RealName ctx.Catalog
        | DerivedSource _ -> None

    /// 統計の参照（実テーブルだけ。派生テーブルはNone）。
    let private statsLookup (ctx: ExecContext) (name: string) =
        List.tryFind (fun b -> Catalog.eqName (JoinPlanning.bindingName b) name)
        >> Option.bind (statsOfBinding ctx)

    /// 束縛名から統計を引く（ctxとbindingsを明示的に受け取る）。
    let private statsLookupFor (ctx: ExecContext) (bindings: SourceBinding list) (name: string) =
        statsLookup ctx name bindings

    /// WHEREを修飾して連言へ分解する。
    let qualifiedPredicatesOf (allSchema: Schema) (stmt: SelectStatement) =
        match stmt.Where with
        | None -> ret []
        | Some w -> Binder.qualify allSchema w |> Result.map Predicate.splitConjuncts

    /// 束縛から走査を組み立てる。
    let private scansOf
        (ctx: ExecContext)
        (classified: ClassifiedPredicates)
        (leftRightTables: Set<string>)
        (bindings: SourceBinding list)
        =
        bindings
        |> List.mapi (fun i b -> JoinPlanning.buildScan ctx.Catalog (scanPredicates classified leftRightTables i b) b)
        |> all

    /// 結合に取り込まれなかったWHERE述語。
    let private unusedJoinPredsOf (joinPredicates: (Set<string> * Expr) array) (usedJoinPredicates: Set<int>) =
        joinPredicates
        |> Array.indexed
        |> Array.choose (fun (k, (_, p)) -> if Set.contains k usedJoinPredicates then None else Some p)
        |> Array.toList

    /// 結合で取り込めなかった述語を集める（最後に1つのFilterにまとめる）。
    let private leftoverPredicates
        (classified: ClassifiedPredicates)
        (leftRightPreds: Expr list)
        (joinPredicates: (Set<string> * Expr) array)
        (usedJoinPredicates: Set<int>)
        =
        classified.UnmovablePreds
        @ leftRightPreds
        @ unusedJoinPredsOf joinPredicates usedJoinPredicates

    /// 束縛の参照名集合。
    let private bindingNamesOf (bindings: SourceBinding list) =
        bindings |> List.map JoinPlanning.lowerName |> Set.ofList

    /// 束縛・分類・統計・LEFT JOIN情報をまとめる。
    let bindingSetupOf
        (ctx: ExecContext)
        (bindings: SourceBinding list)
        (predicates: Expr list)
        (stmt: SelectStatement)
        =
        let bindingNames = bindingNamesOf bindings
        let classified = classifyPredicates bindingNames predicates
        let statsOf = statsLookupFor ctx bindings
        let leftRightTables = leftRightTableNames bindings stmt
        let leftRightPreds = leftRightPredicates classified leftRightTables bindings
        let joinPredicates = List.toArray classified.JoinPredicates

        {
            Classified = classified
            StatsOf = statsOf
            LeftRightTables = leftRightTables
            LeftRightPreds = leftRightPreds
            JoinPredicates = joinPredicates
        }

    /// 走査の推定行数を並べる。
    let private estimatesOf (scans: Logical array) (statsOf: string -> TableStats option) =
        scans |> Array.map (CostModel.estimateRowsWith statsOf)

    /// FROMがないときだけ定数述語を残す。
    let private constantPredsFor (bindings: SourceBinding list) (classified: ClassifiedPredicates) remaining =
        if List.isEmpty bindings then
            remaining @ classified.ConstantPreds
        else
            remaining

    /// 残り述語を求める（FROMなしなら定数述語も）。
    let remainingPredicatesOf (setup: BindingSetup) (bindings: SourceBinding list) (used: Set<int>) =
        leftoverPredicates setup.Classified setup.LeftRightPreds setup.JoinPredicates used
        |> constantPredsFor bindings setup.Classified

    /// 走査と推定行数を組み立てる。
    let scansAndEstimatesOf (ctx: ExecContext) (setup: BindingSetup) (bindings: SourceBinding list) =
        result {
            let! scans = scansOf ctx setup.Classified setup.LeftRightTables bindings
            let scans' = List.toArray scans
            return scans', estimatesOf scans' setup.StatsOf
        }
