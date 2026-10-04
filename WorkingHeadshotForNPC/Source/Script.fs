namespace PedHeadAim.Source

open System
open System.IO
open System.Threading.Tasks
open CommunityScriptHookVDotNetCore.Source
open LowLevelEvents.Source
open StandardGameOperations.Source

[<Sealed>]
type PedHeadAimScript() =
    inherit Script4()

    let mutable runtime: PedHeadAimRuntime option = None
    let mutable diagnostics: LongRangeDiagnostics option = None
    let mutable aimedAt: ILowLevelSubscription<GunAimedAtEvent> option = None
    let mutable gunShots: ILowLevelSubscription<GunShotEvent> option = None
    let mutable bulletImpacts: ILowLevelSubscription<BulletImpactEvent> option = None
    let mutable nearMisses: ILowLevelSubscription<GunShotWhizzedByEvent> option = None
    let mutable meleeActions: ILowLevelSubscription<MeleeActionEvent> option = None
    let mutable damages: ILowLevelSubscription<EntityDamageEvent> option = None

    let maximumEventsPerTick = 256
    let eventStreamCount = 6
    let mutable nextEventStream = 0

    let tryProcessOne (value: PedHeadAimRuntime) =
        let mutable attempts = 0
        let mutable processed = false

        while attempts < eventStreamCount && not processed do
            let stream = nextEventStream
            nextEventStream <- (nextEventStream + 1) % eventStreamCount

            processed <-
                match stream with
                | 0 ->
                    match aimedAt with
                    | Some subscription ->
                        let mutable event = Unchecked.defaultof<GunAimedAtEvent>
                        if subscription.TryRead(&event) then
                            value.ObserveAim(event) |> ignore
                            true
                        else
                            false
                    | None -> false
                | 1 ->
                    match damages with
                    | Some subscription ->
                        let mutable event = Unchecked.defaultof<EntityDamageEvent>
                        if subscription.TryRead(&event) then
                            value.ObserveDamage(event)
                            true
                        else
                            false
                    | None -> false
                | 2 ->
                    match gunShots with
                    | Some subscription ->
                        let mutable event = Unchecked.defaultof<GunShotEvent>
                        if subscription.TryRead(&event) then
                            value.ObserveShot(event)
                            true
                        else
                            false
                    | None -> false
                | 3 ->
                    match bulletImpacts with
                    | Some subscription ->
                        let mutable event = Unchecked.defaultof<BulletImpactEvent>
                        if subscription.TryRead(&event) then
                            value.ObserveImpact(event)
                            true
                        else
                            false
                    | None -> false
                | 4 ->
                    match nearMisses with
                    | Some subscription ->
                        let mutable event = Unchecked.defaultof<GunShotWhizzedByEvent>
                        if subscription.TryRead(&event) then
                            value.ObserveNearMiss(event)
                            true
                        else
                            false
                    | None -> false
                | _ ->
                    match meleeActions with
                    | Some subscription ->
                        let mutable event = Unchecked.defaultof<MeleeActionEvent>
                        if subscription.TryRead(&event) then
                            value.ObserveMelee(event)
                            true
                        else
                            false
                    | None -> false

            attempts <- attempts + 1

        processed

    override _.OnStartAsync(context: ScriptStartContext) : Task =
        task {
            context.CancellationToken.ThrowIfCancellationRequested()

            let game =
                context.Services.GetRequired<IStandardGameOperations>()
            let weaponEvents =
                context.Services.GetRequired<ILowLevelWeaponEventStream>()
            let combatEvents =
                context.Services.GetRequired<ILowLevelCombatEventStream>()
            let damageEvents =
                context.Services.GetRequired<ILowLevelDamageStream>()
            let environment =
                context.Services.GetRequired<IScriptEnvironment>()
            let diagnosticPath =
                Path.Combine(
                    Path.GetFullPath(environment.ScriptsDirectory),
                    "WorkingHeadshotForNPC.log")
            let diagnostic =
                new LongRangeDiagnostics(diagnosticPath)

            let! loaded =
                Configuration.loadAsync
                    environment.ScriptsDirectory
                    context.CancellationToken

            for issue in loaded.Issues do
                diagnostic.RecordConfigurationIssue(
                    string issue.Severity,
                    issue.Message)

            let value =
                PedHeadAimRuntime(
                    game.Peds,
                    game.Combat,
                    game.Ballistics,
                    game.Weapons,
                    game.Damage,
                    loaded.Configuration,
                    diagnostic)

            let aimSubscription =
                weaponEvents.SubscribeGunAimedAt(2048)
            let shotSubscription =
                weaponEvents.SubscribeGunShots(2048)
            let impactSubscription =
                weaponEvents.SubscribeBulletImpacts(2048)
            let nearMissSubscription =
                weaponEvents.SubscribeGunShotWhizzedBy(2048)
            let meleeSubscription =
                combatEvents.SubscribeMeleeActions(2048)
            let damageSubscription =
                damageEvents.SubscribeDamage(2048)
            runtime <- Some value
            diagnostics <- Some diagnostic
            aimedAt <- Some aimSubscription
            gunShots <- Some shotSubscription
            bulletImpacts <- Some impactSubscription
            nearMisses <- Some nearMissSubscription
            meleeActions <- Some meleeSubscription
            damages <- Some damageSubscription
        } :> Task

    override _.OnTick(_context: ScriptTickContext) =
        match runtime with
        | Some value ->
            value.AdvanceHeadTrackWindows()

            let mutable remaining = maximumEventsPerTick
            let mutable continueProcessing = true
            while remaining > 0 && continueProcessing do
                if tryProcessOne value then
                    remaining <- remaining - 1
                else
                    continueProcessing <- false

            value.AdvanceHeadTrackWindows()
        | None -> ()

    override _.OnStopAsync(_context: ScriptStopContext) : Task =
        match aimedAt with
        | Some subscription -> subscription.Dispose()
        | None -> ()

        aimedAt <- None

        match gunShots with
        | Some subscription -> subscription.Dispose()
        | None -> ()

        gunShots <- None

        match bulletImpacts with
        | Some subscription -> subscription.Dispose()
        | None -> ()

        bulletImpacts <- None

        match nearMisses with
        | Some subscription -> subscription.Dispose()
        | None -> ()

        nearMisses <- None

        match meleeActions with
        | Some subscription -> subscription.Dispose()
        | None -> ()

        meleeActions <- None

        match damages with
        | Some subscription -> subscription.Dispose()
        | None -> ()

        damages <- None

        match runtime with
        | Some value -> value.Clear()
        | None -> ()

        runtime <- None

        match diagnostics with
        | Some value -> (value :> IDisposable).Dispose()
        | None -> ()

        diagnostics <- None
        Task.CompletedTask