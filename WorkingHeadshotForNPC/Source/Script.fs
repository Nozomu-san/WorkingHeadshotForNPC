namespace WorkingHeadshotForNPC.Source

open System
open System.IO
open System.Threading.Tasks
open CommunityScriptHookVDotNetCore.Source
open LowLevelEvents.Source
open StandardGameOperations.Source
open StandardJsonConfiguration.Source

[<Sealed>]
type PedHeadAimScript() =
    inherit Script4()

    let source = "WorkingHeadshotForNPC"
    let mutable runtime: PedHeadAimRuntime option = None
    let mutable log: HeadshotLog option = None
    let mutable commands: IDisposable list = []
    let mutable now = TimeSpan.Zero
    let mutable offered = false
    let mutable services: IScriptServices option = None

    let offerCommands (runtime: PedHeadAimRuntime) (source: IScriptServices) =
        match source.TryGet<IRuntimeCommands>(), source.TryGet<IStandardGameOperations>() with
        | (true, console), (true, game) ->
            let orPlayer (target: Nullable<Ped>) = if target.HasValue then target.Value else game.Peds.GetPlayerPed()
            let attack = Func<Ped, Nullable<Ped>, string>(fun shooter target -> runtime.AttackHead(shooter, orPlayer target))
            let fire = Func<Ped, Nullable<Ped>, string>(fun shooter target -> runtime.FireAtHead(shooter, orPlayer target))
            let brawl =
                Func<Nullable<single>, Nullable<uint32>, Nullable<single>, string>(fun radius weapon distance ->
                    runtime.StartBrawl(
                        (if radius.HasValue then radius.Value else 60.0f),
                        (if weapon.HasValue then weapon.Value else GameValues.TestWeapon),
                        (if distance.HasValue then distance.Value else 0.0f),
                        now))
            let report = Func<string>(fun () -> runtime.Report)
            commands <-
                [ console.Register(RuntimeCommand.Create("AttackHead", "an NPC fights the target and aims at the head.", attack))
                  console.Register(RuntimeCommand.Create("FireAtHead", "an NPC fires one bullet at the head, as far as its weapon reaches.", fire))
                  console.Register(RuntimeCommand.Create("StartBrawl", "people within the radius (60 m) get a gun and fight each other, at least the given distance apart (0 m).", brawl))
                  console.Register(RuntimeCommand.Create("HeadshotReport", "how many hits were in the head, and why the others were not.", report)) ]
        | _ -> ()

    override _.OnStartAsync(context: ScriptStartContext) : Task =
        task {
            context.CancellationToken.ThrowIfCancellationRequested()
            services <- Some context.Services
            let game = context.Services.GetRequired<IStandardGameOperations>()
            let timeline = context.Services.GetRequired<IShotTimeline>()
            let environment = context.Services.GetRequired<IScriptEnvironment>()
            let diagnostics = context.Services.GetRequired<IRuntimeDiagnosticSink>()

            let! loaded = Configuration.loadAsync environment.ScriptsDirectory context.CancellationToken
            let file =
                new HeadshotLog(
                    Path.Combine(Path.GetFullPath(environment.ScriptsDirectory), source + ".log"),
                    loaded.Configuration.LogEnabled)
            log <- Some file
            for issue in loaded.Issues do
                file.Message $"{issue.Severity}: {issue.Message}"
                match issue.Severity with
                | JsonConfigurationSeverity.Warning -> diagnostics.Warning(source, issue.Message, "Configuration")
                | JsonConfigurationSeverity.Error -> diagnostics.Error(source, issue.Message, "Configuration")
                | _ -> ()

            do! Task.Run(Warmup.prepareMethods, context.CancellationToken)
            runtime <- Some(PedHeadAimRuntime(game, timeline, loaded.Configuration, file))
        }

    override _.OnTick(context: ScriptTickContext) =
        now <- context.ElapsedTime
        match runtime with
        | Some value ->
            if not offered then
                offered <- true
                try services |> Option.iter (offerCommands value)
                with :? InvalidOperationException as problem -> log |> Option.iter (fun file -> file.Message problem.Message)
            value.Advance now
        | None -> ()

    override _.OnStopAsync(_context: ScriptStopContext) : Task =
        for command in commands do command.Dispose()
        commands <- []
        offered <- false
        try
            runtime |> Option.iter (fun value -> value.Stop())
        finally
            runtime <- None
            log |> Option.iter (fun value -> (value :> IDisposable).Dispose())
            log <- None
        Task.CompletedTask