namespace PedHeadAim.Source

open System
open System.Threading.Tasks
open CommunityScriptHookVDotNetCore.Source
open LowLevelEvents.Source
open StandardGameOperations.Source

[<Sealed>]
type PedHeadAimScript() =
    inherit Script4()

    let mutable runtime: PedHeadAimRuntime option = None
    let mutable aimListener: ILowLevelListenerSubscription option = None
    let mutable gunShots: ILowLevelSubscription<GunShotEvent> option = None
    let mutable nearMisses: ILowLevelSubscription<GunShotWhizzedByEvent> option = None
    let mutable damages: ILowLevelSubscription<EntityDamageEvent> option = None
    override _.OnStartAsync(context: ScriptStartContext) : Task =
        context.CancellationToken.ThrowIfCancellationRequested()

        let game =
            context.Services.GetRequired<IStandardGameOperations>()
        let weaponEvents =
            context.Services.GetRequired<ILowLevelWeaponEventStream>()
        let damageEvents =
            context.Services.GetRequired<ILowLevelDamageStream>()

        let value =
            PedHeadAimRuntime(
                game.Entities,
                game.Peds,
                game.Combat,
                game.Ballistics,
                game.Weapons,
                game.Damage)

        let listener =
            weaponEvents.ListenGunAimedAt(
                Action<GunAimedAtEvent>(fun event ->
                    value.ObserveAim(event) |> ignore))
        let shotSubscription =
            weaponEvents.SubscribeGunShots(2048)
        let nearMissSubscription =
            weaponEvents.SubscribeGunShotWhizzedBy(2048)
        let damageSubscription =
            damageEvents.SubscribeDamage(2048)

        runtime <- Some value
        aimListener <- Some listener
        gunShots <- Some shotSubscription
        nearMisses <- Some nearMissSubscription
        damages <- Some damageSubscription

        Task.CompletedTask

    override _.OnTick(_context: ScriptTickContext) =
        match runtime with
        | Some value ->
            match gunShots with
            | Some subscription ->
                let mutable shot = Unchecked.defaultof<GunShotEvent>

                while subscription.TryRead(&shot) do
                    value.ObserveShot(shot)
            | None -> ()

            match nearMisses with
            | Some subscription ->
                let mutable nearMiss =
                    Unchecked.defaultof<GunShotWhizzedByEvent>

                while subscription.TryRead(&nearMiss) do
                    value.ObserveNearMiss(nearMiss)
            | None -> ()

            match damages with
            | Some subscription ->
                let mutable damageEvent =
                    Unchecked.defaultof<EntityDamageEvent>

                while subscription.TryRead(&damageEvent) do
                    value.ObserveDamage(damageEvent)
            | None -> ()

            value.Advance()
        | None -> ()

    override _.OnStopAsync(_context: ScriptStopContext) : Task =
        match aimListener with
        | Some listener -> listener.Dispose()
        | None -> ()

        aimListener <- None

        match gunShots with
        | Some subscription -> subscription.Dispose()
        | None -> ()

        gunShots <- None

        match nearMisses with
        | Some subscription -> subscription.Dispose()
        | None -> ()

        nearMisses <- None

        match damages with
        | Some subscription -> subscription.Dispose()
        | None -> ()

        damages <- None

        match runtime with
        | Some value -> value.Clear()
        | None -> ()

        runtime <- None
        Task.CompletedTask