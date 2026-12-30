namespace WorkingHeadshotForNPC.Source

open System.Collections.Generic
open System.Numerics
open Alloc8orStandardNatives.Source
open StandardGameOperations.Source

[<Sealed>]
type internal HeadAim(game: IStandardGameOperations, headTargetRatio: single) =
    let gunTasks = [| 290; 200; 295; 4 |]
    let aimed = Dictionary<int, Ped>()

    let send (shooter: Ped) (target: Ped) (offset: Vector3) =
        StandardNatives.SET_DRIVEBY_TASK_TARGET(
            Alloc8orStandardNatives.Source.Ped(shooter.Value),
            Alloc8orStandardNatives.Source.Ped(target.Value),
            Alloc8orStandardNatives.Source.Vehicle(0),
            offset.X,
            offset.Y,
            offset.Z)

    let findOffset (target: Ped) =
        let ped = Alloc8orStandardNatives.Source.Ped(target.Value)
        let entity = Alloc8orStandardNatives.Source.Entity(target.Value)
        let bone tag = StandardNatives.GET_PED_BONE_COORDS(ped, int tag, 0.0f, 0.0f, 0.0f)
        let toLocal (position: Vector3) =
            StandardNatives.GET_OFFSET_FROM_ENTITY_GIVEN_WORLD_COORDS(entity, position.X, position.Y, position.Z)
        let chest = bone BoneTag.Chest
        toLocal (chest + (bone BoneTag.Head - chest) * headTargetRatio) - toLocal chest

    member _.IsMoved(shooter: Ped, target: int) =
        match aimed.TryGetValue(shooter.Value) with
        | true, known -> target = 0 || known.Value = target
        | _ -> false

    member _.IsUsingGun(shooter: Ped) =
        gunTasks |> Array.exists (fun task -> game.Peds.IsTaskActive(shooter, task))

    member _.TryMove(shooter: Ped, target: Ped) =
        let offset = findOffset target
        if Vector.isFinite offset && offset <> Vector3.Zero then
            send shooter target offset
            aimed[shooter.Value] <- target
            true
        else
            false

    member _.Reset() =
        for KeyValue(handle, known) in aimed do
            let shooter = Ped(handle)
            if game.Peds.IsLivingHuman(shooter) then
                let mutable target = Ped(0)
                let current = if game.Combat.TryGetTarget(shooter, &target) then target else known
                if game.Entities.IsValid(current) then send shooter current Vector3.Zero
        aimed.Clear()