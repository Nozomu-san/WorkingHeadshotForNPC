namespace PedHeadAim.Source

open StandardGameOperations.Source

[<Struct>]
type BoneTag = private BoneTag of uint16

[<RequireQualifiedAccess>]
module BoneTag =
    let value (BoneTag value) = value
    let ofValue value = BoneTag value

    let Head = BoneTag 0x796Eus

type AimRelation =
    { Shooter: Ped
      ShooterAddress: uint64
      Target: Ped
      TargetAddress: uint64
      TargetBone: BoneTag
      SourceSequence: uint64
      SourcePerformanceCounter: int64 }

type ShotToken =
    { Sequence: uint64
      PerformanceCounter: int64
      Shooter: Ped
      ShooterAddress: uint64
      WeaponHash: uint32
      Target: Ped option
      TargetAddress: uint64 option
      mutable HeadDamageSettled: bool }

type HeadshotSettlement =
    { ShotSequence: uint64
      Shooter: Ped
      Target: Ped
      AdditionalDamage: int }