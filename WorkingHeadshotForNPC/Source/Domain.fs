namespace PedHeadAim.Source

open System.Numerics
open StandardGameOperations.Source

[<Struct>]
type BoneTag = private BoneTag of uint16

[<RequireQualifiedAccess>]
module BoneTag =
    let value (BoneTag value) = value
    let ofValue value = BoneTag value

    let Head = BoneTag 0x796Eus
    let IkHead = BoneTag 0x322Cus
    let FacialRoot = BoneTag 0xFE2Cus
    let LeftEye = BoneTag 0x62ACus
    let RightEye = BoneTag 0x6B52us
    let LeftCheek = BoneTag 0x542Eus
    let RightCheek = BoneTag 0x4B88us
    let BrowCenter = BoneTag 0x9149us
    let Jaw = BoneTag 0xB4A0us

type internal HeadAnchorSnapshot =
    { SkelHead: Vector3 option
      IkHead: Vector3 option
      FacialRoot: Vector3 option
      LeftEye: Vector3 option
      RightEye: Vector3 option
      LeftCheek: Vector3 option
      RightCheek: Vector3 option
      BrowCenter: Vector3 option
      Jaw: Vector3 option }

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
      SourcePosition: Vector3
      Target: Ped option
      TargetAddress: uint64 option
      mutable ImpactSequence: uint64 option
      mutable ImpactPosition: Vector3 option
      mutable HeadDamageSettled: bool }

type HeadshotSettlement =
    { ShotSequence: uint64
      Shooter: Ped
      Target: Ped
      AdditionalDamage: int }

[<RequireQualifiedAccess>]
type internal AimWindowStage =
    | WaitingForAttackWindow
    | Positioning
    | HeadTrackWindow

[<Struct>]
type internal AimWindowProbe =
    { GetUpTaskActive: bool
      FallAndGetUpTaskActive: bool
      GunTaskActive: bool
      VehicleGunTaskActive: bool
      VehicleMountedWeaponTaskActive: bool
      AimFromGroundActive: bool
      AimGunVehicleDriveByActive: bool
      ShootAtTargetActive: bool
      MoveWithinAttackWindowActive: bool
      CombatActive: bool
      ThreatResponseActive: bool
      WeaponInHand: bool
      ReadyToShoot: bool
      Ragdoll: bool
      GettingUp: bool }