module NoahmpComfortMod

!!! Thermal comfort over the rural tile of a grid cell.
!!!
!!! BEP-BEM already reports UTCI inside the street canyon. This module does the
!!! same for the part of the cell that Noah-MP handles, and it separates the two
!!! surfaces Noah-MP itself distinguishes: the vegetated fraction, where a person
!!! stands under the canopy, and the bare fraction, where the sky is open. A park
!!! and the lawn beside it are not the same radiative environment, and a single
!!! cell mean would hide the difference the vegetation makes.
!!!
!!! Ported from the formulation R. Segura wrote for the monolithic Noah-MP of
!!! earlier WRF releases. The physics is his; what changed is the plumbing, since
!!! WRF v4.8 replaced MODULE_SF_NOAHMPLSM with this modular tree, and the two
!!! source files his patch edited no longer exist. The canopy transmittances he
!!! took from FTDD/FTID/FTII are here RadSwDirTranGrdDir, RadSwDifTranGrdDir and
!!! RadSwDifTranGrdDif, and the ground albedos ALBGRD/ALBGRI are AlbedoGrdDir and
!!! AlbedoGrdDif.
!!!
!!! Every radiative quantity is taken from the Noah-MP state itself rather than
!!! reconstructed here, so the body sees exactly the radiation field the land
!!! surface solved: the same four band fluxes that drove the two-stream canopy
!!! transfer, the same ground and canopy emissivities, the same albedos. Only
!!! the properties of the person -- the shape weights, the clothed-skin
!!! absorptivities and the hemispheric view factors -- are set here, because
!!! Noah-MP has no notion of them.

  use Machine
  use NoahmpVarType
  use ConstantDefineMod
  use module_sf_bep_bem, only : utci_approx_calc

  implicit none

! A standing person seen as a rotationally symmetric body: each of the four
! lateral faces carries 0.22 of the projected area, the top and the bottom 0.06
! each. Same partition the BEP-BEM canyon comfort uses, so the urban and the
! rural index are built on one convention.
  real(kind=kind_noahmp), parameter :: WeightUp      = 0.06
  real(kind=kind_noahmp), parameter :: WeightDown    = 0.06
  real(kind=kind_noahmp), parameter :: WeightLateral = 0.22
! The direct beam on the lateral faces. BEP-BEM gives 0.22 to each of the two
! sunlit faces (the one looking at a wall and the one looking along the
! street); a person in the open has no street direction, so the two faces are
! averaged over the solar azimuth relative to the body: 0.22 x 4/pi. The beam
! is one direction, not a diffuse field, so no sky or canopy view factor
! applies to it (under the canopy its along-path transmittance does).
  real(kind=kind_noahmp), parameter :: WeightBeamLateral = WeightLateral*4.0/ConstPI
! Absorptivity of clothed skin, shortwave and longwave.
  real(kind=kind_noahmp), parameter :: AbsorpSw      = 0.7
  real(kind=kind_noahmp), parameter :: AbsorpLw      = 0.97
! Open ground away from buildings: half the hemisphere is sky, half is ground.
! Under a closed canopy the sky half is taken by foliage instead.
  real(kind=kind_noahmp), parameter :: ViewGround    = 0.5
  real(kind=kind_noahmp), parameter :: ViewSky       = 0.5
  real(kind=kind_noahmp), parameter :: ViewCanopy    = 0.5
! Returned where the index is not defined: no canopy, or a radiation option
! that does not resolve transmission through it.
  real(kind=kind_noahmp), parameter :: Undefined     = -999.0
! Kelvin to Celsius. Deliberately not ConstFreezePoint, which is 273.16, the
! triple point Noah-MP uses for phase change; the scale offset is 273.15.
  real(kind=kind_noahmp), parameter :: KelvinToCelsius = 273.15

  private
  public :: NoahmpComfortMain

contains

  subroutine NoahmpComfortMain(noahmp,                                &
                               MrtBare, MrtLwBare, UtciBare,          &
                               MrtVeg,  MrtLwVeg,  UtciVeg)

! -------------------------------------------------------------------------
! Mean radiant temperature and UTCI for the bare and the vegetated fraction.
! Temperatures come back in degrees Celsius, as UTCI itself is reported.
! -------------------------------------------------------------------------
    implicit none
    type(noahmp_type)     , intent(in)  :: noahmp
    real(kind=kind_noahmp), intent(out) :: MrtBare, MrtLwBare, UtciBare
    real(kind=kind_noahmp), intent(out) :: MrtVeg,  MrtLwVeg,  UtciVeg

    real(kind=kind_noahmp) :: CosZen, SinZen, SwDown, SwDir, LwDown
    real(kind=kind_noahmp) :: DirVis, DirNir, DifVis, DifNir
    real(kind=kind_noahmp) :: LwFromGround, SwFromGround
    real(kind=kind_noahmp) :: FluxUp, FluxDown, FluxLateral, FluxTotal
    real(kind=kind_noahmp) :: TranDirVis, TranDirNir, TranDifVis, TranDifNir
    real(kind=kind_noahmp) :: LwFromCanopy, SwBelowCanopy
    real(kind=kind_noahmp) :: VegFracLoc, EmissCanopy, EmissGround
    real(kind=kind_noahmp) :: VapourPress, AirTemp, WindSpd
! utci_approx_calc is written in double precision while Noah-MP here is single,
! so the four arguments and the result cross through explicit temporaries.
    double precision :: AirTemp8, VapourPress8, MrtC8, WindSpd8, Utci8

    MrtBare   = Undefined
    MrtLwBare = Undefined
    UtciBare  = Undefined
    MrtVeg    = Undefined
    MrtLwVeg  = Undefined
    UtciVeg   = Undefined

    CosZen = max(0.0, noahmp%config%domain%CosSolarZenithAngle)
    SinZen = sqrt(max(0.0, 1.0 - CosZen*CosZen))
    LwDown = noahmp%forcing%RadLwDownRefHeight

! The four band fluxes Noah-MP built in AtmosForcing and then fed to the
! two-stream canopy transfer. Taking them rather than re-splitting the total
! here guarantees that the body is lit by exactly the radiation that produced
! the transmittances and ground albedos read below, whatever direct/diffuse
! and visible/near-infrared fractions the host supplied.
    DirVis = max(0.0, noahmp%energy%flux%RadSwDownDir(1))
    DirNir = max(0.0, noahmp%energy%flux%RadSwDownDir(2))
    DifVis = max(0.0, noahmp%energy%flux%RadSwDownDif(1))
    DifNir = max(0.0, noahmp%energy%flux%RadSwDownDif(2))
    SwDir  = DirVis + DirNir
    SwDown = SwDir  + DifVis + DifNir

    EmissGround = min(1.0, max(0.0, noahmp%energy%state%EmissivityGrd))

! ------------------------------ bare ground ------------------------------
    LwFromGround = EmissGround * ConstStefanBoltzmann *                          &
                   noahmp%energy%state%TemperatureGrdBare**4 +                   &
                   (1.0 - EmissGround) * LwDown
    SwFromGround = noahmp%energy%state%AlbedoGrdDir(1)*DirVis +                  &
                   noahmp%energy%state%AlbedoGrdDir(2)*DirNir +                  &
                   noahmp%energy%state%AlbedoGrdDif(1)*DifVis +                  &
                   noahmp%energy%state%AlbedoGrdDif(2)*DifNir

    FluxUp   = WeightUp   * (AbsorpSw*SwDown       + AbsorpLw*LwDown)
    FluxDown = WeightDown * (AbsorpSw*SwFromGround + AbsorpLw*LwFromGround)
! The four lateral faces see the ground and the sky. The beam reaches a vertical
! face through SIN of the zenith angle, after the horizontal irradiance has been
! turned back into a normal-incidence one.
    FluxLateral = WeightLateral * (4.0*AbsorpLw*ViewGround*LwFromGround +        &
                                   4.0*AbsorpSw*ViewGround*SwFromGround +        &
                                   4.0*AbsorpLw*ViewSky*LwDown           +       &
                                   4.0*AbsorpSw*ViewSky*(DifVis+DifNir))
    if ( CosZen > 0.01 ) then
       FluxLateral = FluxLateral +                                               &
                     WeightBeamLateral*AbsorpSw*(SwDir/CosZen)*SinZen
    endif

    FluxTotal = FluxUp + FluxDown + FluxLateral
    MrtBare   = (FluxTotal/(AbsorpLw*ConstStefanBoltzmann))**0.25

    FluxTotal = WeightUp*AbsorpLw*LwDown + WeightDown*AbsorpLw*LwFromGround +     &
                WeightLateral*4.0*AbsorpLw*(ViewGround*LwFromGround + ViewSky*LwDown)
    MrtLwBare = (FluxTotal/(AbsorpLw*ConstStefanBoltzmann))**0.25

    AirTemp     = noahmp%energy%state%TemperatureAir2mBare - KelvinToCelsius
    WindSpd     = noahmp%energy%state%WindSpdRefHeight
    VapourPress = SpecHumidityToVapourPress(noahmp%energy%state%SpecHumidity2mBare, &
                                            noahmp%forcing%PressureAirRefHeight)
    AirTemp8     = dble(AirTemp)
    VapourPress8 = dble(VapourPress)
    MrtC8        = dble(MrtBare - KelvinToCelsius)
    WindSpd8     = dble(WindSpd)
    call utci_approx_calc(AirTemp8, VapourPress8, MrtC8, WindSpd8, Utci8)
    UtciBare  = real(Utci8, kind=kind_noahmp)
    MrtBare   = MrtBare   - KelvinToCelsius
    MrtLwBare = MrtLwBare - KelvinToCelsius

! ---------------------------- under the canopy ----------------------------
! Only OptCanopyRadiationTransfer = 3 gives a gap fraction of 1-VegFrac, which
! is what lets the below-canopy transmittances be rescaled to the vegetated
! patch alone. Under the other options the quantity has no meaning here.
    VegFracLoc = noahmp%energy%state%VegFrac
    if ( noahmp%config%nmlist%OptCanopyRadiationTransfer /= 3 ) return
    if ( VegFracLoc < 0.01 ) return
    if ( noahmp%energy%state%TemperatureAir2mVeg < 173.0 ) return

! Strip the open-gap contribution so what remains is the flux under foliage.
    TranDirVis = DirVis * (noahmp%energy%flux%RadSwDirTranGrdDir(1) - 1.0 + VegFracLoc)/VegFracLoc
    TranDirNir = DirNir * (noahmp%energy%flux%RadSwDirTranGrdDir(2) - 1.0 + VegFracLoc)/VegFracLoc
    TranDifVis = DirVis * noahmp%energy%flux%RadSwDifTranGrdDir(1)/VegFracLoc +   &
                 DifVis * (noahmp%energy%flux%RadSwDifTranGrdDif(1) - 1.0 + VegFracLoc)/VegFracLoc
    TranDifNir = DirNir * noahmp%energy%flux%RadSwDifTranGrdDir(2)/VegFracLoc +   &
                 DifNir * (noahmp%energy%flux%RadSwDifTranGrdDif(2) - 1.0 + VegFracLoc)/VegFracLoc

! Canopy longwave emissivity, 1-exp(-(LAI+SAI)) as Noah-MP builds it in
! SurfaceEmissivity from the snow-buried effective leaf and stem area. It is
! the bulk property of the foliage layer above the person, which is what this
! term needs; a thin canopy correctly lets more of the sky through.
    EmissCanopy   = min(1.0, max(0.0, noahmp%energy%state%EmissivityVeg))
    LwFromCanopy  = EmissCanopy * ConstStefanBoltzmann *                          &
                    noahmp%energy%state%TemperatureCanopy**4 +                    &
                    (1.0 - EmissCanopy) * LwDown
    SwBelowCanopy = TranDirVis + TranDirNir + TranDifVis + TranDifNir

    LwFromGround = EmissGround * ConstStefanBoltzmann *                           &
                   noahmp%energy%state%TemperatureGrdVeg**4 +                     &
                   (1.0 - EmissGround) * LwFromCanopy
    SwFromGround = noahmp%energy%state%AlbedoGrdDir(1)*TranDirVis +               &
                   noahmp%energy%state%AlbedoGrdDir(2)*TranDirNir +               &
                   noahmp%energy%state%AlbedoGrdDif(1)*TranDifVis +               &
                   noahmp%energy%state%AlbedoGrdDif(2)*TranDifNir

    FluxUp   = WeightUp   * (AbsorpSw*SwBelowCanopy + AbsorpLw*LwFromCanopy)
    FluxDown = WeightDown * (AbsorpSw*SwFromGround  + AbsorpLw*LwFromGround)
    FluxLateral = WeightLateral * (4.0*AbsorpLw*ViewGround*LwFromGround +          &
                                   4.0*AbsorpSw*ViewGround*SwFromGround +          &
                                   4.0*AbsorpLw*ViewCanopy*LwFromCanopy +          &
                                   4.0*AbsorpSw*ViewCanopy*(TranDifVis+TranDifNir))
    if ( CosZen > 0.01 ) then
       FluxLateral = FluxLateral +                                                 &
            WeightBeamLateral*AbsorpSw*((TranDirVis+TranDirNir)/CosZen)*SinZen
    endif

    FluxTotal = FluxUp + FluxDown + FluxLateral
    MrtVeg    = (FluxTotal/(AbsorpLw*ConstStefanBoltzmann))**0.25

! The longwave from overhead is the canopy emission plus the sky it transmits,
! the same LwFromCanopy the lateral faces see. With a fixed leaf emissivity of
! 0.95 the transmitted part was a 5% correction and the original dropped it;
! with the Noah-MP canopy emissivity it is the dominant term for a sparse
! canopy, so it is carried here.
    FluxTotal = WeightUp*AbsorpLw*LwFromCanopy +                                   &
                WeightDown*AbsorpLw*LwFromGround +                                 &
                WeightLateral*4.0*AbsorpLw*(ViewGround*LwFromGround +              &
                                            ViewCanopy*LwFromCanopy)
    MrtLwVeg  = (FluxTotal/(AbsorpLw*ConstStefanBoltzmann))**0.25

    AirTemp     = noahmp%energy%state%TemperatureAir2mVeg - KelvinToCelsius
    WindSpd     = noahmp%energy%state%WindSpdCanopyTop
    VapourPress = SpecHumidityToVapourPress(noahmp%energy%state%SpecHumidity2mVeg, &
                                            noahmp%forcing%PressureAirRefHeight)
    AirTemp8     = dble(AirTemp)
    VapourPress8 = dble(VapourPress)
    MrtC8        = dble(MrtVeg - KelvinToCelsius)
    WindSpd8     = dble(WindSpd)
    call utci_approx_calc(AirTemp8, VapourPress8, MrtC8, WindSpd8, Utci8)
    UtciVeg  = real(Utci8, kind=kind_noahmp)
    MrtVeg   = MrtVeg   - KelvinToCelsius
    MrtLwVeg = MrtLwVeg - KelvinToCelsius

  end subroutine NoahmpComfortMain

  real(kind=kind_noahmp) function SpecHumidityToVapourPress(SpecHumidity, Pressure)
! Vapour pressure in hPa, which is what the UTCI polynomial expects.
    implicit none
    real(kind=kind_noahmp), intent(in) :: SpecHumidity, Pressure
    real(kind=kind_noahmp) :: q
    q = max(0.0, SpecHumidity)
    SpecHumidityToVapourPress = (q * 0.01*Pressure) / (0.622 + q - 0.622*q)
  end function SpecHumidityToVapourPress

end module NoahmpComfortMod
