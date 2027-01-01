module EnergyVarInTransferMod

!!! Transfer input 2-D NoahmpIO Energy variables to 1-D column variable
!!! 1-D variables should be first defined in /src/EnergyVarType.F90
!!! 2-D variables should be first defined in NoahmpIOVarType.F90

! ------------------------ Code history -----------------------------------
! Original code: Guo-Yue Niu and Noah-MP team (Niu et al. 2011)
! Refactered code: C. He, P. Valayamkunnath, & refactor team (He et al. 2023)
! -------------------------------------------------------------------------

  use Machine
  use NoahmpIOVarType, only : NoahmpIO_type
  use NoahmpVarType

  implicit none

contains

!=== initialize with input data or table values

  subroutine EnergyVarInTransfer(noahmp, NoahmpIO)

    implicit none

    type(NoahmpIO_type), intent(inout) :: NoahmpIO
    type(noahmp_type),   intent(inout) :: noahmp

    ! local loop index
    integer                          :: SoilLayerIndex

! -------------------------------------------------------------------------
    associate(                                                                    &
              I                     => noahmp%config%domain%GridIndexI           ,&
              J                     => noahmp%config%domain%GridIndexJ           ,&
              VegType               => noahmp%config%domain%VegType              ,&
              SoilType              => noahmp%config%domain%SoilType             ,&
              CropType              => noahmp%config%domain%CropType             ,&
              SoilColor             => noahmp%config%domain%SoilColor            ,&
              FlagUrban             => noahmp%config%domain%FlagUrban            ,&
              NumSnowLayerMax       => noahmp%config%domain%NumSnowLayerMax      ,&
              NumSoilLayer          => noahmp%config%domain%NumSoilLayer         ,&
              NumSwRadBand          => noahmp%config%domain%NumSwRadBand         ,&
              NumSnicarRadBand      => noahmp%config%domain%NumSnicarRadBand     ,&
              NumRadiusSnwMieSnicar => noahmp%config%domain%NumRadiusSnwMieSnicar &
             )
! -------------------------------------------------------------------------

    ! energy state variables
    noahmp%energy%state%LeafAreaIndex                             = NoahmpIO%LAI     (I,J)
    noahmp%energy%state%StemAreaIndex                             = NoahmpIO%XSAIXY  (I,J)
    noahmp%energy%state%SpecHumiditySfcMean                       = NoahmpIO%QSFC    (I,J)
    noahmp%energy%state%TemperatureGrd                            = NoahmpIO%TGXY    (I,J)
    noahmp%energy%state%TemperatureCanopy                         = NoahmpIO%TVXY    (I,J)
    noahmp%energy%state%SnowAgeNondim                             = NoahmpIO%TAUSSXY (I,J)
    noahmp%energy%state%AlbedoSnowPrev                            = NoahmpIO%ALBOLDXY(I,J)
    noahmp%energy%state%PressureVaporCanAir                       = NoahmpIO%EAHXY   (I,J)
    noahmp%energy%state%TemperatureCanopyAir                      = NoahmpIO%TAHXY   (I,J)
    noahmp%energy%state%ExchCoeffShSfc                            = NoahmpIO%CHXY    (I,J) 
    noahmp%energy%state%ExchCoeffMomSfc                           = NoahmpIO%CMXY    (I,J)
    noahmp%energy%state%TemperatureSoilSnow(-NumSnowLayerMax+1:0) = NoahmpIO%TSNOXY  (I,-NumSnowLayerMax+1:0,J)
    noahmp%energy%state%TemperatureSoilSnow(1:NumSoilLayer)       = NoahmpIO%TSLB    (I,1:NumSoilLayer,J)
    noahmp%energy%state%PressureAtmosCO2                          = NoahmpIO%CO2_TABLE * noahmp%forcing%PressureAirRefHeight
    noahmp%energy%state%PressureAtmosO2                           = NoahmpIO%O2_TABLE  * noahmp%forcing%PressureAirRefHeight
    noahmp%energy%state%AlbedoSoilDir(1:NumSwRadBand)             = NoahmpIO%ALBSOILDIRXY(I,1:NumSwRadBand,J)
    noahmp%energy%state%AlbedoSoilDif(1:NumSwRadBand)             = NoahmpIO%ALBSOILDIFXY(I,1:NumSwRadBand,J)
    ! vegetation treatment for USGS land types (playa, lava, sand to bare)
    if ( (VegType == 25) .or. (VegType == 26) .or. (VegType == 27) ) then
       noahmp%energy%state%VegFrac       = 0.0
       noahmp%energy%state%LeafAreaIndex = 0.0
    endif

    ! energy flux variables
    noahmp%energy%flux%HeatGroundTotAcc                           = NoahmpIO%ACC_SSOILXY(I,J)

    ! energy parameter variables
    noahmp%energy%param%SoilHeatCapacity                          = NoahmpIO%CSOIL_TABLE
    noahmp%energy%param%SnowAgeFacBats                            = NoahmpIO%TAU0_TABLE
    noahmp%energy%param%SnowGrowVapFacBats                        = NoahmpIO%GRAIN_GROWTH_TABLE
    noahmp%energy%param%SnowSootFacBats                           = NoahmpIO%DIRT_SOOT_TABLE
    noahmp%energy%param%SnowGrowFrzFacBats                        = NoahmpIO%EXTRA_GROWTH_TABLE
    noahmp%energy%param%SolarZenithAdjBats                        = NoahmpIO%BATS_COSZ_TABLE
    noahmp%energy%param%FreshSnoAlbVisBats                        = NoahmpIO%BATS_VIS_NEW_TABLE
    noahmp%energy%param%FreshSnoAlbNirBats                        = NoahmpIO%BATS_NIR_NEW_TABLE
    noahmp%energy%param%SnoAgeFacDifVisBats                       = NoahmpIO%BATS_VIS_AGE_TABLE
    noahmp%energy%param%SnoAgeFacDifNirBats                       = NoahmpIO%BATS_NIR_AGE_TABLE
    noahmp%energy%param%SzaFacDirVisBats                          = NoahmpIO%BATS_VIS_DIR_TABLE
    noahmp%energy%param%SzaFacDirNirBats                          = NoahmpIO%BATS_NIR_DIR_TABLE
    noahmp%energy%param%SnowAlbRefClass                           = NoahmpIO%CLASS_ALB_REF_TABLE
    noahmp%energy%param%SnowAgeFacClass                           = NoahmpIO%CLASS_SNO_AGE_TABLE
    noahmp%energy%param%SnowAlbFreshClass                         = NoahmpIO%CLASS_ALB_NEW_TABLE
    noahmp%energy%param%UpscatterCoeffSnowDir                     = NoahmpIO%BETADS_TABLE
    noahmp%energy%param%UpscatterCoeffSnowDif                     = NoahmpIO%BETAIS_TABLE
    noahmp%energy%param%ZilitinkevichCoeff                        = NoahmpIO%CZIL_TABLE
    noahmp%energy%param%EmissivitySnow                            = NoahmpIO%SNOW_EMIS_TABLE
    noahmp%energy%param%EmissivitySoilLake                        = NoahmpIO%EG_TABLE
    noahmp%energy%param%AlbedoLandIce                             = NoahmpIO%ALBICE_TABLE
    noahmp%energy%param%RoughLenMomSnow                           = NoahmpIO%Z0SNO_TABLE
    noahmp%energy%param%RoughLenMomSoil                           = NoahmpIO%Z0SOIL_TABLE
    noahmp%energy%param%RoughLenMomLake                           = NoahmpIO%Z0LAKE_TABLE
    noahmp%energy%param%EmissivityIceSfc                          = NoahmpIO%EICE_TABLE
    noahmp%energy%param%ResistanceSoilExp                         = NoahmpIO%RSURF_EXP_TABLE
    noahmp%energy%param%ResistanceSnowSfc                         = NoahmpIO%RSURF_SNOW_TABLE
    noahmp%energy%param%VegFracAnnMax                             = NoahmpIO%GVFMAX(I,J) / 100.0
    noahmp%energy%param%VegFracGreen                              = NoahmpIO%VEGFRA(I,J) / 100.0
    noahmp%energy%param%TreeCrownRadius                           = NoahmpIO%RC_TABLE    (VegType)
    noahmp%energy%param%HeightCanopyTop                           = NoahmpIO%HVT_TABLE   (VegType)
    noahmp%energy%param%HeightCanopyBot                           = NoahmpIO%HVB_TABLE   (VegType)
    noahmp%energy%param%RoughLenMomVeg                            = NoahmpIO%Z0MVT_TABLE (VegType)
    noahmp%energy%param%CanopyWindExtFac                          = NoahmpIO%CWPVT_TABLE (VegType)
    noahmp%energy%param%TreeDensity                               = NoahmpIO%DEN_TABLE   (VegType)
    ! The Noah-MP tile of an urban cell with URBAN_VEGETATION keeps the canopy geometry of NATURAL,
    ! while the diagnosed class gives it its leaf physiology, stomatal control, optics, seasonal
    ! leaf and stem area, rooting and specific leaf area. The unbuilt part of a city block holds
    ! gardens, lawns and scattered trees, and its street trees are already in the urban scheme;
    ! a closed canopy would count them twice. The geometry also has to fit the vertical grid:
    ! Noah-MP forces its canopy from RefHeightAboveGrd = 0.65*HVT + the height of the first
    ! model level, so a forest class (HVT 16 m) puts air that lies at 2.5 m on an urban grid
    ! with a 5 m first level at 13 m, above a crown that spans 10-16 m. With the geometry of the
    ! class, the Ruhr runs of 7 October had nights 2.2 K colder and afternoons 0.7 K warmer in
    ! the cells whose diagnosed class is a forest, against no change where it is cropland.
    if ( NoahmpIO%URBAN_TILE_VEG(I,J) == 1 ) then
       noahmp%energy%param%TreeCrownRadius  = NoahmpIO%RC_TABLE   (NoahmpIO%NATURAL_TABLE)
       noahmp%energy%param%HeightCanopyTop  = NoahmpIO%HVT_TABLE  (NoahmpIO%NATURAL_TABLE)
       noahmp%energy%param%HeightCanopyBot  = NoahmpIO%HVB_TABLE  (NoahmpIO%NATURAL_TABLE)
       noahmp%energy%param%RoughLenMomVeg   = NoahmpIO%Z0MVT_TABLE(NoahmpIO%NATURAL_TABLE)
       noahmp%energy%param%CanopyWindExtFac = NoahmpIO%CWPVT_TABLE(NoahmpIO%NATURAL_TABLE)
       noahmp%energy%param%TreeDensity      = NoahmpIO%DEN_TABLE  (NoahmpIO%NATURAL_TABLE)
    endif
    noahmp%energy%param%CanopyOrientIndex                         = NoahmpIO%XL_TABLE    (VegType)
    noahmp%energy%param%ConductanceLeafMin                        = NoahmpIO%BP_TABLE    (VegType)
    noahmp%energy%param%Co2MmConst25C                             = NoahmpIO%KC25_TABLE  (VegType)
    noahmp%energy%param%O2MmConst25C                              = NoahmpIO%KO25_TABLE  (VegType)
    noahmp%energy%param%Co2MmConstQ10                             = NoahmpIO%AKC_TABLE   (VegType)
    noahmp%energy%param%O2MmConstQ10                              = NoahmpIO%AKO_TABLE   (VegType)
    noahmp%energy%param%RadiationStressFac                        = NoahmpIO%RGL_TABLE   (VegType)
    noahmp%energy%param%ResistanceStomataMin                      = NoahmpIO%RS_TABLE    (VegType)
    noahmp%energy%param%ResistanceStomataMax                      = NoahmpIO%RSMAX_TABLE (VegType)
    noahmp%energy%param%AirTempOptimTransp                        = NoahmpIO%TOPT_TABLE  (VegType)
    noahmp%energy%param%VaporPresDeficitFac                       = NoahmpIO%HS_TABLE    (VegType)
    noahmp%energy%param%LeafDimLength                             = NoahmpIO%DLEAF_TABLE (VegType)
    noahmp%energy%param%HeatCapacCanFac                           = NoahmpIO%CBIOM_TABLE (VegType)
    noahmp%energy%param%LeafAreaIndexMon (1:12)                   = NoahmpIO%LAIM_TABLE  (VegType,1:12)
    noahmp%energy%param%StemAreaIndexMon (1:12)                   = NoahmpIO%SAIM_TABLE  (VegType,1:12)
    noahmp%energy%param%ReflectanceLeaf  (1:NumSwRadBand)         = NoahmpIO%RHOL_TABLE  (VegType,1:NumSwRadBand)
    noahmp%energy%param%ReflectanceStem  (1:NumSwRadBand)         = NoahmpIO%RHOS_TABLE  (VegType,1:NumSwRadBand)
    noahmp%energy%param%TransmittanceLeaf(1:NumSwRadBand)         = NoahmpIO%TAUL_TABLE  (VegType,1:NumSwRadBand)
    noahmp%energy%param%TransmittanceStem(1:NumSwRadBand)         = NoahmpIO%TAUS_TABLE  (VegType,1:NumSwRadBand)
    noahmp%energy%param%AlbedoSoilSat    (1:NumSwRadBand)         = NoahmpIO%ALBSAT_TABLE(SoilColor,1:NumSwRadBand)
    noahmp%energy%param%AlbedoSoilDry    (1:NumSwRadBand)         = NoahmpIO%ALBDRY_TABLE(SoilColor,1:NumSwRadBand)
    noahmp%energy%param%AlbedoLakeFrz    (1:NumSwRadBand)         = NoahmpIO%ALBLAK_TABLE(1:NumSwRadBand)
    noahmp%energy%param%ScatterCoeffSnow (1:NumSwRadBand)         = NoahmpIO%OMEGAS_TABLE(1:NumSwRadBand)

    if ( noahmp%config%nmlist%OptSnowAlbedo == 3 ) then ! SNICAR variables
       noahmp%energy%param%RadSwWgtDif        (1:NumSnicarRadBand) = NoahmpIO%flx_wgt_dif(1:NumSnicarRadBand)
       noahmp%energy%param%RadSwWgtDir        (1:NumSnicarRadBand) = NoahmpIO%flx_wgt_dir(1:NumSnicarRadBand)
       noahmp%energy%param%SsAlbBCphi         (1:NumSnicarRadBand) = NoahmpIO%ss_alb_bc1       (1:NumSnicarRadBand) 
       noahmp%energy%param%AsyPrmBCphi        (1:NumSnicarRadBand) = NoahmpIO%asm_prm_bc1      (1:NumSnicarRadBand)
       noahmp%energy%param%ExtCffMassBCphi    (1:NumSnicarRadBand) = NoahmpIO%ext_cff_mss_bc1  (1:NumSnicarRadBand)
       noahmp%energy%param%SsAlbBCpho         (1:NumSnicarRadBand) = NoahmpIO%ss_alb_bc2       (1:NumSnicarRadBand)
       noahmp%energy%param%AsyPrmBCpho        (1:NumSnicarRadBand) = NoahmpIO%asm_prm_bc2      (1:NumSnicarRadBand)
       noahmp%energy%param%ExtCffMassBCpho    (1:NumSnicarRadBand) = NoahmpIO%ext_cff_mss_bc2  (1:NumSnicarRadBand)
       noahmp%energy%param%SsAlbOCphi         (1:NumSnicarRadBand) = NoahmpIO%ss_alb_oc1       (1:NumSnicarRadBand)
       noahmp%energy%param%AsyPrmOCphi        (1:NumSnicarRadBand) = NoahmpIO%asm_prm_oc1      (1:NumSnicarRadBand)
       noahmp%energy%param%ExtCffMassOCphi    (1:NumSnicarRadBand) = NoahmpIO%ext_cff_mss_oc1  (1:NumSnicarRadBand)
       noahmp%energy%param%SsAlbOCpho         (1:NumSnicarRadBand) = NoahmpIO%ss_alb_oc2       (1:NumSnicarRadBand)
       noahmp%energy%param%AsyPrmOCpho        (1:NumSnicarRadBand) = NoahmpIO%asm_prm_oc2      (1:NumSnicarRadBand)
       noahmp%energy%param%ExtCffMassOCpho    (1:NumSnicarRadBand) = NoahmpIO%ext_cff_mss_oc2  (1:NumSnicarRadBand)
       noahmp%energy%param%SsAlbDustB1        (1:NumSnicarRadBand) = NoahmpIO%ss_alb_dst1      (1:NumSnicarRadBand)
       noahmp%energy%param%AsyPrmDustB1       (1:NumSnicarRadBand) = NoahmpIO%asm_prm_dst1     (1:NumSnicarRadBand)
       noahmp%energy%param%ExtCffMassDustB1   (1:NumSnicarRadBand) = NoahmpIO%ext_cff_mss_dst1 (1:NumSnicarRadBand)
       noahmp%energy%param%SsAlbDustB2        (1:NumSnicarRadBand) = NoahmpIO%ss_alb_dst2      (1:NumSnicarRadBand)
       noahmp%energy%param%AsyPrmDustB2       (1:NumSnicarRadBand) = NoahmpIO%asm_prm_dst2     (1:NumSnicarRadBand)
       noahmp%energy%param%ExtCffMassDustB2   (1:NumSnicarRadBand) = NoahmpIO%ext_cff_mss_dst2 (1:NumSnicarRadBand)
       noahmp%energy%param%SsAlbDustB3        (1:NumSnicarRadBand) = NoahmpIO%ss_alb_dst3      (1:NumSnicarRadBand)
       noahmp%energy%param%AsyPrmDustB3       (1:NumSnicarRadBand) = NoahmpIO%asm_prm_dst3     (1:NumSnicarRadBand)
       noahmp%energy%param%ExtCffMassDustB3   (1:NumSnicarRadBand) = NoahmpIO%ext_cff_mss_dst3 (1:NumSnicarRadBand)
       noahmp%energy%param%SsAlbDustB4        (1:NumSnicarRadBand) = NoahmpIO%ss_alb_dst4      (1:NumSnicarRadBand)
       noahmp%energy%param%AsyPrmDustB4       (1:NumSnicarRadBand) = NoahmpIO%asm_prm_dst4     (1:NumSnicarRadBand)
       noahmp%energy%param%ExtCffMassDustB4   (1:NumSnicarRadBand) = NoahmpIO%ext_cff_mss_dst4 (1:NumSnicarRadBand)
       noahmp%energy%param%SsAlbDustB5        (1:NumSnicarRadBand) = NoahmpIO%ss_alb_dst5      (1:NumSnicarRadBand)
       noahmp%energy%param%AsyPrmDustB5       (1:NumSnicarRadBand) = NoahmpIO%asm_prm_dst5     (1:NumSnicarRadBand)
       noahmp%energy%param%ExtCffMassDustB5   (1:NumSnicarRadBand) = NoahmpIO%ext_cff_mss_dst5 (1:NumSnicarRadBand)
       noahmp%energy%param%SsAlbSnwRadDir     (1:NumRadiusSnwMieSnicar,1:NumSnicarRadBand) = &
                  NoahmpIO%ss_alb_snw_drc     (1:NumRadiusSnwMieSnicar,1:NumSnicarRadBand)
       noahmp%energy%param%AsyPrmSnwRadDir    (1:NumRadiusSnwMieSnicar,1:NumSnicarRadBand) = &
                  NoahmpIO%asm_prm_snw_drc    (1:NumRadiusSnwMieSnicar,1:NumSnicarRadBand)
       noahmp%energy%param%ExtCffMassSnwRadDir(1:NumRadiusSnwMieSnicar,1:NumSnicarRadBand) = &
                  NoahmpIO%ext_cff_mss_snw_drc(1:NumRadiusSnwMieSnicar,1:NumSnicarRadBand)
       noahmp%energy%param%SsAlbSnwRadDif     (1:NumRadiusSnwMieSnicar,1:NumSnicarRadBand) = &
                  NoahmpIO%ss_alb_snw_dfs     (1:NumRadiusSnwMieSnicar,1:NumSnicarRadBand)
       noahmp%energy%param%AsyPrmSnwRadDif    (1:NumRadiusSnwMieSnicar,1:NumSnicarRadBand) = &
                  NoahmpIO%asm_prm_snw_dfs    (1:NumRadiusSnwMieSnicar,1:NumSnicarRadBand)
       noahmp%energy%param%ExtCffMassSnwRadDif(1:NumRadiusSnwMieSnicar,1:NumSnicarRadBand) = &
                  NoahmpIO%ext_cff_mss_snw_dfs(1:NumRadiusSnwMieSnicar,1:NumSnicarRadBand)
    endif

    do SoilLayerIndex = 1, size(SoilType)
       noahmp%energy%param%SoilQuartzFrac(SoilLayerIndex) = NoahmpIO%QUARTZ_TABLE(SoilType(SoilLayerIndex))
    enddo

    ! spatial varying soil input
    if ( noahmp%config%nmlist%OptSoilProperty == 4 ) then
       noahmp%energy%param%SoilQuartzFrac(1:NumSoilLayer) = NoahmpIO%QUARTZ_3D(I,1:NumSoilLayer,J)
    endif

    if ( FlagUrban .eqv. .true. ) noahmp%energy%param%SoilHeatCapacity = 3.0e6

    ! Natural tile of an urban cell (urban_veg_opt = 1): vegetation fraction, LAI and SAI weighted
    ! over the non-urban land-use classes of the cell instead of those of the dominant class
    ! alone (and instead of the fixed 96 %). The other class-dependent parameters of the tile are
    ! weighted in the same way by UrbanTileParameters, called by NoahmpDriverMain after the transfers.
    ! A tile run by the crop model (CropType > 0) keeps the crop phenology.
    if ( (NoahmpIO%URBAN_TILE_VEG(I,J) == 1) .and. (CropType == 0) ) then
       if ( sum(NoahmpIO%URBAN_TILE_WGT(I,:,J)) > 0.0 ) call UrbanTileVegetation(noahmp, NoahmpIO)
    endif

    if ( CropType > 0 ) then
       noahmp%energy%param%ConductanceLeafMin             = NoahmpIO%BPI_TABLE  (CropType)
       noahmp%energy%param%Co2MmConst25C                  = NoahmpIO%KC25I_TABLE(CropType)
       noahmp%energy%param%O2MmConst25C                   = NoahmpIO%KO25I_TABLE(CropType)
       noahmp%energy%param%Co2MmConstQ10                  = NoahmpIO%AKCI_TABLE (CropType)
       noahmp%energy%param%O2MmConstQ10                   = NoahmpIO%AKOI_TABLE (CropType)
    endif

    end associate

  end subroutine EnergyVarInTransfer

!=== natural tile of an urban cell: LAI, SAI and vegetation fraction weighted over land-use classes

  subroutine UrbanTileVegetation(noahmp, NoahmpIO)

! The tile of an urban cell with URBAN_VEGETATION is the
! unbuilt part of the cell, which holds the land-use classes that are not urban, water or LCZ in the
! proportions of LANDUSEF. With w(k) = F(k) / sum(F) (URBAN_TILE_WGT, from urban_vegetation_weights
! of module_sf_urban):
!   LAI = sum_k w(k) LAI(k),   SAI = sum_k w(k) SAI(k),   FVEG = sum_k w(k) FVEG(k),
!   FVEG(k) = 1 - exp(-0.52 (LAI(k) + SAI(k)))    (the Noah-MP relation of dynamic vegetation 3),
! with the table LAI and SAI of class k of the current month, interpolated in time and cut as in
! PhenologyMain. A barren or ice class has LAI = SAI = 0: a desert gives FVEG = 0, not 96 %.
! The satellite LAI and green fraction of WPS and wrfinput are cell averages, diluted by the
! impervious surfaces, and cannot be used for the unbuilt part.
! The LAI and SAI go in as the monthly tables of the tile, which PhenologyMain interpolates in time
! like those of any class, and the thresholds of PhenologyMain (SAI < 0.05, LAI < 0.05) act on the
! weighted values. FVEG is not the vegetation fraction of the weighted LAI (the relation is not
! linear), so it is computed here, class by class, at each step, and enters as the annual maximum
! of vegetation fraction, which dynamic vegetation 3 (forced to 4 for this tile) and 4 use.
! With dynamic vegetation 1 the vegetation fraction of the input (VEGFRA) is kept, as for any class.

    implicit none

    type(NoahmpIO_type), intent(inout) :: NoahmpIO
    type(noahmp_type),   intent(inout) :: noahmp

    integer                          :: ClassIndex,MonthIndex
    integer                          :: IntpMonth1,IntpMonth2   ! interpolation months, as in PhenologyMain
    real(kind=kind_noahmp)           :: DayCurrent,MonthCurrent
    real(kind=kind_noahmp)           :: IntpWgt1,IntpWgt2
    real(kind=kind_noahmp)           :: LaiClass,SaiClass       ! LAI and SAI of one class at the current time
    real(kind=kind_noahmp)           :: VegFracNatural          ! weighted vegetation fraction of the tile

! -------------------------------------------------------------------------
    associate(                                                                    &
              I                     => noahmp%config%domain%GridIndexI           ,&
              J                     => noahmp%config%domain%GridIndexJ           ,&
              Latitude              => noahmp%config%domain%Latitude             ,&
              NumDayInYear          => noahmp%config%domain%NumDayInYear         ,&
              DayJulianInYear       => noahmp%config%domain%DayJulianInYear       &
             )
! -------------------------------------------------------------------------

    ! monthly LAI and SAI of the tile
    do MonthIndex = 1, 12
       noahmp%energy%param%LeafAreaIndexMon(MonthIndex) = &
          sum( NoahmpIO%URBAN_TILE_WGT(I,:,J) * NoahmpIO%LAIM_TABLE(1:size(NoahmpIO%URBAN_TILE_WGT,2),MonthIndex) )
       noahmp%energy%param%StemAreaIndexMon(MonthIndex) = &
          sum( NoahmpIO%URBAN_TILE_WGT(I,:,J) * NoahmpIO%SAIM_TABLE(1:size(NoahmpIO%URBAN_TILE_WGT,2),MonthIndex) )
    enddo

    ! month interpolation of PhenologyMain, with its Southern Hemisphere shift
    if ( Latitude >= 0.0 ) then
       DayCurrent = DayJulianInYear
    else
       DayCurrent = mod(DayJulianInYear+(0.5*NumDayInYear), real(NumDayInYear))
    endif
    MonthCurrent = 12.0 * DayCurrent / real(NumDayInYear)
    IntpMonth1   = MonthCurrent + 0.5
    IntpMonth2   = IntpMonth1 + 1
    IntpWgt1     = (IntpMonth1 + 0.5) - MonthCurrent
    IntpWgt2     = 1.0 - IntpWgt1
    if ( IntpMonth1 <  1 ) IntpMonth1 = 12
    if ( IntpMonth2 > 12 ) IntpMonth2 = 1

    ! weighted vegetation fraction, class by class (only the classes of the cell, weight > 0)
    VegFracNatural = 0.0
    do ClassIndex = 1, size(NoahmpIO%URBAN_TILE_WGT,2)
       if ( NoahmpIO%URBAN_TILE_WGT(I,ClassIndex,J) > 0.0 ) then
          LaiClass = IntpWgt1 * NoahmpIO%LAIM_TABLE(ClassIndex,IntpMonth1) + &
                     IntpWgt2 * NoahmpIO%LAIM_TABLE(ClassIndex,IntpMonth2)
          SaiClass = IntpWgt1 * NoahmpIO%SAIM_TABLE(ClassIndex,IntpMonth1) + &
                     IntpWgt2 * NoahmpIO%SAIM_TABLE(ClassIndex,IntpMonth2)
          if ( SaiClass < 0.05 ) SaiClass = 0.0                              ! cuts of PhenologyMain
          if ( (LaiClass < 0.05) .or. (SaiClass == 0.0) ) LaiClass = 0.0
          VegFracNatural = VegFracNatural + NoahmpIO%URBAN_TILE_WGT(I,ClassIndex,J) * &
                                            ( 1.0 - exp(-0.52 * (LaiClass + SaiClass)) )
       endif
    enddo
    noahmp%energy%param%VegFracAnnMax = VegFracNatural

    end associate

  end subroutine UrbanTileVegetation

!=== natural tile of an urban cell: every class-dependent vegetation parameter weighted over land-use classes

  subroutine UrbanTileParameters(noahmp, NoahmpIO)

! The tile covers all the unbuilt land-use classes of the cell, not only the dominant one, so the vegetation of the natural tile
! of an urban cell is the mean, weighted by the land-use fractions w(k) of UrbanTileVegetation, of all the
! class-dependent parameters that the transfer routines read from the Noah-MP table, not only of LAI and SAI.
! URBAN_VEGETATION remains the dominant class and is a label only. Called by NoahmpDriverMain after the
! Config, Energy, Water and Biochem transfers, for the tile with URBAN_TILE_VEG = 1, without crop model and with
! weights (a cell of one class has w = 1 and gets the table values of that class, unchanged).
!   canopy geometry : RC, HVT, HVB, Z0MVT, DEN, CWPVT, XL
!   optics          : RHOL, RHOS, TAUL, TAUS (each band)
!   stomata, canopy : BP, KC25, KO25, AKC, AKO, RGL, RS, RSMAX, TOPT, HS, DLEAF, CBIOM
!   water           : CH2OP, MFSNO, SCFFAC
!   photosynthesis, carbon: FOLNMX, QE25, VCMX25, AVCMX, MP, ARM, RMF25, RMS25, RMR25, WRRAT, WDPOOL, LTOVRC,
!                     TDLEF, DILEFW, DILEFC, FRAGR, MRP, TMIN, SLA, XSAMIN, BF, WSTRC, LAIMIN, RTOVRC, RSWOODC
! Monthly LAI and SAI and the vegetation fraction are those of UrbanTileVegetation (not repeated here).
! Rules for the parameters that are not averages:
!   C3PSN (0 = C4, 1 = C3)  : the weighted mean is taken and the tile is C3 (1.0) if it exceeds 0.5, else C4 (0.0)
!   NROOT (soil layers with roots): the weighted mean of the root depth, the bottom depth of layer NROOT(k),
!                             then the soil layer whose bottom depth is nearest to it (the shallower one in a tie)
!   VegType (barren fix, ConfigVarInTransfer) and URBAN_VEGETATION: labels, not averaged
!   VegFracAnnMax           : mean of the per-class vegetation fractions, as in UrbanTileVegetation
! Zero weights leave a class out; with the weights of one class the means return that class exactly.

    implicit none

    type(NoahmpIO_type), intent(inout) :: NoahmpIO
    type(noahmp_type),   intent(inout) :: noahmp

    integer                :: NumClass,BandIndex,LayerIndex,LayerBest
    real(kind=kind_noahmp) :: RootDepthMean,DiffBest,DiffLayer
    real(kind=kind_noahmp), parameter :: RootDepthStd(4) = (/ 0.1, 0.4, 1.0, 2.0 /)   ! bottoms of the standard layers [m]
    real(kind=kind_noahmp), allocatable :: Wgt(:)

! -------------------------------------------------------------------------
    associate(                                                                    &
              I             => noahmp%config%domain%GridIndexI                   ,&
              J             => noahmp%config%domain%GridIndexJ                   ,&
              NumSwRadBand  => noahmp%config%domain%NumSwRadBand                 ,&
              NumSoilLayer  => noahmp%config%domain%NumSoilLayer                 ,&
              DepthSoilLayer=> noahmp%config%domain%DepthSoilLayer                &
             )
! -------------------------------------------------------------------------

    NumClass = size(NoahmpIO%URBAN_TILE_WGT,2)
    allocate( Wgt(NumClass) )
    Wgt(:) = NoahmpIO%URBAN_TILE_WGT(I,:,J)

    ! canopy geometry
    noahmp%energy%param%TreeCrownRadius        = sum( Wgt * NoahmpIO%RC_TABLE   (1:NumClass) )
    noahmp%energy%param%HeightCanopyTop        = sum( Wgt * NoahmpIO%HVT_TABLE  (1:NumClass) )
    noahmp%energy%param%HeightCanopyBot        = sum( Wgt * NoahmpIO%HVB_TABLE  (1:NumClass) )
    noahmp%energy%param%RoughLenMomVeg         = sum( Wgt * NoahmpIO%Z0MVT_TABLE(1:NumClass) )
    noahmp%energy%param%CanopyWindExtFac       = sum( Wgt * NoahmpIO%CWPVT_TABLE(1:NumClass) )
    noahmp%energy%param%TreeDensity            = sum( Wgt * NoahmpIO%DEN_TABLE  (1:NumClass) )
    noahmp%energy%param%CanopyOrientIndex      = sum( Wgt * NoahmpIO%XL_TABLE   (1:NumClass) )
    ! optics
    do BandIndex = 1, NumSwRadBand
       noahmp%energy%param%ReflectanceLeaf  (BandIndex) = sum( Wgt * NoahmpIO%RHOL_TABLE(1:NumClass,BandIndex) )
       noahmp%energy%param%ReflectanceStem  (BandIndex) = sum( Wgt * NoahmpIO%RHOS_TABLE(1:NumClass,BandIndex) )
       noahmp%energy%param%TransmittanceLeaf(BandIndex) = sum( Wgt * NoahmpIO%TAUL_TABLE(1:NumClass,BandIndex) )
       noahmp%energy%param%TransmittanceStem(BandIndex) = sum( Wgt * NoahmpIO%TAUS_TABLE(1:NumClass,BandIndex) )
    enddo
    ! stomata and canopy
    noahmp%energy%param%ConductanceLeafMin     = sum( Wgt * NoahmpIO%BP_TABLE   (1:NumClass) )
    noahmp%energy%param%Co2MmConst25C          = sum( Wgt * NoahmpIO%KC25_TABLE (1:NumClass) )
    noahmp%energy%param%O2MmConst25C           = sum( Wgt * NoahmpIO%KO25_TABLE (1:NumClass) )
    noahmp%energy%param%Co2MmConstQ10          = sum( Wgt * NoahmpIO%AKC_TABLE  (1:NumClass) )
    noahmp%energy%param%O2MmConstQ10           = sum( Wgt * NoahmpIO%AKO_TABLE  (1:NumClass) )
    noahmp%energy%param%RadiationStressFac     = sum( Wgt * NoahmpIO%RGL_TABLE  (1:NumClass) )
    noahmp%energy%param%ResistanceStomataMin   = sum( Wgt * NoahmpIO%RS_TABLE   (1:NumClass) )
    noahmp%energy%param%ResistanceStomataMax   = sum( Wgt * NoahmpIO%RSMAX_TABLE(1:NumClass) )
    noahmp%energy%param%AirTempOptimTransp     = sum( Wgt * NoahmpIO%TOPT_TABLE (1:NumClass) )
    noahmp%energy%param%VaporPresDeficitFac    = sum( Wgt * NoahmpIO%HS_TABLE   (1:NumClass) )
    noahmp%energy%param%LeafDimLength          = sum( Wgt * NoahmpIO%DLEAF_TABLE(1:NumClass) )
    noahmp%energy%param%HeatCapacCanFac        = sum( Wgt * NoahmpIO%CBIOM_TABLE(1:NumClass) )
    ! water
    noahmp%water%param%CanopyLiqHoldCap        = sum( Wgt * NoahmpIO%CH2OP_TABLE(1:NumClass) )
    noahmp%water%param%SnowMeltFac             = sum( Wgt * NoahmpIO%MFSNO_TABLE(1:NumClass) )
    noahmp%water%param%SnowCoverFac            = sum( Wgt * NoahmpIO%SCFFAC_TABLE(1:NumClass) )
    ! photosynthesis and carbon
    noahmp%biochem%param%NitrogenConcFoliageMax = sum( Wgt * NoahmpIO%FOLNMX_TABLE (1:NumClass) )
    noahmp%biochem%param%QuantumEfficiency25C   = sum( Wgt * NoahmpIO%QE25_TABLE   (1:NumClass) )
    noahmp%biochem%param%CarboxylRateMax25C     = sum( Wgt * NoahmpIO%VCMX25_TABLE (1:NumClass) )
    noahmp%biochem%param%CarboxylRateMaxQ10     = sum( Wgt * NoahmpIO%AVCMX_TABLE  (1:NumClass) )
    noahmp%biochem%param%SlopeConductToPhotosyn = sum( Wgt * NoahmpIO%MP_TABLE     (1:NumClass) )
    noahmp%biochem%param%RespMaintQ10           = sum( Wgt * NoahmpIO%ARM_TABLE    (1:NumClass) )
    noahmp%biochem%param%RespMaintLeaf25C       = sum( Wgt * NoahmpIO%RMF25_TABLE  (1:NumClass) )
    noahmp%biochem%param%RespMaintStem25C       = sum( Wgt * NoahmpIO%RMS25_TABLE  (1:NumClass) )
    noahmp%biochem%param%RespMaintRoot25C       = sum( Wgt * NoahmpIO%RMR25_TABLE  (1:NumClass) )
    noahmp%biochem%param%WoodToRootRatio        = sum( Wgt * NoahmpIO%WRRAT_TABLE  (1:NumClass) )
    noahmp%biochem%param%WoodPoolIndex          = sum( Wgt * NoahmpIO%WDPOOL_TABLE (1:NumClass) )
    noahmp%biochem%param%TurnoverCoeffLeafVeg   = sum( Wgt * NoahmpIO%LTOVRC_TABLE (1:NumClass) )
    noahmp%biochem%param%TemperaureLeafFreeze   = sum( Wgt * NoahmpIO%TDLEF_TABLE  (1:NumClass) )
    noahmp%biochem%param%LeafDeathWaterCoeffVeg = sum( Wgt * NoahmpIO%DILEFW_TABLE (1:NumClass) )
    noahmp%biochem%param%LeafDeathTempCoeffVeg  = sum( Wgt * NoahmpIO%DILEFC_TABLE (1:NumClass) )
    noahmp%biochem%param%GrowthRespFrac         = sum( Wgt * NoahmpIO%FRAGR_TABLE  (1:NumClass) )
    noahmp%biochem%param%MicroRespCoeff         = sum( Wgt * NoahmpIO%MRP_TABLE    (1:NumClass) )
    noahmp%biochem%param%TemperatureMinPhotosyn = sum( Wgt * NoahmpIO%TMIN_TABLE   (1:NumClass) )
    noahmp%biochem%param%LeafAreaPerMass1side   = sum( Wgt * NoahmpIO%SLA_TABLE    (1:NumClass) )
    noahmp%biochem%param%StemAreaIndexMin       = sum( Wgt * NoahmpIO%XSAMIN_TABLE (1:NumClass) )
    noahmp%biochem%param%WoodAllocFac           = sum( Wgt * NoahmpIO%BF_TABLE     (1:NumClass) )
    noahmp%biochem%param%WaterStressCoeff       = sum( Wgt * NoahmpIO%WSTRC_TABLE  (1:NumClass) )
    noahmp%biochem%param%LeafAreaIndexMin       = sum( Wgt * NoahmpIO%LAIMIN_TABLE (1:NumClass) )
    noahmp%biochem%param%TurnoverCoeffRootVeg   = sum( Wgt * NoahmpIO%RTOVRC_TABLE (1:NumClass) )
    noahmp%biochem%param%WoodRespCoeff          = sum( Wgt * NoahmpIO%RSWOODC_TABLE(1:NumClass) )

    ! photosynthetic pathway: C3 if the weight of the C3 classes exceeds 0.5
    if ( sum( Wgt * NoahmpIO%C3PSN_TABLE(1:NumClass) ) > 0.5 ) then
       noahmp%biochem%param%PhotosynPathC3 = 1.0
    else
       noahmp%biochem%param%PhotosynPathC3 = 0.0
    endif

    ! rooting: weighted root depth (bottom of layer NROOT of each class), then the nearest soil layer
    RootDepthMean = 0.0
    do LayerIndex = 1, NumClass
       if ( Wgt(LayerIndex) > 0.0 ) then
          RootDepthMean = RootDepthMean + Wgt(LayerIndex) * &
             RootDepthStd( max(1, min(4, nint(NoahmpIO%NROOT_TABLE(LayerIndex)))) )   ! NROOT counts the 4 standard layers
       endif
    enddo
    LayerBest = 1
    DiffBest  = abs( -DepthSoilLayer(1) - RootDepthMean )
    do LayerIndex = 2, NumSoilLayer
       DiffLayer = abs( -DepthSoilLayer(LayerIndex) - RootDepthMean )
       if ( DiffLayer < DiffBest - 1.0e-6 ) then
          DiffBest  = DiffLayer
          LayerBest = LayerIndex
       endif
    enddo
    noahmp%water%param%NumSoilLayerRoot = LayerBest

    deallocate( Wgt )
    end associate

  end subroutine UrbanTileParameters

end module EnergyVarInTransferMod
