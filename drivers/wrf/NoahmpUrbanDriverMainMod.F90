module NoahmpUrbanDriverMainMod

!--------------------------------------------------------------------------
!  SUBROUTINE noahmp_urban seperated from module_sf_noahmpdrv.F
!  P. Valayamkunnath C. He & refactor team (April 08 2022)
!  The entire urban code is not refactored.
!--------------------------------------------------------------------------
 
  implicit none
  
  ! Whether BEP-BEM's garden has been given its soil and plant from the
  ! Noah-MP table (GARDEN_SOILTYP, GARDEN_VEGTYP); done once, the table is fixed.
  logical, save :: garden_land_from_table = .false.
  
contains

  subroutine noahmp_urban(NoahmpIO, sf_urban_physics,  NSOIL, DZS, TSLB, SMOIS, SH2O,       &
                             IVGTYP,  ITIMESTEP,                                           & ! IN : Model configuration 
                                 DT,            XTIME,     COSZ_URB2D,     XLAT_URB2D,       & ! IN : Time/Space-related
                                T3D,           QV3D,          U_PHY,      V_PHY,   SWDOWN,  & ! IN : Forcing
                             SWDDIR,         SWDDIF,                                        &
		                GLW,          P8W3D,         RAINBL,       DZ8W,      ZNT,  & ! IN : Forcing
                                TSK,            HFX,            QFX,         LH,   GRDFLX,  & ! IN/OUT : LSM 
		             ALBEDO,          EMISS,           QSFC,                        & ! IN/OUT : LSM 
                            ids,ide,        jds,jde,        kds,kde,                        &
                            ims,ime,        jms,jme,        kms,kme,                        &
                            its,ite,        jts,jte,        kts,kte,                        &
                         cmr_sfcdif,     chr_sfcdif,     cmc_sfcdif,                        &
	                 chc_sfcdif,    cmgr_sfcdif,    chgr_sfcdif,                        &
                           tr_urb2d,       tb_urb2d,       tg_urb2d,                        & !H urban
	                   tc_urb2d,       qc_urb2d,       uc_urb2d,                        & !H urban
                         xxxr_urb2d,     xxxb_urb2d,     xxxg_urb2d, xxxc_urb2d,            & !H urban
                          trl_urb3d,      tbl_urb3d,      tgl_urb3d,                        & !H urban
                           sh_urb2d,       lh_urb2d,        g_urb2d,   rn_urb2d,  ts_urb2d, & !H urban
                         psim_urb2d,     psih_urb2d,      u10_urb2d,  v10_urb2d,            & !O urban
                       GZ1OZ0_urb2d,     AKMS_URB2D,                                        & !O urban
                          th2_urb2d,       q2_urb2d,      ust_urb2d,                        & !O urban
                         declin_urb,      omg_urb2d,                                        & !I urban
                    num_roof_layers,num_wall_layers,num_road_layers,                        & !I urban
                                dzr,            dzb,            dzg,                        & !I urban
                         cmcr_urb2d,      tgr_urb2d,     tgrl_urb3d,  smr_urb3d,            & !H urban
                        drelr_urb2d,    drelb_urb2d,    drelg_urb2d,                        & !H urban
                      flxhumr_urb2d,  flxhumb_urb2d,  flxhumg_urb2d,                        & !H urban
                       tvg_urb2d,      xxxvg_urb2d,    tvgl_urb3d,     smg_urb3d, tt_urb2d, & !H urban
                      cmcg_urb2d, flxhumvg_urb2d, flxhumt_urb2d,                            & !H urban
                             julian,          julyr,                                        & !H urban
	                          frc_urb2d,   fad_urb3d, pv_frc_urb2d, gr_frc_urb2d,              &
		                   garden_frc_urb2d, tree_frc_urb2d, lai_tree_urb2d, lev_tree_urb2d,   &
		                      albr_urb2d,                                                          &
	                      albg_urb2d,      albb_urb2d,    epsr_urb2d, epsg_urb2d, epsb_urb2d, &
	                  textile_frc_urb2d,textile_level_urb2d,                              &
	                     aksr_urb2d,aksb_urb2d,aksg_urb2d,                                &
	                     capr_urb2d,capb_urb2d,capg_urb2d,                                &
                         aksr_urb3d,aksb_urb3d,capr_urb3d,capb_urb3d,                    &
                         roof_dz_urb3d,wall_dz_urb3d,thickr_urb2d,thickb_urb2d,ac_frc_urb2d, &
                         utype_urb2d,                                                        & !I urban
                                chs,           chs2,           cqs2,                        & !H
                      num_urban_ndm,num_urban_nwr,urban_map_zrd,urban_map_zwd,urban_map_gd, & !I multi-layer urban
                       urban_map_zd,  urban_map_zdf,   urban_map_bd, urban_map_wd,          & !I multi-layer urban
                      urban_map_gbd,  urban_map_fbd, urban_map_zgrd,                        & !I multi-layer urban
                       num_urban_hi,                                                        & !I multi-layer urban
                          tgb_urb4d,            & !H multi-layer urban
                        sf_ac_urb3d,    lf_ac_urb3d,    cm_ac_urb3d,                        & !H multi-layer urban
                       sfvent_urb3d,   lfvent_urb3d,                                        & !H multi-layer urban
                         sfr_urb3d,  sfg_urb3d,            & !H multi-layer urban
                        ep_pv_urb3d,     t_pv_urb3d,                                        & !RMS
                          qgr_urb3d,  tgr_urb3d,            & !RMS
                        drain_urb4d,  draingr_urb3d,     sfrv_urb3d, lfrv_urb3d,            & !RMS
                          dgr_urb3d,       dg_urb3d,      lfr_urb3d,  lfg_urb3d,            & !RMS
                          tgv_urb4d,     sfgv_urb3d,     lfgv_urb3d,   qg_urb4d,            & !GARDEN
                          t_text_urb3d,  sftt_urb3d,     sftb_urb3d,                       & !textile
                          tmr_11,tmr_12,tmr_13,tmr_21,tmr_22,tmr_23,                        & !WRF COMFORT
                          comf_10,comf_50,comf_90,hist_comf,num_urban_ncomf,history_interval,&
                           lp_urb2d,       hi_urb2d,       lb_urb2d,  hgt_urb2d,            & !H multi-layer urban
                           mh_urb2d,     stdh_urb2d,       lf_urb2d,                        & !SLUCM
                         lf_urb2d_s,       z0_urb2d,         vegfra,                        & !SLUCM
                             th_phy,            rho,          p_phy,        ust,            & !I multi-layer urban
                                gmt,         julday,          xlong,       xlat,            & !I multi-layer urban
                            a_u_bep,        a_v_bep,        a_t_bep,    a_q_bep,            & !O multi-layer urban
                            a_e_bep,        b_u_bep,        b_v_bep,                        & !O multi-layer urban
                            b_t_bep,        b_q_bep,        b_e_bep,    dlg_bep,            & !O multi-layer urban
                           dl_u_bep,         sf_bep,         vl_bep,   BW_URB2D, SW_URB2D, & !O multi-layer urban
                           urban_morphology_type,use_wudapt_lcz,km_opt,veg_runoff_urb2d,draingd_urb3d,acwater_urb3d,imp_runoff_urb2d, &
                           tsroad_urb2d,tsroof_urb2d,comf_shaded_urb2d,comf_exposed_urb2d,                         &
                           t2g_urb2d,t2r_urb2d,tcan_urb2d,ucan_urb2d,qcan_urb2d,ustm,  &
                           tgb_crown_urb4d,tgv_crown_urb4d,qg_crown_urb4d,dg_crown_urb3d, &
                           tsimp_urb2d,tsimp_open_urb2d,tsimp_crown_urb2d,           & !ESK floor surfaces
                           tsgarden_urb2d,tsgarden_open_urb2d,tsgarden_crown_urb2d,  & !ESK
                           lad_tree_urb3d,                                           & !ESK tree LAD per level
                           tree_water_urb2d,                                         & !ESK water on the tree leaves
                           tsroad_open_urb2d,tsroad_crown_urb2d,domain_id,current_timestr,last_step, &
                           wb_frc_urb2d,twb_urb4d,tgwb_urb4d,tswb_urb2d,wb_use_urb2d,tree_beam_opt  &      !ESK namelist switch tree_beam_opt (1 ray traced, 0 analytic shade + Beer)
                 )

  USE module_sf_urban,    only: urban, TREE_ROOT_LAYERS, GARDEN_SOILTYP, GARDEN_VEGTYP
  USE module_sf_bep_bem,  only: bep_bem, compute_root_zone_stress, set_garden_land_parameters, &
       distribute_root_water_uptake, latent_bep => latent
  USE module_ra_gfdleta,  only: cal_mon_day
  USE module_model_constants, only: KARMAN, CP, XLV, RHOWATER
  USE NoahmpIOVarType,    only: NoahmpIO_type

!----------------------------------------------------------------
    IMPLICIT NONE
!----------------------------------------------------------------

    type(NoahmpIO_type), intent(in) :: NoahmpIO
    INTEGER,                                         INTENT(IN   ) ::  sf_urban_physics   ! urban physics option
    INTEGER,                                         INTENT(IN   ) ::  NSOIL     ! number of soil layers
    REAL,    DIMENSION(1:nsoil),                     INTENT(IN   ) ::  DZS       ! thickness of soil layers [m]
    REAL,    DIMENSION( ims:ime, 1:nsoil, jms:jme ), INTENT(IN   ) ::  TSLB      ! soil temperature [K]
    REAL,    DIMENSION( ims:ime, 1:nsoil, jms:jme ), INTENT(INOUT) ::  SMOIS     ! volumetric soil moisture [m3/m3]
    REAL,    DIMENSION( ims:ime, 1:nsoil, jms:jme ), INTENT(INOUT) ::  SH2O      ! volumetric liquid soil moisture [m3/m3]
    INTEGER, DIMENSION( ims:ime,          jms:jme ), INTENT(IN   ) ::  IVGTYP    ! vegetation type
    INTEGER,                                         INTENT(IN   ) ::  ITIMESTEP ! timestep number
    INTEGER,                                         INTENT(IN   ) ::  urban_morphology_type
    INTEGER,                                         INTENT(IN   ) ::  use_wudapt_lcz
    REAL, OPTIONAL, INTENT(INOUT) :: veg_runoff_urb2d(ims:ime,jms:jme)
    REAL, OPTIONAL, INTENT(INOUT) :: draingd_urb3d(ims:ime,jms:jme)
    REAL, OPTIONAL, INTENT(INOUT) :: acwater_urb3d(ims:ime,jms:jme)
    REAL, OPTIONAL, INTENT(INOUT) :: imp_runoff_urb2d(ims:ime,jms:jme)
    REAL, OPTIONAL, INTENT(INOUT) :: tsroad_urb2d(ims:ime,jms:jme)
    REAL, OPTIONAL, INTENT(INOUT) :: tsroof_urb2d(ims:ime,jms:jme)
    ! Median thermal comfort under the tree canopy and outside it.
    REAL, OPTIONAL, INTENT(INOUT) :: t2g_urb2d(ims:ime,jms:jme)
    REAL, OPTIONAL, INTENT(INOUT) :: t2r_urb2d(ims:ime,jms:jme)
    REAL, OPTIONAL, INTENT(INOUT) :: tcan_urb2d(ims:ime,jms:jme)
    REAL, OPTIONAL, INTENT(INOUT) :: ucan_urb2d(ims:ime,jms:jme)
    REAL, OPTIONAL, INTENT(INOUT) :: qcan_urb2d(ims:ime,jms:jme)
    REAL, OPTIONAL, INTENT(INOUT) :: comf_shaded_urb2d(ims:ime,jms:jme)
    REAL, OPTIONAL, INTENT(INOUT) :: comf_exposed_urb2d(ims:ime,jms:jme)
    INTEGER, OPTIONAL,                               INTENT(IN   ) ::  km_opt    ! dynamics option: friction velocity of the rural stress, diagnostics
    REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ),   INTENT(IN   ) ::  ustm      ! surface layer's u* without the convective velocity scale
    REAL,                                            INTENT(IN   ) ::  DT        ! timestep [s]
    REAL,                                            INTENT(IN   ) ::  XTIME     ! forecast time [min]
    REAL,    DIMENSION( ims:ime,          jms:jme ), INTENT(IN   ) ::  COSZ_URB2D
    REAL,    DIMENSION( ims:ime,          jms:jme ), INTENT(IN   ) ::  XLAT_URB2D
    REAL,    DIMENSION( ims:ime, kms:kme, jms:jme ), INTENT(IN   ) ::  T3D       ! 3D atmospheric temperature valid at mid-levels [K]
    REAL,    DIMENSION( ims:ime, kms:kme, jms:jme ), INTENT(IN   ) ::  QV3D      ! 3D water vapor mixing ratio [kg/kg_dry]
    REAL,    DIMENSION( ims:ime, kms:kme, jms:jme ), INTENT(IN   ) ::  U_PHY     ! 3D U wind component [m/s]
    REAL,    DIMENSION( ims:ime, kms:kme, jms:jme ), INTENT(IN   ) ::  V_PHY     ! 3D V wind component [m/s]
    REAL,    DIMENSION( ims:ime,          jms:jme ), INTENT(IN   ) ::  SWDOWN    ! solar down at surface [W m-2]
    REAL,    DIMENSION( ims:ime,          jms:jme ), INTENT(IN   ) ::  SWDDIF    ! solar down at surface [W m-2]
    REAL,    DIMENSION( ims:ime,          jms:jme ), INTENT(IN   ) ::  SWDDIR    ! solar down at surface [W m-2]
    REAL,    DIMENSION( ims:ime,          jms:jme ), INTENT(IN   ) ::  GLW       ! longwave down at surface [W m-2]
    REAL,    DIMENSION( ims:ime, kms:kme, jms:jme ), INTENT(IN   ) ::  P8W3D     ! 3D pressure, valid at interface [Pa]
    REAL,    DIMENSION( ims:ime,          jms:jme ), INTENT(IN   ) ::  RAINBL    ! total input precipitation [mm]
    REAL,    DIMENSION( ims:ime, kms:kme, jms:jme ), INTENT(IN   ) ::  DZ8W      ! thickness of atmo layers [m]
    REAL,    DIMENSION( ims:ime,          jms:jme ), INTENT(INOUT) ::  ZNT       ! combined z0 sent to coupled model
    REAL,    DIMENSION( ims:ime,          jms:jme ), INTENT(INOUT) ::  TSK       ! surface radiative temperature [K]
    REAL,    DIMENSION( ims:ime,          jms:jme ), INTENT(INOUT) ::  HFX       ! sensible heat flux [W m-2]
    REAL,    DIMENSION( ims:ime,          jms:jme ), INTENT(INOUT) ::  QFX       ! latent heat flux [kg s-1 m-2]
    REAL,    DIMENSION( ims:ime,          jms:jme ), INTENT(INOUT) ::  LH        ! latent heat flux [W m-2]
    REAL,    DIMENSION( ims:ime,          jms:jme ), INTENT(INOUT) ::  GRDFLX    ! ground/snow heat flux [W m-2]
    REAL,    DIMENSION( ims:ime,          jms:jme ), INTENT(INOUT) ::  ALBEDO    ! total grid albedo []
    REAL,    DIMENSION( ims:ime,          jms:jme ), INTENT(INOUT) ::  EMISS     ! surface bulk emissivity
    REAL,    DIMENSION( ims:ime,          jms:jme ), INTENT(INOUT) ::  QSFC      ! bulk surface mixing ratio

    INTEGER,  INTENT(IN   )   ::     ids,ide, jds,jde, kds,kde,  &  ! d -> domain
         &                           ims,ime, jms,jme, kms,kme,  &  ! m -> memory
         &                           its,ite, jts,jte, kts,kte      ! t -> tile

! input variables surface_driver --> lsm

     INTEGER,                                                INTENT(IN   ) :: num_roof_layers
     INTEGER,                                                INTENT(IN   ) :: num_wall_layers
     INTEGER,                                                INTENT(IN   ) :: num_road_layers

     INTEGER,        DIMENSION( ims:ime, jms:jme ),          INTENT(IN   ) :: UTYPE_URB2D
     REAL,           DIMENSION( ims:ime, jms:jme ),          INTENT(IN   ) :: FRC_URB2D
     REAL,           DIMENSION( ims:ime, kms:kme, jms:jme ), INTENT(INOUT) :: FAD_URB3D
     REAL,           DIMENSION( ims:ime, jms:jme ),          INTENT(INOUT) :: PV_FRC_URB2D
     REAL,           DIMENSION( ims:ime, jms:jme ),          INTENT(INOUT) :: GR_FRC_URB2D
     REAL,           DIMENSION( ims:ime, jms:jme ),          INTENT(INOUT) :: GARDEN_FRC_URB2D
     REAL,           DIMENSION( ims:ime, jms:jme ),          INTENT(INOUT) :: TREE_FRC_URB2D
     REAL,           DIMENSION( ims:ime, jms:jme ),          INTENT(INOUT) :: LAI_TREE_URB2D
     REAL,           DIMENSION( ims:ime, jms:jme ),          INTENT(INOUT) :: LEV_TREE_URB2D
     REAL,           DIMENSION( ims:ime, jms:jme ),          INTENT(INOUT) :: ALBR_URB2D
     REAL,           DIMENSION( ims:ime, jms:jme ),          INTENT(INOUT) :: ALBG_URB2D
     REAL,           DIMENSION( ims:ime, jms:jme ),          INTENT(INOUT) :: ALBB_URB2D
     REAL,           DIMENSION( ims:ime, jms:jme ),          INTENT(INOUT) :: EPSR_URB2D
     REAL,           DIMENSION( ims:ime, jms:jme ),          INTENT(INOUT) :: EPSG_URB2D
     REAL,           DIMENSION( ims:ime, jms:jme ),          INTENT(INOUT) :: EPSB_URB2D
     REAL,           DIMENSION( ims:ime, jms:jme ),          INTENT(INOUT) :: TEXTILE_FRC_URB2D
     REAL,           DIMENSION( ims:ime, jms:jme ),          INTENT(INOUT) :: TEXTILE_LEVEL_URB2D
     REAL,           DIMENSION( ims:ime, jms:jme ),          INTENT(INOUT) :: AKSR_URB2D,AKSB_URB2D,AKSG_URB2D
     REAL,           DIMENSION( ims:ime, jms:jme ),          INTENT(INOUT) :: CAPR_URB2D,CAPB_URB2D,CAPG_URB2D
     REAL, DIMENSION(ims:ime,1:num_urban_nwr,jms:jme), INTENT(INOUT) :: &
          AKSR_URB3D,AKSB_URB3D,CAPR_URB3D,CAPB_URB3D,ROOF_DZ_URB3D,WALL_DZ_URB3D
     REAL, DIMENSION(ims:ime,jms:jme), INTENT(INOUT) :: THICKR_URB2D,THICKB_URB2D
     REAL, DIMENSION(ims:ime,jms:jme), INTENT(INOUT) :: AC_FRC_URB2D

     REAL, OPTIONAL, DIMENSION(1:num_roof_layers),           INTENT(IN   ) :: DZR
     REAL, OPTIONAL, DIMENSION(1:num_wall_layers),           INTENT(IN   ) :: DZB
     REAL, OPTIONAL, DIMENSION(1:num_road_layers),           INTENT(IN   ) :: DZG
     REAL, OPTIONAL,                                         INTENT(IN   ) :: DECLIN_URB
     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ),          INTENT(IN   ) :: OMG_URB2D
     REAL, OPTIONAL, DIMENSION( ims:ime, kms:kme, jms:jme ), INTENT(IN   ) :: TH_PHY
     REAL, OPTIONAL, DIMENSION( ims:ime, kms:kme, jms:jme ), INTENT(IN   ) :: P_PHY
     REAL, OPTIONAL, DIMENSION( ims:ime, kms:kme, jms:jme ), INTENT(IN   ) :: RHO

     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ),          INTENT(INOUT) :: UST
     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ),          INTENT(INOUT) :: CHS, CHS2, CQS2

     INTEGER,  INTENT(IN   )   ::  julian, julyr                  !urban

! local variables lsm --> urban

     INTEGER :: UTYPE_URB ! urban type [urban=1, suburban=2, rural=3]
     REAL    :: TA_URB       ! potential temp at 1st atmospheric level [K]
     REAL    :: QA_URB       ! mixing ratio at 1st atmospheric level  [kg/kg]
     REAL    :: UA_URB       ! wind speed at 1st atmospheric level    [m/s]
     REAL    :: U1_URB       ! u at 1st atmospheric level             [m/s]
     REAL    :: V1_URB       ! v at 1st atmospheric level             [m/s]
     REAL    :: SSG_URB      ! downward total short wave radiation    [W/m/m]
     REAL    :: LLG_URB      ! downward long wave radiation           [W/m/m]
     REAL    :: RAIN_URB     ! precipitation                          [mm/h]
     REAL    :: RHOO_URB     ! air density                            [kg/m^3]
     REAL    :: ZA_URB       ! first atmospheric level                [m]
     REAL    :: DELT_URB     ! time step                              [s]
     REAL    :: SSGD_URB     ! downward direct short wave radiation   [W/m/m]
     REAL    :: SSGQ_URB     ! downward diffuse short wave radiation  [W/m/m]
     REAL    :: GARDEN_SOIL(7), GARDEN_PLANT(5), GARDEN_LAI(12)  ! garden classes from the table
     REAL    :: XLAT_URB     ! latitude                               [deg]
     REAL    :: COSZ_URB     ! cosz
     REAL    :: OMG_URB      ! hour angle
     REAL    :: ZNT_URB      ! roughness length                       [m]
     REAL    :: TR_URB
     REAL    :: TB_URB
     REAL    :: TG_URB
     REAL    :: TC_URB
     REAL    :: QC_URB
     REAL    :: UC_URB
     REAL    :: XXXR_URB
     REAL    :: XXXB_URB
     REAL    :: XXXG_URB
     REAL    :: XXXC_URB
     REAL, DIMENSION(1:num_roof_layers) :: TRL_URB  ! roof layer temp [K]
     REAL, DIMENSION(1:num_wall_layers) :: TBL_URB  ! wall layer temp [K]
     REAL, DIMENSION(1:num_road_layers) :: TGL_URB  ! road layer temp [K]
     LOGICAL  :: LSOLAR_URB

!===hydrological variable for single layer UCM===

     INTEGER :: jmonth, jday
     REAL    :: DRELR_URB
     REAL    :: DRELB_URB
     REAL    :: DRELG_URB
     REAL    :: FLXHUMR_URB
     REAL    :: FLXHUMB_URB
     REAL    :: FLXHUMG_URB
     REAL    :: TVG_URB
     REAL    :: TT_URB
     REAL    :: XXXVG_URB
     REAL    :: CMCG_URB
     REAL    :: FLXHUMVG_URB
     REAL    :: FLXHUMT_URB
     REAL    :: CMCR_URB
     REAL    :: TGR_URB

     REAL, DIMENSION(1:num_roof_layers) :: SMR_URB  ! green roof layer moisture
     REAL, DIMENSION(1:num_roof_layers) :: TGRL_URB ! green roof layer temp [K]
     REAL, DIMENSION(1:num_road_layers) :: TVGL_URB ! vegetated ground layer temp [K]
     REAL, DIMENSION(1:num_road_layers) :: SMG_URB  ! vegetated ground layer moisture

     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ),                    INTENT(INOUT) :: DRELR_URB2D
     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ),                    INTENT(INOUT) :: DRELB_URB2D
     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ),                    INTENT(INOUT) :: DRELG_URB2D
     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ),                    INTENT(INOUT) :: FLXHUMR_URB2D
     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ),                    INTENT(INOUT) :: FLXHUMB_URB2D
     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ),                    INTENT(INOUT) :: FLXHUMG_URB2D
     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ),                    INTENT(INOUT) :: TVG_URB2D
     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ),                    INTENT(INOUT) :: TT_URB2D
     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ),                    INTENT(INOUT) :: XXXVG_URB2D
     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ),                    INTENT(INOUT) :: CMCG_URB2D
     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ),                    INTENT(INOUT) :: FLXHUMVG_URB2D
     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ),                    INTENT(INOUT) :: FLXHUMT_URB2D
     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ),                    INTENT(INOUT) :: CMCR_URB2D
     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ),                    INTENT(INOUT) :: TGR_URB2D

     REAL, OPTIONAL, DIMENSION( ims:ime, 1:num_roof_layers, jms:jme ), INTENT(INOUT) :: TGRL_URB3D
     REAL, OPTIONAL, DIMENSION( ims:ime, 1:num_roof_layers, jms:jme ), INTENT(INOUT) :: SMR_URB3D
     REAL, OPTIONAL, DIMENSION( ims:ime, 1:num_road_layers, jms:jme ), INTENT(INOUT) :: TVGL_URB3D
     REAL, OPTIONAL, DIMENSION( ims:ime, 1:num_road_layers, jms:jme ), INTENT(INOUT) :: SMG_URB3D


! state variable surface_driver <--> lsm <--> urban

     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ), INTENT(INOUT) :: TR_URB2D
     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ), INTENT(INOUT) :: TB_URB2D
     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ), INTENT(INOUT) :: TG_URB2D
     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ), INTENT(INOUT) :: TC_URB2D
     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ), INTENT(INOUT) :: QC_URB2D
     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ), INTENT(INOUT) :: UC_URB2D
     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ), INTENT(INOUT) :: XXXR_URB2D
     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ), INTENT(INOUT) :: XXXB_URB2D
     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ), INTENT(INOUT) :: XXXG_URB2D
     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ), INTENT(INOUT) :: XXXC_URB2D
     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ), INTENT(INOUT) :: SH_URB2D
     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ), INTENT(INOUT) :: LH_URB2D
     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ), INTENT(INOUT) :: G_URB2D
     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ), INTENT(INOUT) :: RN_URB2D
     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ), INTENT(INOUT) :: TS_URB2D

     REAL, OPTIONAL, DIMENSION( ims:ime, 1:num_roof_layers, jms:jme ), INTENT(INOUT) :: TRL_URB3D
     REAL, OPTIONAL, DIMENSION( ims:ime, 1:num_wall_layers, jms:jme ), INTENT(INOUT) :: TBL_URB3D
     REAL, OPTIONAL, DIMENSION( ims:ime, 1:num_road_layers, jms:jme ), INTENT(INOUT) :: TGL_URB3D

! output variable lsm --> surface_driver

     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ), INTENT(OUT) :: PSIM_URB2D
     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ), INTENT(OUT) :: PSIH_URB2D
     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ), INTENT(OUT) :: GZ1OZ0_URB2D
     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ), INTENT(OUT) :: U10_URB2D
     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ), INTENT(OUT) :: V10_URB2D
     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ), INTENT(OUT) :: TH2_URB2D
     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ), INTENT(OUT) :: Q2_URB2D
     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ), INTENT(OUT) :: AKMS_URB2D
     REAL,           DIMENSION( ims:ime, jms:jme ), INTENT(OUT) :: UST_URB2D


! output variables urban --> lsm

     REAL :: TS_URB           ! surface radiative temperature    [K]
     REAL :: QS_URB           ! surface humidity                 [-]
     REAL :: SH_URB           ! sensible heat flux               [W/m/m]
     REAL :: LH_URB           ! latent heat flux                 [W/m/m]
     REAL :: LH_KINEMATIC_URB ! latent heat flux, kinetic  [kg/m/m/s]
     REAL :: SW_URB           ! upward short wave radiation flux [W/m/m]
     REAL :: ALB_URB          ! time-varying albedo            [fraction]
     REAL :: LW_URB           ! upward long wave radiation flux  [W/m/m]
     REAL :: G_URB            ! heat flux into the ground        [W/m/m]
     REAL :: RN_URB           ! net radiation                    [W/m/m]
     REAL :: PSIM_URB         ! shear f for momentum             [-]
     REAL :: PSIH_URB         ! shear f for heat                 [-]
     REAL :: GZ1OZ0_URB       ! shear f for heat                 [-]
     REAL :: U10_URB          ! wind u component at 10 m         [m/s]
     REAL :: V10_URB          ! wind v component at 10 m         [m/s]
     REAL :: TH2_URB          ! potential temperature at 2 m     [K]
     REAL :: Q2_URB           ! humidity at 2 m                  [-]
     REAL :: CHS_URB
     REAL :: CHS2_URB
     REAL :: UST_URB

! NUDAPT Parameters urban --> lam

     REAL :: mh_urb
     REAL :: stdh_urb
     REAL :: lp_urb
     REAL :: hgt_urb
     REAL, DIMENSION(4) :: lf_urb

! Distributed aerodynamics parameters
     REAL :: lf_urb_s
     REAL :: z0_urb
     REAL :: vegfrac

! Local variables

     INTEGER :: I,J,K,NS
     INTEGER :: ISLTYP_URB
     REAL :: Q1
     REAL :: SMCWLT_URB
     REAL :: SMCREF_URB
     REAL, DIMENSION(ims:ime,jms:jme) :: BETA_URB2D
     REAL, DIMENSION(ims:ime,jms:jme) :: BTQ_URB2D
     REAL, DIMENSION(ims:ime,jms:jme) :: TREE_SMCWLT_URB2D
     REAL, DIMENSION(ims:ime,jms:jme) :: TREE_SMCREF_URB2D
     REAL, DIMENSION(ims:ime,jms:jme) :: TREE_AVAIL_URB2D !ESK root water above wilting [m]; < 0 unknown
     REAL, DIMENSION(1:NSOIL) :: TREE_UPTAKE_DEPTH
     REAL, DIMENSION(1:NSOIL) :: SH2O_COL
     LOGICAL :: tab_ok
     INTEGER :: ntab_wlt, ntab_ref, nroot_l
     REAL :: TREE_DEMAND_DEPTH,TREE_SHARE

! Noah UA changes

     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ),                     INTENT(INOUT) :: CMR_SFCDIF
     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ),                     INTENT(INOUT) :: CHR_SFCDIF
     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ),                     INTENT(INOUT) :: CMGR_SFCDIF
     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ),                     INTENT(INOUT) :: CHGR_SFCDIF
     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ),                     INTENT(INOUT) :: CMC_SFCDIF
     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ),                     INTENT(INOUT) :: CHC_SFCDIF

! Variables for multi-layer UCM

     REAL, OPTIONAL,                                                    INTENT(IN   ) :: GMT
     INTEGER, OPTIONAL,                                                 INTENT(IN   ) :: JULDAY
     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ),                     INTENT(IN   ) :: XLAT, XLONG
     INTEGER,                                                           INTENT(IN   ) :: num_urban_ndm,num_urban_nwr
     INTEGER,                                                           INTENT(IN   ) :: urban_map_zrd
     INTEGER,                                                           INTENT(IN   ) :: urban_map_zwd
     INTEGER,                                                           INTENT(IN   ) :: urban_map_gd
     INTEGER,                                                           INTENT(IN   ) :: urban_map_zd
     INTEGER,                                                           INTENT(IN   ) :: urban_map_zdf
     INTEGER,                                                           INTENT(IN   ) :: urban_map_bd
     INTEGER,                                                           INTENT(IN   ) :: urban_map_wd
     INTEGER,                                                           INTENT(IN   ) :: urban_map_gbd
     INTEGER,                                                           INTENT(IN   ) :: urban_map_fbd
     INTEGER,                                                           INTENT(IN   ) :: urban_map_zgrd
     INTEGER,                                                           INTENT(IN   ) :: NUM_URBAN_HI
     REAL, OPTIONAL, DIMENSION( ims:ime, 1:num_urban_hi, jms:jme ),     INTENT(IN   ) :: hi_urb2d
     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ),                     INTENT(IN   ) :: lp_urb2d
     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ),                     INTENT(IN   ) :: lb_urb2d
     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ),                     INTENT(IN   ) :: hgt_urb2d
     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ),                     INTENT(IN   ) :: mh_urb2d
     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ),                     INTENT(IN   ) :: stdh_urb2d
     REAL, OPTIONAL, DIMENSION( ims:ime, 4, jms:jme ),                  INTENT(IN   ) :: lf_urb2d
     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ),                     INTENT(IN   ) :: lf_urb2d_s
     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ),                     INTENT(IN   ) :: z0_urb2d
     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ),                     INTENT(IN   ) :: vegfra

     REAL, OPTIONAL, DIMENSION( ims:ime, 1:urban_map_gd , jms:jme ),    INTENT(INOUT) :: tgb_urb4d
     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ),                     INTENT(INOUT) :: lf_ac_urb3d
     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ),                     INTENT(INOUT) :: sf_ac_urb3d
     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ),                     INTENT(INOUT) :: cm_ac_urb3d
     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ),                     INTENT(INOUT) :: sfvent_urb3d
     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ),                     INTENT(INOUT) :: lfvent_urb3d
     REAL, OPTIONAL, DIMENSION( ims:ime, 1:urban_map_zdf, jms:jme ),    INTENT(INOUT) :: sfr_urb3d
     REAL, OPTIONAL, DIMENSION( ims:ime, 1:num_urban_ndm, jms:jme ),    INTENT(INOUT) :: sfg_urb3d
     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ), INTENT(INOUT) :: ep_pv_urb3d !GRZ
     REAL, OPTIONAL, DIMENSION( ims:ime, 1:urban_map_zdf, jms:jme ), INTENT(INOUT) :: t_pv_urb3d !GRZ
     REAL, OPTIONAL, DIMENSION( ims:ime,jms:jme ), INTENT(INOUT) :: qgr_urb3d  !GRZ
     REAL, OPTIONAL, DIMENSION( ims:ime,jms:jme ), INTENT(INOUT) :: tgr_urb3d  !GRZ
     REAL, OPTIONAL, DIMENSION( ims:ime, 1:urban_map_zdf, jms:jme ),INTENT(INOUT) :: drain_urb4d !GRZ
     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ), INTENT(INOUT) :: draingr_urb3d !GRZ
     REAL, OPTIONAL, DIMENSION( ims:ime, 1:urban_map_zdf, jms:jme ),INTENT(INOUT) :: sfrv_urb3d !GRZ
     REAL, OPTIONAL, DIMENSION( ims:ime, 1:urban_map_zdf, jms:jme ),INTENT(INOUT) :: lfrv_urb3d !GRZ
     REAL, OPTIONAL, DIMENSION( ims:ime, 1:urban_map_zdf, jms:jme ),INTENT(INOUT) :: dgr_urb3d !GRZ
     REAL, OPTIONAL, DIMENSION( ims:ime, 1:num_urban_ndm, jms:jme ),INTENT(INOUT) :: dg_urb3d !GRZ
     REAL, OPTIONAL, DIMENSION( ims:ime, 1:urban_map_zdf, jms:jme ),INTENT(INOUT) :: lfr_urb3d !GRZ
     REAL, OPTIONAL, DIMENSION( ims:ime, 1:num_urban_ndm, jms:jme ),INTENT(INOUT) :: lfg_urb3d !GRZ
     REAL, OPTIONAL, DIMENSION( ims:ime, 1:urban_map_gd, jms:jme ), INTENT(INOUT) :: tgv_urb4d !GARDEN
     REAL, OPTIONAL, DIMENSION( ims:ime, 1:urban_map_gd, jms:jme ), INTENT(INOUT) :: qg_urb4d !GARDEN
    ! Floor beneath street-tree crowns (floor tiles of BEP-BEM): restart state of
    ! the crown tile and the radiative temperature of each floor tile.
     REAL, OPTIONAL, DIMENSION( ims:ime, 1:urban_map_gd, jms:jme ), INTENT(INOUT) :: tgb_crown_urb4d
    REAL, OPTIONAL, DIMENSION( ims:ime, 1:urban_map_gd, jms:jme ), INTENT(INOUT) :: tgv_crown_urb4d
    REAL, OPTIONAL, DIMENSION( ims:ime, 1:urban_map_gd, jms:jme ), INTENT(INOUT) :: qg_crown_urb4d
    REAL, OPTIONAL, DIMENSION( ims:ime, 1:num_urban_ndm, jms:jme ), INTENT(INOUT) :: dg_crown_urb3d
   ! !ESK History outputs of the floor surface temperatures (impervious road and garden: street mean,
   ! open floor, floor beneath the crowns), filled from the prognostic floor tiles. LAD_TREE_URB3D:
   ! the trees' leaf area density on the input levels (an input).
   REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ), INTENT(INOUT) :: tsimp_urb2d,tsimp_open_urb2d,tsimp_crown_urb2d !ESK
   REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ), INTENT(INOUT) :: tsgarden_urb2d,tsgarden_open_urb2d,tsgarden_crown_urb2d !ESK
   REAL, OPTIONAL, DIMENSION( ims:ime, 1:num_urban_hi, jms:jme ), INTENT(INOUT) :: lad_tree_urb3d !ESK
   REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ), INTENT(INOUT) :: tree_water_urb2d !ESK water on the tree leaves (TREE_INTERCEPTION)
    REAL, OPTIONAL, INTENT(INOUT) :: tsroad_open_urb2d(ims:ime,jms:jme)
    REAL, OPTIONAL, INTENT(INOUT) :: tsroad_crown_urb2d(ims:ime,jms:jme)
    INTEGER, OPTIONAL, INTENT(IN) :: domain_id   ! grid number (file of the BEP-BEM view factors)
    LOGICAL, OPTIONAL, INTENT(IN) :: last_step   ! last step of the run (BEP-BEM restart state)
    ! Urban water bodies (BEP-BEM): resolved fraction of the street, views of the water columns, two diagnostics.
    REAL, OPTIONAL, INTENT(INOUT) :: wb_frc_urb2d(ims:ime,jms:jme)
    REAL, OPTIONAL, DIMENSION( ims:ime, 1:urban_map_gd, jms:jme ), INTENT(INOUT) :: twb_urb4d
    REAL, OPTIONAL, DIMENSION( ims:ime, 1:urban_map_gd, jms:jme ), INTENT(INOUT) :: tgwb_urb4d
    REAL, OPTIONAL, INTENT(INOUT) :: tswb_urb2d(ims:ime,jms:jme)
    REAL, OPTIONAL, INTENT(INOUT) :: wb_use_urb2d(ims:ime,jms:jme)
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: current_timestr   ! date of the start of the step (BEP-BEM restart state)
    INTEGER, OPTIONAL, INTENT(IN) :: tree_beam_opt  !ESK namelist switch tree_beam_opt (1 ray traced, 0 analytic shade + Beer)
     REAL, OPTIONAL, DIMENSION( ims:ime, 1:num_urban_ndm, jms:jme ), INTENT(INOUT) :: sfgv_urb3d !GARDEN
     REAL, OPTIONAL, DIMENSION( ims:ime, 1:num_urban_ndm, jms:jme ), INTENT(INOUT) :: lfgv_urb3d !GARDEN
     REAL, OPTIONAL, DIMENSION( ims:ime, 1:num_urban_ndm, jms:jme ), INTENT(INOUT) :: t_text_urb3d !textile
     REAL, OPTIONAL, DIMENSION( ims:ime, 1:num_urban_ndm, jms:jme ), INTENT(INOUT) :: sftt_urb3d !textile
     REAL, OPTIONAL, DIMENSION( ims:ime, 1:num_urban_ndm, jms:jme ), INTENT(INOUT) :: sftb_urb3d !textile
     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ), INTENT(INOUT) :: tmr_11,tmr_12,tmr_13,tmr_21,tmr_22,tmr_23
     REAL, OPTIONAL, DIMENSION( ims:ime, jms:jme ), INTENT(INOUT) :: comf_10,comf_50,comf_90
     REAL, OPTIONAL, DIMENSION( ims:ime,1:num_urban_ncomf, jms:jme ), INTENT(INOUT) :: hist_comf
     INTEGER, INTENT(IN) :: num_urban_ncomf
     INTEGER, INTENT(IN) :: history_interval
     REAL, OPTIONAL, DIMENSION( ims:ime,1:num_urban_ndm,jms:jme ), INTENT(INOUT) :: BW_URB2D,SW_URB2D
     REAL, OPTIONAL, DIMENSION( ims:ime, kms:kme, jms:jme ),            INTENT(INOUT) :: a_u_bep   !Implicit momemtum component X-direction
     REAL, OPTIONAL, DIMENSION( ims:ime, kms:kme, jms:jme ),            INTENT(INOUT) :: a_v_bep   !Implicit momemtum component Y-direction
     REAL, OPTIONAL, DIMENSION( ims:ime, kms:kme, jms:jme ),            INTENT(INOUT) :: a_t_bep   !Implicit component pot. temperature
     REAL, OPTIONAL, DIMENSION( ims:ime, kms:kme, jms:jme ),            INTENT(INOUT) :: a_q_bep   !Implicit momemtum component X-direction
     REAL, OPTIONAL, DIMENSION( ims:ime, kms:kme, jms:jme ),            INTENT(INOUT) :: a_e_bep   !Implicit component TKE
     REAL, OPTIONAL, DIMENSION( ims:ime, kms:kme, jms:jme ),            INTENT(INOUT) :: b_u_bep   !Explicit momentum component X-direction
     REAL, OPTIONAL, DIMENSION( ims:ime, kms:kme, jms:jme ),            INTENT(INOUT) :: b_v_bep   !Explicit momentum component Y-direction
     REAL, OPTIONAL, DIMENSION( ims:ime, kms:kme, jms:jme ),            INTENT(INOUT) :: b_t_bep   !Explicit component pot. temperature
     REAL, OPTIONAL, DIMENSION( ims:ime, kms:kme, jms:jme ),            INTENT(INOUT) :: b_q_bep   !Implicit momemtum component Y-direction
     REAL, OPTIONAL, DIMENSION( ims:ime, kms:kme, jms:jme ),            INTENT(INOUT) :: b_e_bep   !Explicit component TKE
     REAL, OPTIONAL, DIMENSION( ims:ime, kms:kme, jms:jme ),            INTENT(INOUT) :: vl_bep    !Fraction air volume in grid cell
     REAL, OPTIONAL, DIMENSION( ims:ime, kms:kme, jms:jme ),            INTENT(INOUT) :: dlg_bep   !Height above ground
     REAL, OPTIONAL, DIMENSION( ims:ime, kms:kme, jms:jme ),            INTENT(INOUT) :: sf_bep    !Fraction air at the face of grid cell
     REAL, OPTIONAL, DIMENSION( ims:ime, kms:kme, jms:jme ),            INTENT(INOUT) :: dl_u_bep  !Length scale

! Local variables for multi-layer UCM

     REAL,    DIMENSION( its:ite, jts:jte) :: HFX_RURAL,GRDFLX_RURAL          ! ,LH_RURAL,RN_RURAL
     REAL,    DIMENSION( its:ite, jts:jte) :: QFX_RURAL                       ! ,QSFC_RURAL,UMOM_RURAL,VMOM_RURAL
     REAL,    DIMENSION( its:ite, jts:jte) :: ALB_RURAL,EMISS_RURAL,TSK_RURAL ! ,UST_RURAL
     REAL,    DIMENSION( its:ite, jts:jte) :: HFX_URB,UMOM_URB,VMOM_URB
     REAL,    DIMENSION( its:ite, jts:jte) :: QFX_URB
     REAL,    DIMENSION( its:ite, jts:jte) :: EMISS_URB
     REAL,    DIMENSION( its:ite, jts:jte) :: RL_UP_URB
     REAL,    DIMENSION( its:ite, jts:jte) :: RS_ABS_URB
     REAL,    DIMENSION( its:ite, jts:jte) :: GRDFLX_URB

     REAL :: SIGMA_SB,RL_UP_RURAL,RL_UP_TOT,RS_ABS_TOT,UMOM,VMOM
     REAL :: UST_STR
     REAL :: r1,r2,r3
     REAL :: CMR_URB, CHR_URB, CMC_URB, CHC_URB, CMGR_URB, CHGR_URB
     REAL :: frc_urb,lb_urb
     REAL :: check

    character(len=80) :: message

    DO J=JTS,JTE
    DO I=ITS,ITE
      HFX_RURAL(I,J)                = HFX(I,J)
      QFX_RURAL(I,J)                = QFX(I,J)
      GRDFLX_RURAL(I,J)             = GRDFLX(I,J)
      EMISS_RURAL(I,J)              = EMISS(I,J)
      TSK_RURAL(I,J)                = TSK(I,J)
      ALB_RURAL(I,J)                = ALBEDO(I,J)
    END DO
    END DO

IF (SF_URBAN_PHYSICS == 1 ) THEN         ! Beginning of UCM CALL if block

!--------------------------------------
! URBAN CANOPY MODEL START
!--------------------------------------

JLOOP : DO J = jts, jte

ILOOP : DO I = its, ite

  IF(( IVGTYP(I,J) == NoahmpIO%ISURBAN_TABLE .or. IVGTYP(I,J) == NoahmpIO%LCZ_1_TABLE .or. &
      IVGTYP(I,J) == NoahmpIO%LCZ_2_TABLE   .or. IVGTYP(I,J) == NoahmpIO%LCZ_3_TABLE .or. &
      IVGTYP(I,J) == NoahmpIO%LCZ_4_TABLE   .or. IVGTYP(I,J) == NoahmpIO%LCZ_5_TABLE .or. &
      IVGTYP(I,J) == NoahmpIO%LCZ_6_TABLE   .or. IVGTYP(I,J) == NoahmpIO%LCZ_7_TABLE .or. &
      IVGTYP(I,J) == NoahmpIO%LCZ_8_TABLE   .or. IVGTYP(I,J) == NoahmpIO%LCZ_9_TABLE .or. &
      IVGTYP(I,J) == NoahmpIO%LCZ_10_TABLE  .or. IVGTYP(I,J) == NoahmpIO%LCZ_11_TABLE ) &
      .AND. UTYPE_URB2D(I,J) .GT. 0 ) THEN

    UTYPE_URB = UTYPE_URB2D(I,J) !urban type (low, high or industrial)

    TA_URB    = T3D(I,1,J)                                ! [K]            
    QA_URB    = QV3D(I,1,J)/(1.0+QV3D(I,1,J))             ! [kg/kg]       
    UA_URB    = SQRT(U_PHY(I,1,J)**2.+V_PHY(I,1,J)**2.)
    U1_URB    = U_PHY(I,1,J)
    V1_URB    = V_PHY(I,1,J)
    IF(UA_URB < 1.) UA_URB=1.                             ! [m/s]
    SSG_URB   = SWDOWN(I,J)                               ! [W/m/m]      
    SSGD_URB  = 0.8*SWDOWN(I,J)                           ! [W/m/m]     
    SSGQ_URB  = SSG_URB-SSGD_URB                          ! [W/m/m]
    LLG_URB   = GLW(I,J)                                  ! [W/m/m]
    RAIN_URB  = RAINBL(I,J) / DT * 3600.0                 ! [mm/hr]       
    RHOO_URB  = (P8W3D(I,KTS+1,J)+P8W3D(I,KTS,J))*0.5 / (287.04 * TA_URB * (1.0+ 0.61 * QA_URB)) ![kg/m/m/m] 
    ZA_URB    = 0.5*DZ8W(I,1,J)                           ! [m]         
    DELT_URB  = DT                                        ! [sec]
    XLAT_URB  = XLAT_URB2D(I,J)                           ! [deg]
    COSZ_URB  = COSZ_URB2D(I,J) 
    OMG_URB   = OMG_URB2D(I,J)
    ZNT_URB   = ZNT(I,J)

    LSOLAR_URB = .FALSE.

    TR_URB = TR_URB2D(I,J)
    TB_URB = TB_URB2D(I,J)
    TG_URB = TG_URB2D(I,J)
    TC_URB = TC_URB2D(I,J)
    QC_URB = QC_URB2D(I,J)
    UC_URB = UC_URB2D(I,J)

    TGR_URB     = TGR_URB2D(I,J)
    CMCR_URB    = CMCR_URB2D(I,J)
    FLXHUMR_URB = FLXHUMR_URB2D(I,J)
    FLXHUMB_URB = FLXHUMB_URB2D(I,J)
    FLXHUMG_URB = FLXHUMG_URB2D(I,J)
    TVG_URB     = TVG_URB2D(I,J)
    TT_URB      = TT_URB2D(I,J)
    XXXVG_URB   = XXXVG_URB2D(I,J)
    CMCG_URB    = CMCG_URB2D(I,J)
    FLXHUMVG_URB= FLXHUMVG_URB2D(I,J)
    FLXHUMT_URB = FLXHUMT_URB2D(I,J)
    DRELR_URB   = DRELR_URB2D(I,J)
    DRELB_URB   = DRELB_URB2D(I,J)
    DRELG_URB   = DRELG_URB2D(I,J)

    DO K = 1,num_roof_layers
      TRL_URB(K) = TRL_URB3D(I,K,J)
      SMR_URB(K) = SMR_URB3D(I,K,J)
      TGRL_URB(K)= TGRL_URB3D(I,K,J)
    END DO

    DO K = 1,num_wall_layers
      TBL_URB(K) = TBL_URB3D(I,K,J)
    END DO

    DO K = 1,num_road_layers
      TGL_URB(K) = TGL_URB3D(I,K,J)
      TVGL_URB(K)= TVGL_URB3D(I,K,J)
      SMG_URB(K) = SMG_URB3D(I,K,J)
    END DO

    XXXR_URB = XXXR_URB2D(I,J)
    XXXB_URB = XXXB_URB2D(I,J)
    XXXG_URB = XXXG_URB2D(I,J)
    XXXC_URB = XXXC_URB2D(I,J)

! Limits to avoid dividing by small number
    IF (CHS(I,J) < 1.0E-02) THEN
      CHS(I,J)  = 1.0E-02
    ENDIF
    IF (CHS2(I,J) < 1.0E-02) THEN
      CHS2(I,J)  = 1.0E-02
    ENDIF
    IF (CQS2(I,J) < 1.0E-02) THEN
      CQS2(I,J)  = 1.0E-02
    ENDIF

    CHS_URB  = CHS(I,J)
    CHS2(I,J)= CQS2(I,J)      
    CHS2_URB = CHS2(I,J)
    IF (PRESENT(CMR_SFCDIF)) THEN
      CMR_URB = CMR_SFCDIF(I,J)
      CHR_URB = CHR_SFCDIF(I,J)
      CMGR_URB = CMGR_SFCDIF(I,J)
      CHGR_URB = CHGR_SFCDIF(I,J)
      CMC_URB = CMC_SFCDIF(I,J)
      CHC_URB = CHC_SFCDIF(I,J)
    ENDIF

! NUDAPT for SLUCM

    MH_URB   = MH_URB2D(I,J)
    STDH_URB = STDH_URB2D(I,J)
    LP_URB   = LP_URB2D(I,J)
    HGT_URB  = HGT_URB2D(I,J)
    LF_URB   = 0.0
    DO K = 1,4
      LF_URB(K) = LF_URB2D(I,K,J)
    ENDDO
    FRC_URB  = FRC_URB2D(I,J)
    LB_URB   = LB_URB2D(I,J)
    CHECK    = 0
    IF (I.EQ.73.AND.J.EQ.125)THEN
      CHECK = 1
    END IF
! Distributed aerodynamics
    lf_urb_s = lf_urb2d_s(I, J)
    z0_urb = z0_urb2d(I, J)
    vegfrac = vegfra(I, J) / 100

! Call urban

    CALL cal_mon_day(julian,julyr,jmonth,jday)
    CALL urban(LSOLAR_URB,                                                             & ! I
          num_roof_layers, num_wall_layers, num_road_layers,                           & ! C
                DZR,        DZB,        DZG, & ! C
          UTYPE_URB,     TA_URB,     QA_URB,     UA_URB,   U1_URB,  V1_URB, SSG_URB,   & ! I
           SSGD_URB,   SSGQ_URB,    LLG_URB,   RAIN_URB, RHOO_URB,                     & ! I
             ZA_URB, DECLIN_URB,   COSZ_URB,    OMG_URB,                               & ! I
           XLAT_URB,   DELT_URB,    ZNT_URB,                                           & ! I
            CHS_URB,   CHS2_URB,                                                       & ! I
             TR_URB,     TB_URB,     TG_URB,     TC_URB,   QC_URB,   UC_URB,           & ! H
            TRL_URB,    TBL_URB,    TGL_URB,                                           & ! H
           XXXR_URB,   XXXB_URB,   XXXG_URB,   XXXC_URB,                               & ! H
             TS_URB,     QS_URB,     SH_URB,     LH_URB, LH_KINEMATIC_URB,             & ! O
             SW_URB,    ALB_URB,     LW_URB,      G_URB,   RN_URB, PSIM_URB, PSIH_URB, & ! O
         GZ1OZ0_URB,                                                                   & !O
            CMR_URB,    CHR_URB,    CMC_URB,    CHC_URB,                               &
            U10_URB,    V10_URB,    TH2_URB,     Q2_URB,                               & ! O
            UST_URB,     mh_urb,   stdh_urb,     lf_urb,   lp_urb,                     & ! 0
            hgt_urb,    frc_urb,     lb_urb,      check, CMCR_URB,TGR_URB,             & ! H
           TGRL_URB,    SMR_URB,   CMGR_URB,   CHGR_URB,   jmonth,                     & ! H
          DRELR_URB,  DRELB_URB,                                                       & ! H
          DRELG_URB,FLXHUMR_URB,FLXHUMB_URB,FLXHUMG_URB,                               &
          TVG_URB,TT_URB,XXXVG_URB,TVGL_URB,SMG_URB,CMCG_URB,FLXHUMVG_URB,FLXHUMT_URB, &
          lf_urb_s, z0_urb, vegfrac)

    TS_URB2D(I,J) = TS_URB

    ALBEDO(I,J)   = FRC_URB2D(I,J) * ALB_URB + (1-FRC_URB2D(I,J)) * ALBEDO(I,J)        ![-]      
    HFX(I,J)      = FRC_URB2D(I,J) * SH_URB  + (1-FRC_URB2D(I,J)) * HFX(I,J)           ![W/m/m] 
    QFX(I,J)      = FRC_URB2D(I,J) * LH_KINEMATIC_URB &
                       + (1-FRC_URB2D(I,J))* QFX(I,J)                                  ![kg/m/m/s] 
    LH(I,J)       = FRC_URB2D(I,J) * LH_URB  + (1-FRC_URB2D(I,J)) * LH(I,J)            ![W/m/m]   
    GRDFLX(I,J)   = FRC_URB2D(I,J) * (G_URB*(-1.0)) + (1-FRC_URB2D(I,J)) * GRDFLX(I,J) ![W/m/m] positive: downward direction
    TSK(I,J)      = FRC_URB2D(I,J) * TS_URB  + (1-FRC_URB2D(I,J)) * TSK(I,J)           ![K]    
!    Q1            = QSFC(I,J)/(1.0+QSFC(I,J))                                         
!    Q1            = FRC_URB2D(I,J) * QS_URB  + (1-FRC_URB2D(I,J)) * Q1                 ![-]

! Convert QSFC back to mixing ratio

!    QSFC(I,J)     = Q1/(1.0-Q1)
                   QSFC(I,J)= FRC_URB2D(I,J)*QS_URB+(1-FRC_URB2D(I,J))*QSFC(I,J)               !!   QSFC(I,J)=QSFC1D
    UST(I,J)      = FRC_URB2D(I,J) * UST_URB + (1-FRC_URB2D(I,J)) * UST(I,J)     ![m/s]

! Renew Urban State Variables

    TR_URB2D(I,J) = TR_URB
    TB_URB2D(I,J) = TB_URB
    TG_URB2D(I,J) = TG_URB
    TC_URB2D(I,J) = TC_URB
    QC_URB2D(I,J) = QC_URB
    UC_URB2D(I,J) = UC_URB

    TGR_URB2D(I,J)     = TGR_URB
    CMCR_URB2D(I,J)    = CMCR_URB
    FLXHUMR_URB2D(I,J) = FLXHUMR_URB
    FLXHUMB_URB2D(I,J) = FLXHUMB_URB
    FLXHUMG_URB2D(I,J) = FLXHUMG_URB
    TVG_URB2D(I,J)     = TVG_URB
    TT_URB2D(I,J)      = TT_URB
    XXXVG_URB2D(I,J)   = XXXVG_URB
    CMCG_URB2D(I,J)    = CMCG_URB
    FLXHUMVG_URB2D(I,J)= FLXHUMVG_URB
    FLXHUMT_URB2D(I,J) = FLXHUMT_URB
    DRELR_URB2D(I,J)   = DRELR_URB
    DRELB_URB2D(I,J)   = DRELB_URB
    DRELG_URB2D(I,J)   = DRELG_URB

    DO K = 1,num_roof_layers
      TRL_URB3D(I,K,J) = TRL_URB(K)
      SMR_URB3D(I,K,J) = SMR_URB(K)
      TGRL_URB3D(I,K,J)= TGRL_URB(K)
    END DO
    DO K = 1,num_wall_layers
      TBL_URB3D(I,K,J) = TBL_URB(K)
    END DO
    DO K = 1,num_road_layers
      TGL_URB3D(I,K,J) = TGL_URB(K)
      TVGL_URB3D(I,K,J)= TVGL_URB(K)
      SMG_URB3D(I,K,J) = SMG_URB(K)
    END DO

    XXXR_URB2D(I,J)    = XXXR_URB
    XXXB_URB2D(I,J)    = XXXB_URB
    XXXG_URB2D(I,J)    = XXXG_URB
    XXXC_URB2D(I,J)    = XXXC_URB

    SH_URB2D(I,J)      = SH_URB
    LH_URB2D(I,J)      = LH_URB
    G_URB2D(I,J)       = G_URB         
    RN_URB2D(I,J)      = RN_URB
    PSIM_URB2D(I,J)    = PSIM_URB
    PSIH_URB2D(I,J)    = PSIH_URB
    GZ1OZ0_URB2D(I,J)  = GZ1OZ0_URB
    U10_URB2D(I,J)     = U10_URB
    V10_URB2D(I,J)     = V10_URB
    TH2_URB2D(I,J)     = TH2_URB
    Q2_URB2D(I,J)      = Q2_URB
    UST_URB2D(I,J)     = UST_URB
    AKMS_URB2D(I,J)    = KARMAN * UST_URB2D(I,J)/(GZ1OZ0_URB2D(I,J)-PSIM_URB2D(I,J))
    IF (PRESENT(CMR_SFCDIF)) THEN
      CMR_SFCDIF(I,J)  = CMR_URB
      CHR_SFCDIF(I,J)  = CHR_URB
      CMGR_SFCDIF(I,J) = CMGR_URB
      CHGR_SFCDIF(I,J) = CHGR_URB
      CMC_SFCDIF(I,J)  = CMC_URB
      CHC_SFCDIF(I,J)  = CHC_URB
    ENDIF

  ENDIF                                 ! urban land used type block

ENDDO ILOOP                             ! of I loop
ENDDO JLOOP                             ! of J loop

ENDIF                                   ! sf_urban_physics = 1 block

!--------------------------------------
! URBAN CANOPY MODEL END
!--------------------------------------

!--------------------------------------
! URBAN BEP and BEM MODEL BEGIN
!--------------------------------------

IF (SF_URBAN_PHYSICS == 2) THEN

tab_ok = ALLOCATED(NoahmpIO%SMCWLT_TABLE) .AND. ALLOCATED(NoahmpIO%SMCREF_TABLE)
ntab_wlt = 0
ntab_ref = 0
IF (tab_ok) THEN
  ntab_wlt = SIZE(NoahmpIO%SMCWLT_TABLE)
  ntab_ref = SIZE(NoahmpIO%SMCREF_TABLE)
ENDIF
nroot_l = MIN(NSOIL,TREE_ROOT_LAYERS)

DO J=JTS,JTE
DO I=ITS,ITE

  EMISS_URB(I,J)       = 0.
  RL_UP_URB(I,J)       = 0.
  RS_ABS_URB(I,J)      = 0.
  GRDFLX_URB(I,J)      = 0.
  B_Q_BEP(I,KTS:KTE,J) = 0.
  BETA_URB2D(I,J)      = 1.e-7
  BTQ_URB2D(I,J)       = 0.
  TREE_SMCWLT_URB2D(I,J) = 1.
  TREE_SMCREF_URB2D(I,J) = 1.
  TREE_AVAIL_URB2D(I,J)  = -1. !ESK no limit unless the soil class is known

  ISLTYP_URB = NoahmpIO%ISLTYP(I,J)
  IF (tab_ok .AND. &
      ISLTYP_URB >= 1 .AND. ISLTYP_URB <= ntab_wlt .AND.         &
      ISLTYP_URB <= ntab_ref) THEN
    SMCWLT_URB = NoahmpIO%SMCWLT_TABLE(ISLTYP_URB)
    SMCREF_URB = NoahmpIO%SMCREF_TABLE(ISLTYP_URB)
    TREE_SMCWLT_URB2D(I,J) = SMCWLT_URB
    TREE_SMCREF_URB2D(I,J) = SMCREF_URB
    SH2O_COL(1:NSOIL) = SH2O(I,1:NSOIL,J)
    CALL compute_root_zone_stress(NSOIL,DZS,SH2O_COL, &
         SMCWLT_URB,SMCREF_URB,1,nroot_l,BETA_URB2D(I,J))
    !ESK the water the tree roots can take: the liquid water above the wilting point
    ! in the root layers [m], the most DISTRIBUTE_ROOT_WATER_UPTAKE can withdraw
    ! (TREE_WATER_STRESS 0 limits the trees' transpiration to it)
    TREE_AVAIL_URB2D(I,J) = 0.
    DO NS = 1, MIN(NSOIL,TREE_ROOT_LAYERS)
      TREE_AVAIL_URB2D(I,J) = TREE_AVAIL_URB2D(I,J) + MAX(0.,SH2O(I,NS,J)-SMCWLT_URB)*MAX(DZS(NS),0.)
    END DO
  ENDIF

END DO
END DO

  ! The garden is made of the land model's own classes when URBPARM names them:
  ! one soil and one plant for the garden in the canyon and the land around it.
  IF (.NOT. garden_land_from_table) THEN
    GARDEN_SOIL = -1.
    GARDEN_PLANT = -1.
    GARDEN_LAI = -1.
    IF (GARDEN_SOILTYP > 0) THEN
      IF (GARDEN_SOILTYP > SIZE(NoahmpIO%SMCMAX_TABLE)) &
        CALL wrf_error_fatal('GARDEN_SOILTYP is not a soil class of the Noah-MP table')
      GARDEN_SOIL = (/ NoahmpIO%SMCWLT_TABLE(GARDEN_SOILTYP), NoahmpIO%SMCMAX_TABLE(GARDEN_SOILTYP), &
                       NoahmpIO%SMCREF_TABLE(GARDEN_SOILTYP), NoahmpIO%BEXP_TABLE(GARDEN_SOILTYP),   &
                       NoahmpIO%PSISAT_TABLE(GARDEN_SOILTYP), NoahmpIO%DKSAT_TABLE(GARDEN_SOILTYP),  &
                       NoahmpIO%QUARTZ_TABLE(GARDEN_SOILTYP) /)
    ENDIF
    IF (GARDEN_VEGTYP > 0) THEN
      IF (GARDEN_VEGTYP > NoahmpIO%NVEG_TABLE) &
        CALL wrf_error_fatal('GARDEN_VEGTYP is not a vegetation class of the Noah-MP table')
      GARDEN_PLANT = (/ NoahmpIO%RS_TABLE(GARDEN_VEGTYP), NoahmpIO%RGL_TABLE(GARDEN_VEGTYP),     &
                        NoahmpIO%HS_TABLE(GARDEN_VEGTYP), NoahmpIO%TOPT_TABLE(GARDEN_VEGTYP),    &
                        NoahmpIO%Z0MVT_TABLE(GARDEN_VEGTYP) /)
      GARDEN_LAI = NoahmpIO%LAIM_TABLE(GARDEN_VEGTYP,1:12)
    ENDIF
    CALL set_garden_land_parameters(GARDEN_SOIL, GARDEN_PLANT, GARDEN_LAI)
    garden_land_from_table = .TRUE.
  ENDIF
  ! BEP-BEM keeps its work arrays and states in module variables (wk_pool, the cell pools,
  ! bep_states), one copy for all the tiles: the threaded tiles of the surface driver call it one at a time
!$omp critical (bep_bem)
  CALL BEP_BEM( TSK, nsoil, dzs, tslb, smois, beta_urb2d, btq_urb2d,        &
              BW_URB2D, SW_URB2D, frc_urb2d, hi_urb2d,                     &
	              FAD_URB3D, PV_FRC_URB2D, GR_FRC_URB2D,                      &
		              GARDEN_FRC_URB2D, TREE_FRC_URB2D, LAI_TREE_URB2D,      &
		              LEV_TREE_URB2D, ALBR_URB2D,                                 &
	              ALBG_URB2D, ALBB_URB2D, EPSR_URB2D, EPSG_URB2D, EPSB_URB2D, &
	              TEXTILE_FRC_URB2D, TEXTILE_LEVEL_URB2D,                     &
              AKSR_URB2D, AKSB_URB2D, AKSG_URB2D,                         &
              CAPR_URB2D, CAPB_URB2D, CAPG_URB2D,                         &
              AKSR_URB3D, AKSB_URB3D, CAPR_URB3D, CAPB_URB3D,             &
              ROOF_DZ_URB3D, WALL_DZ_URB3D, THICKR_URB2D, THICKB_URB2D,   &
              AC_FRC_URB2D,                                               &
              utype_urb2d, itimestep, dz8w, dt, u_phy, v_phy,             &
              th_phy, rho, p_phy, swdown, glw,                            &
              gmt, julday, xlong, xlat,                                   &
              declin_urb, cosz_urb2d, omg_urb2d,                          &
            num_urban_ndm,num_urban_nwr,urban_map_zrd,urban_map_zwd,urban_map_gd, &
             urban_map_zd, urban_map_zdf,  urban_map_bd, urban_map_wd,     &
            urban_map_gbd, urban_map_fbd,  urban_map_zgrd,num_urban_hi,    &
                tgb_urb4d,       &
              sf_ac_urb3d,  lf_ac_urb3d,       &
              cm_ac_urb3d, sfvent_urb3d, lfvent_urb3d,                     &
               sfr_urb3d,    sfg_urb3d,       &
              ep_pv_urb3d,   t_pv_urb3d,                                   & !RMS
                qgr_urb3d,   tgr_urb3d,        & !RMS
              drain_urb4d,draingr_urb3d,   sfrv_urb3d,  lfrv_urb3d,        & !RMS
                dgr_urb3d,     dg_urb3d,    lfr_urb3d,   lfg_urb3d,        & !RMS
                tgv_urb4d,   sfgv_urb3d,  lfgv_urb3d,     qg_urb4d,        & !GARDEN
             t_text_urb3d,   sftt_urb3d,  sftb_urb3d,                      & !textile
                  tmr_11,       tmr_12,       tmr_13,       tmr_21,        &
                  tmr_22,       tmr_23,                                      &
                 comf_10,      comf_50,      comf_90,    hist_comf,        &
             num_urban_ncomf,                                                   &
                   rainbl,       swddir,       swddif,                     &
                  a_u_bep,      a_v_bep,      a_t_bep,                     &
                  a_e_bep,      b_u_bep,      b_v_bep,                     &
                  b_t_bep,      b_e_bep,      b_q_bep,      dlg_bep,       &
                 dl_u_bep,       sf_bep,       vl_bep,                     &
                rl_up_urb,   rs_abs_urb,    emiss_urb,   grdflx_urb, qv3d, &
             XTIME,history_interval,                                        &
             ids,ide, jds,jde, kds,kde,                                    &
             ims,ime, jms,jme, kms,kme,                                    &
             its,ite, jts,jte, kts,kte, urban_morphology_type, km_opt=km_opt, &
             use_wudapt_lcz=use_wudapt_lcz,veg_runoff_urb2d=veg_runoff_urb2d,draingd_urb3d=draingd_urb3d,acwater_urb3d=acwater_urb3d, &
                imp_runoff_urb2d=imp_runoff_urb2d,tsroad_urb2d=tsroad_urb2d,     &
                tsroof_urb2d=tsroof_urb2d,                                       &
                t2g_urb2d=t2g_urb2d,                          &
                t2r_urb2d=t2r_urb2d,                          &
                tcan_urb2d=tcan_urb2d,                        &
                ucan_urb2d=ucan_urb2d,                        &
                qcan_urb2d=qcan_urb2d,                        &
                comf_shaded_urb2d=comf_shaded_urb2d,                             &
                comf_exposed_urb2d=comf_exposed_urb2d,                           &
                tgb_crown_urb4d=tgb_crown_urb4d,tgv_crown_urb4d=tgv_crown_urb4d,  &
                qg_crown_urb4d=qg_crown_urb4d,dg_crown_urb3d=dg_crown_urb3d,      &
                tsimp_urb2d=tsimp_urb2d,tsimp_open_urb2d=tsimp_open_urb2d,         & !ESK
                tsimp_crown_urb2d=tsimp_crown_urb2d,tsgarden_urb2d=tsgarden_urb2d, & !ESK
                tsgarden_open_urb2d=tsgarden_open_urb2d,                           & !ESK
                tsgarden_crown_urb2d=tsgarden_crown_urb2d,lad_tree_urb3d=lad_tree_urb3d, & !ESK
                tree_water_urb2d=tree_water_urb2d,                                       & !ESK
                tsroad_open_urb2d=tsroad_open_urb2d,tsroad_crown_urb2d=tsroad_crown_urb2d, &
                wb_frc_urb2d=wb_frc_urb2d,twb_urb4d=twb_urb4d,tgwb_urb4d=tgwb_urb4d, &
                tswb_urb2d=tswb_urb2d,wb_use_urb2d=wb_use_urb2d, &
                domain_id=domain_id,current_timestr=current_timestr,last_step=last_step, &
                tree_beam_opt=tree_beam_opt,                             &
                tree_avail_urb2d=TREE_AVAIL_URB2D )                           !ESK namelist switch tree_beam_opt (1 ray traced, 0 analytic shade + Beer)
!$omp end critical (bep_bem)

ENDIF ! SF_URBAN_PHYSICS == 2

IF((SF_URBAN_PHYSICS == 2).OR.(SF_URBAN_PHYSICS == 3))THEN 

  sigma_sb=5.67e-08
  ! friction velocity of the rural stress of the lowest layer (below): the surface layer's UST, or USTM for km_opt 5
  do j = jts, jte
  do i = its, ite
    UMOM_URB(I,J)     = 0.
    VMOM_URB(I,J)     = 0.
    HFX_URB(I,J)      = 0.
    QFX_URB(I,J)      = 0.

    do k=kts,kte
      a_u_bep(i,k,j) = a_u_bep(i,k,j)*frc_urb2d(i,j)
      a_v_bep(i,k,j) = a_v_bep(i,k,j)*frc_urb2d(i,j)
      a_t_bep(i,k,j) = a_t_bep(i,k,j)*frc_urb2d(i,j)
      a_q_bep(i,k,j) = 0.
      a_e_bep(i,k,j) = 0.
      b_u_bep(i,k,j) = b_u_bep(i,k,j)*frc_urb2d(i,j)
      b_v_bep(i,k,j) = b_v_bep(i,k,j)*frc_urb2d(i,j)
      b_t_bep(i,k,j) = b_t_bep(i,k,j)*frc_urb2d(i,j)
      b_q_bep(i,k,j) = b_q_bep(i,k,j)*frc_urb2d(i,j)
      b_e_bep(i,k,j) = b_e_bep(i,k,j)*frc_urb2d(i,j)
      HFX_URB(I,J)   = HFX_URB(I,J) + B_T_BEP(I,K,J)*RHO(I,K,J)*CP*DZ8W(I,K,J)*VL_BEP(I,K,J)
      QFX_URB(I,J)   = QFX_URB(I,J) + B_Q_BEP(I,K,J)*RHO(I,K,J)*DZ8W(I,K,J)*VL_BEP(I,K,J)
      UMOM_URB(I,J)  = UMOM_URB(I,J)+ (A_U_BEP(I,K,J)*U_PHY(I,K,J)+B_U_BEP(I,K,J))*DZ8W(I,K,J)*VL_BEP(I,K,J)
      VMOM_URB(I,J)  = VMOM_URB(I,J)+ (A_V_BEP(I,K,J)*V_PHY(I,K,J)+B_V_BEP(I,K,J))*DZ8W(I,K,J)*VL_BEP(I,K,J)
      ! Convert urban-volume tendencies before replacing VL by the mixed volume.
      a_u_bep(i,k,j)=a_u_bep(i,k,j)*vl_bep(i,k,j)/ &
           max(1.-frc_urb2d(i,j)+frc_urb2d(i,j)*vl_bep(i,k,j),1.e-12)
      a_v_bep(i,k,j)=a_v_bep(i,k,j)*vl_bep(i,k,j)/ &
           max(1.-frc_urb2d(i,j)+frc_urb2d(i,j)*vl_bep(i,k,j),1.e-12)
      a_t_bep(i,k,j)=a_t_bep(i,k,j)*vl_bep(i,k,j)/ &
           max(1.-frc_urb2d(i,j)+frc_urb2d(i,j)*vl_bep(i,k,j),1.e-12)
      b_u_bep(i,k,j)=b_u_bep(i,k,j)*vl_bep(i,k,j)/ &
           max(1.-frc_urb2d(i,j)+frc_urb2d(i,j)*vl_bep(i,k,j),1.e-12)
      b_v_bep(i,k,j)=b_v_bep(i,k,j)*vl_bep(i,k,j)/ &
           max(1.-frc_urb2d(i,j)+frc_urb2d(i,j)*vl_bep(i,k,j),1.e-12)
      b_t_bep(i,k,j)=b_t_bep(i,k,j)*vl_bep(i,k,j)/ &
           max(1.-frc_urb2d(i,j)+frc_urb2d(i,j)*vl_bep(i,k,j),1.e-12)
      b_q_bep(i,k,j)=b_q_bep(i,k,j)*vl_bep(i,k,j)/ &
           max(1.-frc_urb2d(i,j)+frc_urb2d(i,j)*vl_bep(i,k,j),1.e-12)
      b_e_bep(i,k,j)=b_e_bep(i,k,j)*vl_bep(i,k,j)/ &
           max(1.-frc_urb2d(i,j)+frc_urb2d(i,j)*vl_bep(i,k,j),1.e-12)
      vl_bep(i,k,j)  = (1.-frc_urb2d(i,j)) + vl_bep(i,k,j)*frc_urb2d(i,j)
      sf_bep(i,k,j)  = (1.-frc_urb2d(i,j)) + sf_bep(i,k,j)*frc_urb2d(i,j)
    end do

    ! Friction velocity of the rural stress of the lowest layer: the surface layer's UST (UST_RURAL in a
    ! cell with buildings) for BouLac and the other PBL schemes. km_opt 5 keeps its own interface to the
    ! surface layer, USTM, the friction velocity of the mean wind without the convective velocity scale, as
    ! without the urban scheme: UST**2 contains the gust of the large eddies and does not vanish with the
    ! mean wind.
    ust_str = ust(i,j)
    IF ( PRESENT(ustm) .AND. PRESENT(km_opt) ) THEN
       IF ( km_opt .EQ. 5 ) ust_str = ustm(i,j)
    ENDIF

    a_u_bep(i,1,j)   = (1.-frc_urb2d(i,j))*(-ust_str*ust_str)/vl_bep(i,1,j)/dz8w(i,1,j)/   &
                          max((u_phy(i,1,j)**2+v_phy(i,1,j)**2.)**.5,1.e-6)+a_u_bep(i,1,j)

    a_v_bep(i,1,j)   = (1.-frc_urb2d(i,j))*(-ust_str*ust_str)/vl_bep(i,1,j)/dz8w(i,1,j)/   &
                          max((u_phy(i,1,j)**2+v_phy(i,1,j)**2.)**.5,1.e-6)+a_v_bep(i,1,j)

    b_t_bep(i,1,j)   = (1.-frc_urb2d(i,j))*hfx_rural(i,j)/vl_bep(i,1,j)/dz8w(i,1,j)/rho(i,1,j)/CP+ &
                           b_t_bep(i,1,j)

    b_q_bep(i,1,j)   = (1.-frc_urb2d(i,j))*qfx_rural(i,j)/vl_bep(i,1,j)/dz8w(i,1,j)/rho(i,1,j)+b_q_bep(i,1,j)

    ! Both contributions are stresses on the air (opposite to the wind).
    umom             = -(1.-frc_urb2d(i,j))*ust_str*ust_str*u_phy(i,1,j)/               &
                         max((u_phy(i,1,j)**2+v_phy(i,1,j)**2.)**.5,1.e-6)+umom_urb(i,j)

    vmom             = -(1.-frc_urb2d(i,j))*ust_str*ust_str*v_phy(i,1,j)/               &
                         max((u_phy(i,1,j)**2+v_phy(i,1,j)**2.)**.5,1.e-6)+vmom_urb(i,j)
    sf_bep(i,1,j)    = 1.

! using the emissivity and the total longwave upward radiation estimate the averaged skin temperature

  IF (FRC_URB2D(I,J).GT.0.) THEN
    rl_up_rural   = -emiss_rural(i,j)*sigma_sb*(tsk_rural(i,j)**4.)-(1.-emiss_rural(i,j))*glw(i,j)
    rl_up_tot     = (1.-frc_urb2d(i,j))*rl_up_rural     + frc_urb2d(i,j)*rl_up_urb(i,j)
    emiss(i,j)    = (1.-frc_urb2d(i,j))*emiss_rural(i,j)+ frc_urb2d(i,j)*emiss_urb(i,j)
    ts_urb2d(i,j) = (max(0.,(-rl_up_urb(i,j)-(1.-emiss_urb(i,j))*glw(i,j))/emiss_urb(i,j)/sigma_sb))**0.25
    tsk(i,j)      = (max(0., (-1.*rl_up_tot-(1.-emiss(i,j))*glw(i,j) )/emiss(i,j)/sigma_sb))**.25
    rs_abs_tot    = (1.-frc_urb2d(i,j))*swdown(i,j)*(1.-albedo(i,j))+frc_urb2d(i,j)*rs_abs_urb(i,j)

    ! The cell albedo is what the radiation scheme uses next, and it recovers
    ! SWDOWN as GSW/(1-ALBEDO). At sunrise SWDOWN can be 1e-9 W/m2, where the
    ! urban absorption rounds to zero: the ratio then gives an albedo of 1 in
    ! a fully urban cell and the next SWDOWN is 0/0. Below 1 W/m2 the rural
    ! albedo stands, and the ratio is kept within physical bounds.
    if(swdown(i,j) > 1.)then
      albedo(i,j) = min(0.95,max(0.,1.-rs_abs_tot/swdown(i,j)))
    else
      albedo(i,j) = alb_rural(i,j)
    endif

! rename *_urb to sh_urb2d,lh_urb2d,g_urb2d,rn_urb2d

    grdflx(i,j)   = (1.-frc_urb2d(i,j))*grdflx_rural(i,j)+ frc_urb2d(i,j)*grdflx_urb(i,j)*(-1.0) ! positive: downward direction
    qfx(i,j)      = (1.-frc_urb2d(i,j))*qfx_rural(i,j)   + qfx_urb(i,j)
    ! rural part with the host latent heat of vaporisation, urban part with the latent heat of BEP-BEM
    ! (the constant of the vapour sources), so that the reported urban LH is the energy removed from the urban surfaces
    lh(i,j)       = (1.-frc_urb2d(i,j))*qfx_rural(i,j)*xlv + qfx_urb(i,j)*latent_bep
    hfx(i,j)      = hfx_urb(i,j)                         + (1-frc_urb2d(i,j))*hfx_rural(i,j)      ![W/m/m]
    sh_urb2d(i,j) = hfx_urb(i,j)/frc_urb2d(i,j)
    lh_urb2d(i,j) = qfx_urb(i,j)*latent_bep/frc_urb2d(i,j)
    g_urb2d(i,j)  = grdflx_urb(i,j)
    rn_urb2d(i,j) = rs_abs_urb(i,j)+glw(i,j)+rl_up_urb(i,j)
    ust(i,j)      = (umom**2.+vmom**2.)**.25

    if (BTQ_URB2D(I,J).gt.0.) then
      TREE_DEMAND_DEPTH=BTQ_URB2D(I,J)*DT*FRC_URB2D(I,J)/RHOWATER
      SH2O_COL(1:NSOIL) = SH2O(I,1:NSOIL,J)
      CALL distribute_root_water_uptake(NSOIL,DZS,SH2O_COL, &
           TREE_SMCWLT_URB2D(I,J),TREE_SMCREF_URB2D(I,J),1,          &
           nroot_l,TREE_DEMAND_DEPTH,            &
           TREE_UPTAKE_DEPTH)
      do NS=1,nroot_l
        TREE_SHARE=TREE_UPTAKE_DEPTH(NS)/MAX(DZS(NS),1.E-12)
        SMOIS(I,NS,J)=MAX(0.,SMOIS(I,NS,J)-TREE_SHARE)
        SH2O(I,NS,J)=MIN(SMOIS(I,NS,J),MAX(0.,SH2O(I,NS,J)-TREE_SHARE))
      enddo
    endif

  ELSE

    sh_urb2d(i,j)    = 0.
    lh_urb2d(i,j)    = 0.
    g_urb2d(i,j)     = 0.
    rn_urb2d(i,j)    = 0.

  ENDIF

  enddo ! jloop
  enddo ! iloop


ENDIF ! SF_URBAN_PHYSICS == 2 or 3

!--------------------------------------
! URBAN BEP and BEM MODEL END
!--------------------------------------

  end subroutine noahmp_urban

end module NoahmpUrbanDriverMainMod
