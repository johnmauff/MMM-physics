!=================================================================================================================
 module bl_mynn
 use ccpp_kind_types,only: kind_phys

 use bl_mynn_common,only: &
        cp      , cpv       , cliq      , cice , ep_1 , ep_2  , ep_3  , grav   , karman , p1000mb , &
        r_d     , r_v       , svp1      , svp2 , svp3 , svpt0 , xlf   , xls    , xlv    , p608    , &
        t0c     , tref      , tkmin     , tv0  , gtr  , xlvcp , xlscp , rvovrd , rcp    , cphh_st , &
        cphm_st , cphh_unst , cphm_unst , b1   , b2   , zero
 use bl_mynn_subroutines
 use bl_mynn_workspace


 implicit none
 private
 public:: bl_mynn_init,     &
          bl_mynn_finalize, &
          bl_mynn_run


 contains


!=================================================================================================================
 subroutine bl_mynn_init(con_cp,con_cpv,con_cice,con_cliq,con_ep1,con_ep2,con_grav,con_karman,con_p0, &
                         con_rd,con_rv,con_svp1,con_svp2,con_svp3,con_svpt0,con_xlf,con_xls,con_xlv,  &
                         errmsg,errflg)
!=================================================================================================================

!-- input arguments:
 real(kind=kind_phys),intent(in):: &
    con_cp,     &
    con_cpv,    &
    con_cice,   &
    con_cliq

 real(kind=kind_phys),intent(in):: &
    con_ep1,    &
    con_ep2

 real(kind=kind_phys),intent(in):: &
    con_grav

 real(kind=kind_phys),intent(in):: &
    con_karman

 real(kind=kind_phys),intent(in):: &
    con_p0

 real(kind=kind_phys),intent(in):: &
    con_rd,     &
    con_rv

 real(kind=kind_phys),intent(in):: &
    con_svp1,   &
    con_svp2,   &
    con_svp3,   &
    con_svpt0

 real(kind=kind_phys),intent(in):: &
    con_xlf,    &
    con_xls,    &
    con_xlv

 character(len=*),intent(out):: errmsg
 integer,intent(out):: errflg

!-----------------------------------------------------------------------------------------------------------------

!--- initialization of physics constants needed in the MYNN PBL scheme and already available from MPAS:
 cp      = con_cp
 cpv     = con_cpv
 cliq    = con_cliq
 cice    = con_cice
 ep_1    = con_ep1
 ep_2    = con_ep2
 grav    = con_grav
 karman  = con_karman
 p1000mb = con_p0
 r_d     = con_rd
 r_v     = con_rv
 rvovrd  = r_v/r_d
 svp1    = con_svp1
 svp2    = con_svp2
 svp3    = con_svp3
 svpt0   = con_svpt0
 xlf     = con_xlf
 xls     = con_xls
 xlv     = con_xlv

!--- initialization of derived physics constants needed in the MYNN PBL scheme:
 ep_3    = 1.-ep_2
 gtr     = grav/tref
 p608    = ep_1
 rcp     = r_d/cp
 t0c     = svpt0
 tv0     = p608*tref
 xlscp   = (xlv+xlf)/cp
 xlvcp   = xlv/cp

 !$acc update device(cp,cpv,cice,cliq,ep_1,ep_2,grav,karman,p1000mb,rcp,r_d,r_v,rvovrd, &
 !$acc               svp1,svp2,svp3,svpt0,xlf,xlv,xls,ep_3,gtr,p608,t0c,tv0,xlscp,xlvcp)

!ev      = xlv
!rk      = cp/r_d
!svp11   = svp1*1.e3
!tv1     = (1.+p608)*tref
!vk      = karman

 errmsg = " "
 errflg = 0

 end subroutine bl_mynn_init

!=================================================================================================================
 subroutine bl_mynn_finalize(errmsg,errflg)
!=================================================================================================================

 character(len=*),intent(out):: errmsg
 integer,intent(out):: errflg

!-----------------------------------------------------------------------------------------------------------------
!note: this subroutine currently does nothing.

 errmsg = ' '
 errflg = 0

 end subroutine bl_mynn_finalize

!=================================================================================================================
 subroutine bl_mynn_run &
            (initflag          , restart            , cycling            , &
             delt              , dz                 , dx                 , &
             znt               , u                  , v                  , &
             w                 , th                 , sqv                , &
             sqc               , sqi                , sqs                , &
             qnc               , qni                , qnwfa              , &
             qnifa             , qnbca              , qozone             , &
             p                 , exner              , rho                , &
             tt                , xland              , ts                 , &
             qsfc              , ps                 , ust                , &
             ch                , hfx                , qfx                , &
             rmol              , wspd               , uoce               , &
             voce              , qke                , qke_adv            , &
             tsq               , qsq                , cov                , &
             rublten           , rvblten            , rthblten           , &
             rqvblten          , rqcblten           , rqiblten           , &
             rqsblten          , rqncblten          , rqniblten          , &
             rqnwfablten       , rqnifablten        , rqnbcablten        , &
             rqozblten         , exch_h             , exch_m             , &
             pblh              , kpbl               , el_pbl             , &
             dqke              , qwt                , qshear             , &
             qbuoy             , qdiss              , sh                 , &
             sm                , qc_bl              , qi_bl              , &
             cldfra_bl         , icloud_bl          , bl_mynn_tkeadvect  , &
             bl_mynn_tkebudget , bl_mynn_cloudpdf   , bl_mynn_mixlength  , &
             bl_mynn_closure   , bl_mynn_stfunc     , bl_mynn_topdown    , &
             bl_mynn_edmf      , bl_mynn_edmf_dd    , bl_mynn_edmf_mom   , &
             bl_mynn_edmf_tke  , bl_mynn_mixscalars , bl_mynn_output     , &
             bl_mynn_cloudmix  , bl_mynn_mixqt      , bl_mynn_scaleaware , &
             bl_mynn_dheatopt  , edmf_a             , edmf_w             , &
             edmf_qt           , edmf_thl           , edmf_ent           , &
             edmf_qc           , sub_thl            , sub_sqv            , &
             det_thl           , det_sqv            , edmf_a_dd          , &
             edmf_w_dd         , edmf_qt_dd         , edmf_thl_dd        , &
             edmf_ent_dd       , edmf_qc_dd         , maxwidth           , &
             maxmf             , ztop_plume         , ktop_plume         , &
             spp_pbl           , pattern_spp_pbl    , rthraten           , &
             flag_qc           , flag_qi            , flag_qs            , &
             flag_qnc          , flag_qni           , flag_qnwfa         , &
             flag_qnifa        , flag_qnbca         , flag_qoz           , &
#if(WRF_CHEM == 1)
             mix_chem          , nchem              , kdvel              , &
             ndvel             , chem               , emis_ant_no        , &
             frp               , vdep               ,                      &
#endif
             its, ite , kts , kte , kme , errmsg , errflg                  &
            )    

!=================================================================================================================

!input arguments:
 integer:: jcol   ! this column's slice of the workspace (bl_mynn_workspace)
 logical:: has_dqke,has_budget,has_dd   ! optional arguments present (taken on the host)
 logical,intent(in):: &
    flag_qc,flag_qi,flag_qs,flag_qoz,flag_qnc,flag_qni,flag_qnifa,flag_qnwfa,flag_qnbca

 logical,intent(in):: bl_mynn_edmf,bl_mynn_edmf_dd,bl_mynn_edmf_mom,bl_mynn_edmf_tke
 logical,intent(in):: bl_mynn_mixscalars,bl_mynn_cloudmix,bl_mynn_mixqt
 logical,intent(in):: bl_mynn_tkeadvect,bl_mynn_tkebudget
 logical,intent(in):: bl_mynn_output,bl_mynn_dheatopt,bl_mynn_scaleaware,bl_mynn_topdown

 logical,intent(in):: &
    restart,cycling

 integer,intent(in):: its,ite,kts,kte,kme

 integer,intent(in):: &
    initflag,icloud_bl,spp_pbl

 integer,intent(in):: &
    bl_mynn_cloudpdf,bl_mynn_mixlength,bl_mynn_stfunc
 
 real(kind=kind_phys),intent(in):: &
    bl_mynn_closure

 real(kind=kind_phys),intent(in):: &
    delt

 real(kind=kind_phys),intent(in),dimension(its:):: &
    dx,          &!
    xland,       &!
    ps,          &!
    ts,          &!
    qsfc,        &!
    ust,         &!
    ch,          &!
    hfx,         &!
    qfx,         &!
    rmol,        &!
    wspd,        &!
    uoce,        &!
    voce,        &!
    znt           !

 real(kind=kind_phys),intent(in),dimension(its:,:):: &
    dz,          &!
    u,           &!
    v,           &!
    th,          &!
    tt,          &!
    p,           &!
    exner,       &!
    rho,         &!
    rthraten      !

 real(kind=kind_phys),intent(in),dimension(its:,:):: &
    sqv,         &!
    sqc,         &!
    sqi,         &!
    sqs,         &!
    qnc,         &!
    qni,         &!
    qnifa,       &!
    qnwfa,       &!
    qnbca,       &!
    qozone        !

 real(kind=kind_phys),intent(in),dimension(its:,:):: &
    pattern_spp_pbl

 real(kind=kind_phys),intent(in),dimension(its:,:):: &
    w             !

!inout arguments:
 integer,intent(inout),dimension(its:):: &
    kpbl,        &!
    ktop_plume    !

 real(kind=kind_phys),intent(inout),dimension(its:):: &
    pblh

 real(kind=kind_phys),intent(inout),dimension(its:,:):: &
    cldfra_bl,   &!
    qc_bl,       &!
    qi_bl         !

 real(kind=kind_phys),intent(inout),dimension(its:,:):: &
    el_pbl,      &!
    qke,         &!
    qke_adv,     &!
    cov,         &!
    qsq,         &!
    tsq,         &!
    sh,          &!
    sm            !

 real(kind=kind_phys),intent(inout),dimension(its:,:):: &
    rublten,     &!
    rvblten,     &!
    rthblten,    &!
    rqvblten,    &!
    rqcblten,    &!
    rqiblten,    &!
    rqsblten,    &!
    rqncblten,   &!
    rqniblten,   &!
    rqnifablten, &!
    rqnwfablten, &!
    rqnbcablten, &!
    rqozblten     !

 real(kind=kind_phys),intent(inout),dimension(its:,:):: &
    edmf_a,      &!
    edmf_w,      &!
    edmf_qt,     &!
    edmf_thl,    &!
    edmf_ent,    &!
    edmf_qc,     &!
    sub_thl,     &!
    sub_sqv,     &!
    det_thl,     &!
    det_sqv       !

 real(kind=kind_phys),intent(inout),dimension(its:,:),optional:: &
    edmf_a_dd,   &!
    edmf_w_dd,   &!
    edmf_qt_dd,  &!
    edmf_thl_dd, &!
    edmf_ent_dd, &!
    edmf_qc_dd


!output arguments:
 character(len=*),intent(out):: &
    errmsg        ! output error message (-).

 integer,intent(out):: &
    errflg        ! output error flag (-).

 real(kind=kind_phys),intent(out),dimension(:):: &
    maxwidth,   &!
    maxmf,      &!
    ztop_plume

 real(kind=kind_phys),intent(out),dimension(its:,:):: &
    exch_h,      &!
    exch_m        !

 real(kind=kind_phys),intent(out),dimension(its:,:),optional:: &
    dqke,        &!
    qwt,         &!
    qshear,      &!
    qbuoy,       &!
    qdiss         !


!local variable and arrays:
 logical:: initialize_qke

 integer:: i,k

 real(kind=kind_phys):: qc_bl2,qi_bl2
 real(kind=kind_phys):: cpm,exnerg,flq,flqc,flqv,flt,fltv,phh,pmz,psig_bl,psig_shcu,sqcg,phi_m, &
                        th_sfc,zet,ts_decay








!JOE-top-down diffusion
 logical :: cloudflg
 integer :: kk,kminrad

 real(kind=kind_phys),parameter:: pfac =2.0, zfmin = 0.01, phifac=8.0
 real(kind=kind_phys):: maxkhtopdown
 real(kind=kind_phys):: bfxpbl,dthvx,tmp1,temps,templ,zl1,wstar3_2
 real(kind=kind_phys):: ent_eff,radsum,radflux,we,rcldb,rvls,minrad,zminrad
!JOE-end top down


!local 1D input arguments:
 real(kind=kind_phys):: dx1,xland1,ps1,ts1,qsfc1,ust1,ch1,hfx1,qfx1,rmol1,wspd1, &
    uoce1,voce1,znt1

!local 1D inout arguments:
 integer:: kpbl1,ktop_plume1

 real(kind=kind_phys):: pblh1

!local 1D output arguments:
 real(kind=kind_phys):: maxwidth1,maxmf1,ztop_plume1


!substepping TKE:
 integer:: nsub
 real(kind=kind_phys):: delt2



!VARIABLES NEEDED FOR MIXING OF CHEMICAL SPECIES:
#if(WRF_CHEM == 1)
!--- inputs:
 logical,intent(in):: mix_chem
 integer,intent(in):: nchem,kdvel,ndvel
 real(kind=kind_phys),intent(in),dimension(its:ite),optional:: frp,emis_ant_no
 real(kind=kind_phys),intent(in),dimension(its:ite,ndvel):: vdep

!--- inouts:
 real(kind=kind_phys),intent(inout),dimension(its:ite,kts:kte,nchem):: chem
#else
 logical,parameter:: mix_chem = .false.
 integer,parameter:: nchem = 1
 integer,parameter:: kdvel = 1
 integer,parameter:: ndvel = 1
#endif
!--- local variables and arrays:
 logical,parameter:: rrfs_sd   = .false.
 logical,parameter:: smoke_dbg = .false.
 logical,parameter:: enh_mix   = .false.

 integer:: ic 
 real(kind=kind_phys):: emis_ant_no1,frp1
 !END VARIABLES NEEDED FOR MIXING OF CHEMICAL SPECIES.

!-----------------------------------------------------------------------------------------------------------------

 errmsg = " "
 errflg = 0

 has_dqke   = present(dqke)
 has_budget = present(qwt) .and. present(qbuoy) .and. present(qshear) .and. &
              present(qdiss) .and. present(dqke)
 has_dd     = present(edmf_a_dd) .and. present(edmf_w_dd) .and. present(edmf_qt_dd) .and. &
              present(edmf_thl_dd) .and. present(edmf_ent_dd) .and. present(edmf_qc_dd)
#ifdef _OPENACC
 ! the column kernel references every optional argument: the device build needs all of them
 if (.not. (has_budget .and. has_dd)) then
    errmsg = 'bl_mynn_run: the OpenACC build needs dqke, qwt, qshear, qbuoy, qdiss and edmf_*_dd'
    errflg = 1
    return
 endif
#endif

 call bl_mynn_ws_ensure(kts,kte,kme,nchem,ndvel,ite-its+1)

 ! The column computation runs in four stages, each a loop over the columns:
 !   1. column state: input copies, initialization, PBL height, surface fluxes, subgrid clouds
 !   2. mass flux: EDMF updrafts (dmp_mf) and downdrafts (ddmf_jpl)
 !   3. eddy diffusion: mixing length, diffusivities (mym_turbulence), TKE (mym_predict)
 !   4. tendencies: implicit solves (mynn_tendencies), chemistry mixing, outputs
 ! Column arrays live in the workspace slice jcol (bl_mynn_workspace) and column scalars
 ! a later stage needs in the ws_col_* arrays, so the stages share nothing else.
 ! GPU: one column per gang (vector length 32: the column's independent k loops may use the
 ! lanes, the rest runs on one lane); the column routines are acc routine seq, the
 ! arguments present (bl_mynn_compat). Separate kernels keep each stage's registers and
 ! call arguments out of the others' stack frames.

!=== stage 1: column state ========================================================================
 !$acc parallel loop gang vector_length(32) default(present) private(bfxpbl,ch1,cloudflg,cpm,delt2,dthvx,dx1, &
 !$acc   emis_ant_no1,ent_eff,exnerg,flq,flqc,flqv,flt,fltv,frp1,hfx1,ic,initialize_qke,k,kk, &
 !$acc   kminrad,kpbl1,ktop_plume1,maxkhtopdown,maxmf1,maxwidth1,minrad,nsub,pblh1,phh,phi_m,pmz, &
 !$acc   ps1,psig_bl,psig_shcu,qc_bl2,qfx1,qi_bl2,qsfc1,radflux,radsum,rcldb,rmol1,rvls,sqcg,templ, &
 !$acc   temps,th_sfc,tmp1,ts1,ts_decay,uoce1,ust1,voce1,we,wspd1,wstar3_2,xland1,zet,zl1,zminrad, &
 !$acc   znt1,ztop_plume1)
 do i = its,ite
    jcol = i - its + 1

    if(has_dqke) then
       do k = kts,kte
          dqke(i,k) = qke(i,k)
       enddo
    endif

!--- initialization of 2D inout tendencies:
    do k = kts,kte
       rublten(i,k)     = 0._kind_phys
       rvblten(i,k)     = 0._kind_phys
       rthblten(i,k)    = 0._kind_phys
       rqvblten(i,k)    = 0._kind_phys
       rqcblten(i,k)    = 0._kind_phys       
       rqiblten(i,k)    = 0._kind_phys       
       rqsblten(i,k)    = 0._kind_phys
       rqncblten(i,k)   = 0._kind_phys       
       rqniblten(i,k)   = 0._kind_phys       
       rqnifablten(i,k) = 0._kind_phys       
       rqnwfablten(i,k) = 0._kind_phys       
       rqnbcablten(i,k) = 0._kind_phys
       rqozblten(i,k)   = 0._kind_phys
    enddo

!--- initialization of 1D input variables using 2D input variables:
    dx1    = dx(i)
    xland1 = xland(i)
    ps1    = ps(i)
    ts1    = ts(i)
    qsfc1  = qsfc(i)
    ust1   = ust(i)
    ch1    = ch(i)
    hfx1   = hfx(i)
    qfx1   = qfx(i)
    rmol1  = rmol(i)
    wspd1  = wspd(i)
    uoce1  = uoce(i)
    voce1  = voce(i)
    znt1   = znt(i)

    do k = kts,kte
       ws_run_dz1(k, jcol)        = dz(i,k)
       ws_run_u1(k, jcol)         = u(i,k)
       ws_run_v1(k, jcol)         = v(i,k)
       ws_run_w1(k, jcol)         = w(i,k)
       ws_run_th1(k, jcol)        = th(i,k)
       ws_run_tk1(k, jcol)        = tt(i,k)
       ws_run_p1(k, jcol)         = p(i,k)
       ws_run_ex1(k, jcol)        = exner(i,k)
       ws_run_rho1(k, jcol)       = rho(i,k)
       ws_run_sh1(k, jcol)        = sh(i,k)
       ws_run_sm1(k, jcol)        = sm(i,k)
       ws_run_rthraten1(k, jcol)  = rthraten(i,k)
       ws_run_sqv1(k, jcol)       = sqv(i,k)
       ws_run_sqc1(k, jcol)       = sqc(i,k)
       ws_run_sqi1(k, jcol)       = sqi(i,k)
       ws_run_sqs1(k, jcol)       = sqs(i,k)
       ws_run_qnc1(k, jcol)       = qnc(i,k)
       ws_run_qni1(k, jcol)       = qni(i,k)
       ws_run_qnifa1(k, jcol)     = qnifa(i,k)
       ws_run_qnwfa1(k, jcol)     = qnwfa(i,k)
       ws_run_qnbca1(k, jcol)     = qnbca(i,k)
       ws_run_qozone1(k, jcol)    = qozone(i,k)
       ws_run_kzero(k, jcol)      = 0._kind_phys
    enddo
    do k = kte,kte+1
       ws_run_w1(k, jcol) = w(i,k)
    enddo

!--- initialization of the PBL stochastic forcing:
    if(spp_pbl .eq. 1) then
       do k = kts,kte
          ws_run_rstoch_col(k, jcol) = pattern_spp_pbl(i,k)
       enddo
    else
       do k = kts,kte
          ws_run_rstoch_col(k, jcol) = 0._kind_phys
       enddo
    endif


!--- initialization of 1D inout variables using 2D inout variables:
    kpbl1 = kpbl(i)
    pblh1 = pblh(i)

    do k = kts,kte
       ws_run_cldfra_bl1(k, jcol) = cldfra_bl(i,k)
       ws_run_qc_bl1(k, jcol)     = qc_bl(i,k)
       ws_run_qi_bl1(k, jcol)     = qi_bl(i,k)
    enddo

    do k = kts,kte
       ws_run_el_pbl1(k, jcol)  = el_pbl(i,k)
       ws_run_qke1(k, jcol)     = qke(i,k)
       ws_run_qke_adv1(k, jcol) = qke_adv(i,k)
       ws_run_cov1(k, jcol)     = cov(i,k)
       ws_run_qsq1(k, jcol)     = qsq(i,k)
       ws_run_tsq1(k, jcol)     = tsq(i,k)
       ws_run_sh1(k, jcol)      = sh(i,k)
       ws_run_sm1(k, jcol)      = sm(i,k)
    enddo

!--- initialization of 1D local variables:
    maxkhtopdown = 0._kind_phys

    do k = kts,kte
       ws_run_du1(k, jcol)      = 0._kind_phys
       ws_run_dv1(k, jcol)      = 0._kind_phys
       ws_run_dth1(k, jcol)     = 0._kind_phys
       ws_run_dqv1(k, jcol)     = 0._kind_phys
       ws_run_dqc1(k, jcol)     = 0._kind_phys
       ws_run_dqi1(k, jcol)     = 0._kind_phys
       ws_run_dqs1(k, jcol)     = 0._kind_phys
       ws_run_dqnc1(k, jcol)    = 0._kind_phys
       ws_run_dqni1(k, jcol)    = 0._kind_phys
       ws_run_dqnifa1(k, jcol)  = 0._kind_phys
       ws_run_dqnwfa1(k, jcol)  = 0._kind_phys
       ws_run_dqnbca1(k, jcol)  = 0._kind_phys
       ws_run_dqozone1(k, jcol) = 0._kind_phys
    enddo
    do k = kts,kte
       ws_run_edmf_a1(k, jcol)   = 0._kind_phys
       ws_run_edmf_w1(k, jcol)   = 0._kind_phys
       ws_run_edmf_qc1(k, jcol)  = 0._kind_phys
       ws_run_edmf_ent1(k, jcol) = 0._kind_phys
       ws_run_edmf_qt1(k, jcol)  = 0._kind_phys
       ws_run_edmf_thl1(k, jcol) = 0._kind_phys
       ws_run_sub_thl1(k, jcol)  = 0._kind_phys
       ws_run_sub_sqv1(k, jcol)  = 0._kind_phys
       ws_run_det_thl1(k, jcol)  = 0._kind_phys
       ws_run_det_sqv1(k, jcol)  = 0._kind_phys

       ws_run_edmf_a_dd1(k, jcol)   = 0._kind_phys
       ws_run_edmf_w_dd1(k, jcol)   = 0._kind_phys
       ws_run_edmf_qc_dd1(k, jcol)  = 0._kind_phys
       ws_run_edmf_ent_dd1(k, jcol) = 0._kind_phys
       ws_run_edmf_qt_dd1(k, jcol)  = 0._kind_phys
       ws_run_edmf_thl_dd1(k, jcol) = 0._kind_phys
    enddo
    do k = kts,kte
       ws_run_dqke1(k, jcol)   = 0._kind_phys
       ws_run_qwt1(k, jcol)    = 0._kind_phys
       ws_run_qshear1(k, jcol) = 0._kind_phys
       ws_run_qbuoy1(k, jcol)  = 0._kind_phys
       ws_run_qdiss1(k, jcol)  = 0._kind_phys
       ws_run_exch_h1(k, jcol) = 0._kind_phys
       ws_run_exch_m1(k, jcol) = 0._kind_phys
    enddo
    do k = kts,kte
       ws_run_sub_u(k, jcol)   = 0._kind_phys
       ws_run_sub_v(k, jcol)   = 0._kind_phys
       ws_run_det_sqc(k, jcol) = 0._kind_phys
       ws_run_det_u(k, jcol)   = 0._kind_phys
       ws_run_det_v(k, jcol)   = 0._kind_phys
    enddo
    do k = kts,kte+1
       ws_run_s_aw1(k, jcol)      = 0._kind_phys
       ws_run_s_awthl1(k, jcol)   = 0._kind_phys
       ws_run_s_awqt1(k, jcol)    = 0._kind_phys
       ws_run_s_awqv1(k, jcol)    = 0._kind_phys
       ws_run_s_awqc1(k, jcol)    = 0._kind_phys
       ws_run_s_awu1(k, jcol)     = 0._kind_phys
       ws_run_s_awv1(k, jcol)     = 0._kind_phys
       ws_run_s_awqke1(k, jcol)   = 0._kind_phys
       ws_run_s_awqnc1(k, jcol)   = 0._kind_phys
       ws_run_s_awqni1(k, jcol)   = 0._kind_phys
       ws_run_s_awqnwfa1(k, jcol) = 0._kind_phys
       ws_run_s_awqnifa1(k, jcol) = 0._kind_phys
       ws_run_s_awqnbca1(k, jcol) = 0._kind_phys
    enddo
    do k = kts,kte+1
       ws_run_sd_aw1(k, jcol)     = 0._kind_phys
       ws_run_sd_awthl1(k, jcol)  = 0._kind_phys
       ws_run_sd_awqt1(k, jcol)   = 0._kind_phys
       ws_run_sd_awqv1(k, jcol)   = 0._kind_phys
       ws_run_sd_awqc1(k, jcol)   = 0._kind_phys
       ws_run_sd_awu1(k, jcol)    = 0._kind_phys
       ws_run_sd_awv1(k, jcol)    = 0._kind_phys
       ws_run_sd_awqke1(k, jcol)  = 0._kind_phys
    enddo
    do k = kts,kte
       ws_run_cldfra_bl1_old(k, jcol) = 0._kind_phys
       ws_run_qc_bl1_old(k, jcol)     = 0._kind_phys
       ws_run_qi_bl1_old(k, jcol)     = 0._kind_phys
    enddo

    do k = kts,kte
       ws_run_qv1(k, jcol) = ws_run_sqv1(k, jcol)/(1.-ws_run_sqv1(k, jcol))
       ws_run_qc1(k, jcol) = ws_run_sqc1(k, jcol)/(1.-ws_run_sqv1(k, jcol))
       ws_run_qi1(k, jcol) = ws_run_sqi1(k, jcol)/(1.-ws_run_sqv1(k, jcol))
       ws_run_qs1(k, jcol) = ws_run_sqs1(k, jcol)/(1.-ws_run_sqv1(k, jcol))
    enddo

    k = kts
    ws_run_zw(k, jcol) = 0._kind_phys
    do k = kts+1,kte+1
       ws_run_zw(k, jcol) = ws_run_zw(k-1, jcol) + ws_run_dz1(k-1, jcol)
    enddo

!INITIALIZATION OF LOCAL CHEMICAL SPECIES:
#if(WRF_CHEM == 1)
    do ic = 1,nchem
       ws_run_vd1(ic, jcol) = vdep(i,ic)
       do k = kts,kte
          ws_run_chem1(k,ic, jcol) = chem(i,k,ic)
       enddo
    enddo
    if(present(emis_ant_no) .and. present(frp)) then
       emis_ant_no1 = emis_ant_no(i)
       frp1 = frp(i)
    else
       emis_ant_no1 = 0._kind_phys
       frp1 = 0._kind_phys
    endif
    !END INITIALIZATION OF LOCAL CHEMICAL SPECIES.
#else
    do ic = 1,nchem
       ws_run_vd1(ic, jcol) = 0._kind_phys
       do k = kts,kte
          ws_run_chem1(k,ic, jcol) = 0._kind_phys
       enddo
    enddo
    emis_ant_no1 = 0._kind_phys
    frp1 = 0._kind_phys
#endif
    do ic = 1,nchem
       do k = kts,kte+1
          ws_run_s_awchem1(k,ic, jcol) = 0._kind_phys
       enddo
    enddo
!END INITIALIZATION OF LOCAL CHEMICAL SPECIES.


    do k = kts,kte
       !keep snow out for now - increase ceiling bias
       ws_run_sqw(k, jcol) = ws_run_sqv1(k, jcol)+ws_run_sqc1(k, jcol)+ws_run_sqi1(k, jcol) !+sqs1(k)
       ws_run_thl(k, jcol) = ws_run_th1(k, jcol) - xlvcp/ws_run_ex1(k, jcol)*ws_run_sqc1(k, jcol) - xlscp/ws_run_ex1(k, &
          & jcol)*(ws_run_sqi1(k, jcol))!+sqs1(k))
       ws_run_thetav(k, jcol) = ws_run_th1(k, jcol)*(1.+0.608*ws_run_sqv1(k, jcol))

       !Use form from Tripoli and Cotton (1981) with their
       !suggested min temperature to improve accuracy.    
       !thl(k)=th(k)*(1.- xlvcp/MAX(tk1(k),TKmin)*sqc1(k) - xlscp/MAX(tk1(k),TKmin)*sqi1(k))
       !thetav(k) = th1(k)*(1.+p608)*sqv1(k)
    enddo

!-----------------------------------------------------------------------------------------------------------------
!initflag > 0:
!-----------------------------------------------------------------------------------------------------------------
    if(initflag > 0 .and. .not.restart) then

       !test to see if we want to initialize qke1:
       if((restart .or. cycling)) then
          if(ws_run_qke1(kts, jcol) < 0.0002) then
             initialize_qke = .true.
          else
             initialize_qke = .false.
          endif
       else ! not cycling or restarting:
          initialize_qke = .true.
       endif

       if(.not.restart .or. .not.cycling) then
          do k = kts,kte
             ws_run_sh1(k, jcol)        = 0._kind_phys
             ws_run_sm1(k, jcol)        = 0._kind_phys
             ws_run_el_pbl1(k, jcol)    = 0._kind_phys
             ws_run_tsq1(k, jcol)       = 0._kind_phys
             ws_run_qsq1(k, jcol)       = 0._kind_phys
             ws_run_cov1(k, jcol)       = 0._kind_phys
             ws_run_cldfra_bl1(k, jcol) = 0._kind_phys
             ws_run_qc_bl1(k, jcol)     = 0._kind_phys
             ws_run_qi_bl1(k, jcol)     = 0._kind_phys
             ws_run_qke1(k, jcol)       = 0._kind_phys
          enddo
       endif
       do k = kts,kte
          ws_run_cldfra_bl1_old(k, jcol) = 0._kind_phys
          ws_run_qc_bl1_old(k, jcol)     = 0._kind_phys
          ws_run_qi_bl1_old(k, jcol)     = 0._kind_phys
       enddo

       if(initialize_qke) then
          do k = kts,kte
             ws_run_qke1(k, jcol)=5.*ust1*max((ust1*700.-ws_run_zw(k, jcol))/(max(ust1,0.01)*700.),0.01)
          enddo
       endif

       !--- computes the PBL height:
       call get_pblh(kts,kte,pblh1,ws_run_thetav(:, jcol),ws_run_qke1(:, jcol),ws_run_zw(:, jcol),ws_run_dz1(:, jcol), &
          & xland1,kpbl1)

       !--- computes the similarity functions:
       if(bl_mynn_scaleaware) then
          call scale_aware(dx1,pblh1,psig_bl,psig_shcu)
       else
          psig_bl = 1._kind_phys
          psig_shcu = 1._kind_phys
       endif

       !--- calls mym_initialize:
       call mym_initialize(                   & 
                kts,kte,xland1,               &
                ws_run_dz1(:, jcol),dx1,ws_run_zw(:, jcol),                   &
                ws_run_u1(:, jcol),ws_run_v1(:, jcol),ws_run_thl(:, jcol),ws_run_sqv1(:, jcol),               &
                pblh1,ws_run_th1(:, jcol),ws_run_thetav(:, jcol),ws_run_sh1(:, jcol),ws_run_sm1(:, jcol),     &
                ust1, rmol1,                  &
                ws_run_el_pbl1(:, jcol),ws_run_qke1(:, jcol),ws_run_tsq1(:, jcol),ws_run_qsq1(:, jcol),ws_run_cov1(:, jcol),  &
                psig_bl,ws_run_cldfra_bl1(:, jcol),           &
                bl_mynn_mixlength,            &
                ws_run_edmf_w1(:, jcol),ws_run_edmf_a1(:, jcol),              &
                initialize_qke,               &
                spp_pbl,ws_run_rstoch_col(:, jcol), jcol)

    endif
!-----------------------------------------------------------------------------------------------------------------
!end initflag > 0:
!-----------------------------------------------------------------------------------------------------------------


    if(bl_mynn_tkeadvect) then
       do k = kts,kte
          ws_run_qke1(k, jcol) = ws_run_qke_adv1(k, jcol)
       enddo
    endif
    !Joe-TKE budget:
    if(bl_mynn_tkebudget) then
       do k = kts,kte
          ws_run_dqke1(k, jcol) = ws_run_qke1(k, jcol)
       enddo
    endif
    if(icloud_bl > 0) then
       do k = kts,kte
          ws_run_cldfra_bl1_old(k, jcol) = ws_run_cldfra_bl1(k, jcol)
          ws_run_qc_bl1_old(k, jcol)     = ws_run_qc_bl1(k, jcol)
          ws_run_qi_bl1_old(k, jcol)     = ws_run_qi_bl1(k, jcol)
       enddo
    endif

    !--- computes the PBL height:
    call get_pblh(kts,kte,pblh1,ws_run_thetav(:, jcol),ws_run_qke1(:, jcol),ws_run_zw(:, jcol),ws_run_dz1(:, jcol),xland1,kpbl1)

    !--- computes the similarity functions:
    if(bl_mynn_scaleaware) then
       call scale_aware(dx1,pblh1,psig_bl,psig_shcu)
    else
       psig_bl   = 1._kind_phys
       psig_shcu = 1._kind_phys
    endif

    sqcg   = 0.0   !ill-defined variable; qcg has been removed
    cpm    = cp*(1.+0.84*ws_run_qv1(kts, jcol))
    exnerg = (ps1/p1000mb)**rcp

    !-----------------------------------------------------
    !ORIGINAL CODE
    !flt = hfx(i)/( rho(i,kts)*cpm ) &
    ! +xlvcp*ch(i)*(sqc(kts)/exner(i,kts) -sqcg/exnerg)
    !flq = qfx(i)/  rho(i,kts)       &
    !    -ch(i)*(sqc(kts)   -sqcg )
    !-----------------------------------------------------
    flqv   = qfx1/ws_run_rho1(kts, jcol)
    flqc   = 0.0 !currently no sea-spray fluxes, fog settling hangled elsewhere
    th_sfc = ts1/ws_run_ex1(kts, jcol)

    !--- turbulent flux for the TKE voundary conditions:
    flq  = flqv + flqc                                  ! Latent
    flt  = hfx1/(ws_run_rho1(kts, jcol)*cpm ) - xlvcp*flqc/ws_run_ex1(kts, jcol)  ! Temperature flux
    fltv = flt + flqv*p608*th_sfc                       ! Virtual temperature flux  

    !--- update 1/L using updated sfc heat flux and friction velocity:
    rmol1 = -karman*gtr*fltv/max(ust1**3,1.0e-6)
    zet = 0.5*ws_run_dz1(kts, jcol)*rmol1
    zet = max(zet, -20.)
    zet = min(zet,  20.)                                         

    !if(i.eq.idbg)print*,"updated z/L=",zet                      
    if(bl_mynn_stfunc == 0) then                                
       !original Kansas-type stability functions:
       if(zet >= 0.0) then                                    
          pmz = 1.0 + (cphm_st-1.0) * zet
          phh = 1.0 +  cphh_st      * zet
       else
          pmz = 1.0/    (1.0-cphm_unst*zet)**0.25 - zet          
          phh = 1.0/sqrt(1.0-cphh_unst*zet)                      
       endif
       phi_m = pmz + zet
    else
       !updated stability functions (Puhales, 2020):
       phi_m = phim(zet)
       pmz   = phi_m - zet                                       
       phh   = phih(zet)                                         
    endif 

    !call mym_condensation() to calculate the nonconvective component of the subgrid-scale cloud fraction
    !and mixing ratio as well as the functions used to calculate the buoyancy flux. Different cloud PDFs
    !can be selected by use of the namelist parameter bl_mynn_cloudpdf:
    do k = kts,kte
       ws_run_vt(k, jcol)  = 0._kind_phys
       ws_run_vq(k, jcol)  = 0._kind_phys
       ws_run_sgm(k, jcol) = 0._kind_phys
    enddo

    call  mym_condensation(kts,kte,          &
              dx1,ws_run_dz1(:, jcol),ws_run_zw(:, jcol),xland1,             &
              ws_run_thl(:, jcol),ws_run_sqw(:, jcol),ws_run_sqv1(:, jcol),ws_run_sqc1(:, jcol),ws_run_sqi1(:, jcol), &
                 & ws_run_sqs1(:, jcol),   &
              ws_run_p1(:, jcol),ws_run_ex1(:, jcol),ws_run_tsq1(:, jcol),ws_run_qsq1(:, jcol),ws_run_cov1(:, jcol),         &
              ws_run_sh1(:, jcol),ws_run_el_pbl1(:, jcol),bl_mynn_cloudpdf,  &
              ws_run_qc_bl1(:, jcol),ws_run_qi_bl1(:, jcol),ws_run_cldfra_bl1(:, jcol),      &
              pblh1,hfx1,                    &
              ws_run_vt(:, jcol),ws_run_vq(:, jcol),ws_run_th1(:, jcol),ws_run_sgm(:, jcol),rmol1,           &
              spp_pbl,ws_run_rstoch_col(:, jcol), jcol)


    !add TKE source driven by cloud top cooling. calculate the buoyancy production of tke from cloud-top
    !cooling when bl_mynn_topdown = .true.
    if(bl_mynn_topdown)then
       call topdown_cloudrad(kts,kte,ws_run_dz1(:, jcol),ws_run_zw(:, jcol),fltv,             &
                    xland1,kpbl1,pblh1,                       &
                    ws_run_sqc1(:, jcol),ws_run_sqi1(:, jcol),ws_run_sqw(:, jcol),ws_run_thl(:, jcol),ws_run_th1(:, &
                       & jcol),ws_run_ex1(:, jcol),ws_run_p1(:, jcol),ws_run_rho1(:, jcol),ws_run_thetav(:, jcol), &
                    ws_run_cldfra_bl1(:, jcol),ws_run_rthraten1(:, jcol),                     &
                    maxkhtopdown,ws_run_khtopdown(:, jcol),ws_run_tkeprodtd(:, jcol))
    else
       maxkhtopdown = 0._kind_phys
       do k = kts,kte
          ws_run_khtopdown(k, jcol) = 0._kind_phys
          ws_run_tkeprodtd(k, jcol) = 0._kind_phys
       enddo
    endif


 !--- column scalars of stage 1 the later stages use:
    ws_col_rmol1(jcol)     = rmol1
    ws_col_kpbl1(jcol)     = kpbl1
    ws_col_pblh1(jcol)     = pblh1
    ws_col_psig_bl(jcol)   = psig_bl
    ws_col_psig_shcu(jcol) = psig_shcu
    ws_col_flt(jcol)       = flt
    ws_col_fltv(jcol)      = fltv
    ws_col_flq(jcol)       = flq
    ws_col_flqv(jcol)      = flqv
    ws_col_flqc(jcol)      = flqc
    ws_col_th_sfc(jcol)    = th_sfc
    ws_col_pmz(jcol)       = pmz
    ws_col_phh(jcol)       = phh
    ws_col_phi_m(jcol)     = phi_m
    ws_col_zet(jcol)       = zet
    ws_col_emis_ant_no1(jcol) = emis_ant_no1
    ws_col_frp1(jcol)      = frp1

 enddo

!=== stage 2: mass flux ===========================================================================
 !$acc parallel loop gang vector_length(32) default(present) private(dx1,flq,flqv,flt,fltv,kpbl1, &
 !$acc   ktop_plume1,maxmf1,maxwidth1,pblh1,psig_shcu,th_sfc,ust1,xland1,ztop_plume1)
 do i = its,ite
    jcol = i - its + 1
    dx1       = dx(i)
    xland1    = xland(i)
    ust1      = ust(i)
    kpbl1     = ws_col_kpbl1(jcol)
    pblh1     = ws_col_pblh1(jcol)
    psig_shcu = ws_col_psig_shcu(jcol)
    flt       = ws_col_flt(jcol)
    fltv      = ws_col_fltv(jcol)
    flq       = ws_col_flq(jcol)
    flqv      = ws_col_flqv(jcol)
    th_sfc    = ws_col_th_sfc(jcol)

    ktop_plume1 = 0
    maxwidth1   = 0._kind_phys
    maxmf1      = 0._kind_phys
    ztop_plume1 = 0._kind_phys

    !--- calls subroutine dmp_mf():
    if(bl_mynn_edmf) then
       call dmp_mf_init_plumes(kts,kte,jcol)
       call dmp_mf( i,                             &
                kts,kte,delt,ws_run_zw(:, jcol),ws_run_dz1(:, jcol),ws_run_p1(:, jcol),ws_run_rho1(:, jcol),       &
                bl_mynn_edmf_mom,                  &
                bl_mynn_edmf_tke,                  &
                bl_mynn_mixscalars,                &
                ws_run_u1(:, jcol),ws_run_v1(:, jcol),ws_run_w1(:, jcol),ws_run_th1(:, jcol),ws_run_thl(:, jcol), &
                   & ws_run_thetav(:, jcol),ws_run_tk1(:, jcol),       &
                ws_run_sqw(:, jcol),ws_run_sqv1(:, jcol),ws_run_sqc1(:, jcol),ws_run_qke1(:, jcol),                &
                ws_run_qnc1(:, jcol),ws_run_qni1(:, jcol),ws_run_qnwfa1(:, jcol),ws_run_qnifa1(:, jcol),ws_run_qnbca1(:, &
                   & jcol),    &
                ws_run_ex1(:, jcol),ws_run_vt(:, jcol),ws_run_vq(:, jcol),ws_run_sgm(:, jcol),                     &
                ust1,flt,fltv,flq,flqv,            &
                pblh1,kpbl1,dx1,                   &
                xland1,th_sfc,                     &
                !now outputs - tendencies
                !dth1mf,dqv1mf,dqc1mf,du1mf,dv1mf, &
                !outputs - updraft properties
                ws_run_edmf_a1(:, jcol),ws_run_edmf_w1(:, jcol),ws_run_edmf_qt1(:, jcol),          &
                ws_run_edmf_thl1(:, jcol),ws_run_edmf_ent1(:, jcol),ws_run_edmf_qc1(:, jcol),      &
                !for the solver
                ws_run_s_aw1(:, jcol),ws_run_s_awthl1(:, jcol),ws_run_s_awqt1(:, jcol),            &
                ws_run_s_awqv1(:, jcol),ws_run_s_awqc1(:, jcol),                   &
                ws_run_s_awu1(:, jcol),ws_run_s_awv1(:, jcol),ws_run_s_awqke1(:, jcol),            &
                ws_run_s_awqnc1(:, jcol),ws_run_s_awqni1(:, jcol),                 &
                ws_run_s_awqnwfa1(:, jcol),ws_run_s_awqnifa1(:, jcol),ws_run_s_awqnbca1(:, jcol),  &
                ws_run_sub_thl1(:, jcol),ws_run_sub_sqv1(:, jcol),                 &
                ws_run_sub_u(:, jcol),ws_run_sub_v(:, jcol),                       &
                ws_run_det_thl1(:, jcol),ws_run_det_sqv1(:, jcol),ws_run_det_sqc(:, jcol),         &
                ws_run_det_u(:, jcol),ws_run_det_v(:, jcol),                       &
                !chem/smoke mixing
                nchem,ws_run_chem1(:,:, jcol),ws_run_s_awchem1(:,:, jcol),             &
                mix_chem,                          &
                ws_run_qc_bl1(:, jcol),ws_run_cldfra_bl1(:, jcol),                 &
                ws_run_qc_bl1_old(:, jcol),ws_run_cldfra_bl1_old(:, jcol),         &
                flag_qc,flag_qi,                   &
                flag_qnc,flag_qni,                 &
                flag_qnwfa,flag_qnifa,flag_qnbca,  &
                psig_shcu,                         &
                maxwidth1,ktop_plume1,             &
                maxmf1,ztop_plume1,                &
                spp_pbl,ws_run_rstoch_col(:, jcol), jcol)

       if(bl_mynn_edmf_dd) then
          call ddmf_jpl(kts,kte,delt,ws_run_zw(:, jcol),ws_run_dz1(:, jcol),ws_run_p1(:, jcol),         &
                    ws_run_u1(:, jcol),ws_run_v1(:, jcol),ws_run_th1(:, jcol),ws_run_thl(:, jcol),ws_run_thetav(:, &
                       & jcol),ws_run_tk1(:, jcol),           &
                    ws_run_sqw(:, jcol),ws_run_sqv1(:, jcol),ws_run_sqc1(:, jcol),ws_run_rho1(:, jcol),ws_run_ex1(:, &
                       & jcol),             &
                    ust1,flt,flq,                       &
                    pblh1,kpbl1,                        &
                    ws_run_edmf_a_dd1(:, jcol),ws_run_edmf_w_dd1(:, jcol),ws_run_edmf_qt_dd1(:, jcol),  &
                    ws_run_edmf_thl_dd1(:, jcol),ws_run_edmf_ent_dd1(:, jcol),          &
                    ws_run_edmf_qc_dd1(:, jcol),                        &
                    ws_run_sd_aw1(:, jcol),ws_run_sd_awthl1(:, jcol),ws_run_sd_awqt1(:, jcol),          &
                    ws_run_sd_awqv1(:, jcol),ws_run_sd_awqc1(:, jcol),ws_run_sd_awu1(:, jcol),ws_run_sd_awv1(:, jcol),  &
                    ws_run_sd_awqke1(:, jcol),                          &
                    ws_run_qc_bl1(:, jcol),ws_run_cldfra_bl1(:, jcol),                  &
                    rthraten)
       endif
    endif


    !--- plume outputs:
    ktop_plume(i) = ktop_plume1
    maxwidth(i)   = maxwidth1
    maxmf(i)      = maxmf1
    ztop_plume(i) = ztop_plume1

 enddo

!=== stage 3: eddy diffusion ======================================================================
 !$acc parallel loop gang vector_length(32) default(present) private(delt2,dx1,flq,flt,fltv,pblh1, &
 !$acc   k,phh,pmz,psig_bl,psig_shcu,rmol1,ust1,xland1)
 do i = its,ite
    jcol = i - its + 1
    dx1       = dx(i)
    xland1    = xland(i)
    ust1      = ust(i)
    rmol1     = ws_col_rmol1(jcol)
    pblh1     = ws_col_pblh1(jcol)
    psig_bl   = ws_col_psig_bl(jcol)
    psig_shcu = ws_col_psig_shcu(jcol)
    flt       = ws_col_flt(jcol)
    fltv      = ws_col_fltv(jcol)
    flq       = ws_col_flq(jcol)
    pmz       = ws_col_pmz(jcol)
    phh       = ws_col_phh(jcol)

    !--- capability to substep the eddy-diffusivity portion:
    !do nsub = 1,2
    delt2 = delt !*0.5    !only works if topdown=0

    call mym_turbulence                        &
             (kts,kte,xland1,bl_mynn_closure,  &
             ws_run_dz1(:, jcol),dx1,ws_run_zw(:, jcol),                       &
             ws_run_u1(:, jcol),ws_run_v1(:, jcol),ws_run_thl(:, jcol),ws_run_thetav(:, jcol),ws_run_sqc1(:, jcol), &
                & ws_run_sqw(:, jcol),        &
             ws_run_qke1(:, jcol),ws_run_tsq1(:, jcol),ws_run_qsq1(:, jcol),ws_run_cov1(:, jcol),              &
             ws_run_vt(:, jcol),ws_run_vq(:, jcol),                            &
             rmol1,flt,fltv,flq,               &
             pblh1,ws_run_th1(:, jcol),                        &
             ws_run_sh1(:, jcol),ws_run_sm1(:, jcol),ws_run_el_pbl1(:, jcol),                  &
             ws_run_dfm(:, jcol),ws_run_dfh(:, jcol),ws_run_dfq(:, jcol),                      &
             ws_run_tcd(:, jcol),ws_run_qcd(:, jcol),ws_run_pdk(:, jcol),                      &
             ws_run_pdt(:, jcol),ws_run_pdq(:, jcol),ws_run_pdc(:, jcol),                      &
             ws_run_qwt1(:, jcol),ws_run_qshear1(:, jcol),ws_run_qbuoy1(:, jcol),ws_run_qdiss1(:, jcol),       &
             bl_mynn_tkebudget,                &
             psig_bl,psig_shcu,                &
             ws_run_cldfra_bl1(:, jcol),bl_mynn_mixlength,     &
             ws_run_edmf_w1(:, jcol),ws_run_edmf_a1(:, jcol),                  &
             ws_run_tkeprodtd(:, jcol),                        &
             spp_pbl,ws_run_rstoch_col(:, jcol), jcol)


    !--- calls subroutine mym_predict() to solve TKE:
    call mym_predict                             &
             (kts,kte,bl_mynn_closure,           &
              delt2,ws_run_dz1(:, jcol),                         &
              ust1,flt,flq,pmz,phh,              &
              ws_run_el_pbl1(:, jcol),ws_run_dfq(:, jcol),ws_run_rho1(:, jcol),ws_run_pdk(:, jcol),ws_run_pdt(:, jcol), &
                 & ws_run_pdq(:, jcol),ws_run_pdc(:, jcol),  &
              ws_run_qke1(:, jcol),ws_run_tsq1(:, jcol),ws_run_qsq1(:, jcol),ws_run_cov1(:, jcol),               &
              ws_run_s_aw1(:, jcol),ws_run_s_awqke1(:, jcol),bl_mynn_edmf_tke,   &
              ws_run_qwt1(:, jcol),ws_run_qdiss1(:, jcol),bl_mynn_tkebudget, jcol)      ! TKE budget (Puhales 2020)

    if(bl_mynn_dheatopt) then
       do k = kts,kte-1
          !set max dissipative heating rate to 7.2 K per hour
          ws_run_diss_heat(k, jcol) = min(max(1.0*(ws_run_qke1(k, jcol)**1.5)/(b1*max(0.5*(ws_run_el_pbl1(k, &
             & jcol)+ws_run_el_pbl1(k+1, jcol)),1.))/cp,0.0),0.002)

          !limit heating above 100 mb:
          ws_run_diss_heat(k, jcol) = ws_run_diss_heat(k, jcol) * exp(-10000./MAX(ws_run_p1(k, jcol),1.))
       enddo
       ws_run_diss_heat(kte, jcol) = 0.
    else
       do k = kts,kte
          ws_run_diss_heat(k, jcol) = 0.
       enddo
    endif       


 enddo

!=== stage 4: tendencies ==========================================================================
 !$acc parallel loop gang vector_length(32) default(present) private(emis_ant_no1,flq,flqc,flqv, &
 !$acc   flt,frp1,ic,k,kpbl1,pblh1,phi_m,ps1,uoce1,ust1,voce1,wspd1,zet)
 do i = its,ite
    jcol = i - its + 1
    ps1    = ps(i)
    ust1   = ust(i)
    wspd1  = wspd(i)
    uoce1  = uoce(i)
    voce1  = voce(i)
    kpbl1  = ws_col_kpbl1(jcol)
    pblh1  = ws_col_pblh1(jcol)
    flt    = ws_col_flt(jcol)
    flq    = ws_col_flq(jcol)
    flqv   = ws_col_flqv(jcol)
    flqc   = ws_col_flqc(jcol)
    phi_m  = ws_col_phi_m(jcol)
    zet    = ws_col_zet(jcol)
    emis_ant_no1 = ws_col_emis_ant_no1(jcol)
    frp1   = ws_col_frp1(jcol)

    !--- call to subroutine mynn_tendencies:
    call mynn_tendencies(kts,kte, &
              delt,ws_run_dz1(:, jcol),ws_run_rho1(:, jcol),                     &
              ws_run_u1(:, jcol),ws_run_v1(:, jcol),ws_run_th1(:, jcol),ws_run_tk1(:, jcol),ws_run_qv1(:, jcol),                 &
              ws_run_qc1(:, jcol),ws_run_qi1(:, jcol),ws_run_kzero(:, jcol),ws_run_qnc1(:, jcol),ws_run_qni1(:, jcol), &
                 & & !kzero replaces qs1 - not mixing snow
              ps1,ws_run_p1(:, jcol),ws_run_ex1(:, jcol),ws_run_thl(:, jcol),                    &
              ws_run_sqv1(:, jcol),ws_run_sqc1(:, jcol),ws_run_sqi1(:, jcol),ws_run_kzero(:, jcol),ws_run_sqw(:, jcol), &
                 & & !kzero replaces sqs - not mxing snow
              ws_run_qnwfa1(:, jcol),ws_run_qnifa1(:, jcol),ws_run_qnbca1(:, jcol),ws_run_qozone1(:, jcol),      &
              ust1,flt,flq,flqv,flqc,            &
              wspd1,uoce1,voce1,                 &
              ws_run_tsq1(:, jcol),ws_run_qsq1(:, jcol),ws_run_cov1(:, jcol),                    &
              ws_run_tcd(:, jcol),ws_run_qcd(:, jcol),                           &
              ws_run_dfm(:, jcol),ws_run_dfh(:, jcol),ws_run_dfq(:, jcol),                       &
              ws_run_du1(:, jcol),ws_run_dv1(:, jcol),ws_run_dth1(:, jcol),ws_run_dqv1(:, jcol),                 &
              ws_run_dqc1(:, jcol),ws_run_dqi1(:, jcol),ws_run_dqs1(:, jcol),ws_run_dqnc1(:, jcol),ws_run_dqni1(:, jcol),        &
              ws_run_dqnwfa1(:, jcol),ws_run_dqnifa1(:, jcol),ws_run_dqnbca1(:, jcol),           &
              ws_run_dqozone1(:, jcol),                          &
              ws_run_diss_heat(:, jcol),                         &
              !mass flux components
              ws_run_s_aw1(:, jcol),ws_run_s_awthl1(:, jcol),ws_run_s_awqt1(:, jcol),            &
              ws_run_s_awqv1(:, jcol),ws_run_s_awqc1(:, jcol),ws_run_s_awu1(:, jcol),ws_run_s_awv1(:, jcol),     &
              ws_run_s_awqnc1(:, jcol),ws_run_s_awqni1(:, jcol),                 &
              ws_run_s_awqnwfa1(:, jcol),ws_run_s_awqnifa1(:, jcol),ws_run_s_awqnbca1(:, jcol),  &
              ws_run_sd_aw1(:, jcol),ws_run_sd_awthl1(:, jcol),ws_run_sd_awqt1(:, jcol),         &
              ws_run_sd_awqv1(:, jcol),ws_run_sd_awqc1(:, jcol),                 &
              ws_run_sd_awu1(:, jcol),ws_run_sd_awv1(:, jcol),                   &
              ws_run_sub_thl1(:, jcol),ws_run_sub_sqv1(:, jcol),                 &
              ws_run_sub_u(:, jcol),ws_run_sub_v(:, jcol),                       &
              ws_run_det_thl1(:, jcol),ws_run_det_sqv1(:, jcol),ws_run_det_sqc(:, jcol),         &
              ws_run_det_u(:, jcol),ws_run_det_v(:, jcol),                       &
              flag_qc,flag_qi,flag_qnc,          &
              flag_qni,flag_qs,                  &
              flag_qnwfa,flag_qnifa,             &
              flag_qnbca,flag_qoz,               &
              ws_run_cldfra_bl1(:, jcol),                        &
              bl_mynn_cloudmix,                  &
              bl_mynn_mixqt,                     &
              bl_mynn_edmf_mom,                  &
              bl_mynn_mixscalars, jcol)


    !--- call to subroutine mynn_mix_chem for PBL and tropospheric mixing of
    !    chemical species:
    if(mix_chem) then
       if(rrfs_sd) then
          call mynn_mix_chem(kts,kte,   &
                    delt,ws_run_dz1(:, jcol),pblh1,     &
                    nchem,kdvel,ndvel,  &
                    ws_run_chem1(:,:, jcol),ws_run_vd1(:, jcol),          &
                    ws_run_rho1(:, jcol),flt,           &
                    ws_run_tcd(:, jcol),ws_run_qcd(:, jcol),            &
                    ws_run_dfh(:, jcol),                &
                    ws_run_s_aw1(:, jcol),ws_run_s_awchem1(:,:, jcol),    &
                    emis_ant_no1,       &
                    frp1,rrfs_sd,       &
                    enh_mix,smoke_dbg)
       else
          call mynn_mix_chem(kts,kte,   &
                    delt,ws_run_dz1(:, jcol),pblh1,     &
                    nchem,kdvel,ndvel,  &
                    ws_run_chem1(:,:, jcol),ws_run_vd1(:, jcol),          &
                    ws_run_rho1(:, jcol),flt,           &
                    ws_run_tcd(:, jcol),ws_run_qcd(:, jcol),            &
                    ws_run_dfh(:, jcol),                &
                    ws_run_s_aw1(:, jcol),ws_run_s_awchem1(:,:, jcol),    &
                    zero,               &
                    zero,rrfs_sd,       &
                    enh_mix,smoke_dbg)
       endif
    endif
#if(WRF == 1)
    !directly updates chem3 instead of computing a tendency:
    do ic = 1,nchem
       do k = kts,kte
          chem(i,k,ic) = max(1.e-12,ws_run_chem1(k,ic, jcol))
       enddo
    enddo
#endif


    !--- computes the exchange coefficients:
    call retrieve_exchange_coeffs(kts,kte,ws_run_dfm(:, jcol),ws_run_dfh(:, jcol),ws_run_dz1(:, jcol),ws_run_exch_m1(:, &
       & jcol),ws_run_exch_h1(:, jcol))


!-----------------------------------------------------------------------------------------------------------------
!begin output of 2D variables:
!-----------------------------------------------------------------------------------------------------------------
    !output tendencies:
    do k = kts,kte
       rublten(i,k)  = ws_run_du1(k, jcol)
       rvblten(i,k)  = ws_run_dv1(k, jcol)
       rthblten(i,k) = ws_run_dth1(k, jcol)
       rqvblten(i,k) = ws_run_dqv1(k, jcol)
    enddo
    if(bl_mynn_cloudmix .and. flag_qc) then       
       do k = kts,kte
          rqcblten(i,k) = ws_run_dqc1(k, jcol)
       enddo
    endif
    if(bl_mynn_cloudmix .and. flag_qi) then
       do k = kts,kte
         rqiblten(i,k) = ws_run_dqi1(k, jcol)
       enddo
    endif
    if(bl_mynn_cloudmix .and. flag_qs) then
       do k = kts,kte
         rqsblten(i,k) = ws_run_dqs1(k, jcol)
       enddo
    endif
    if(bl_mynn_cloudmix .and. bl_mynn_mixscalars .and. flag_qnc) then
       do k = kts,kte
          rqncblten(i,k) = ws_run_dqnc1(k, jcol)
       enddo
    endif
    if(bl_mynn_cloudmix .and. bl_mynn_mixscalars .and. flag_qni) then
       do k = kts,kte
          rqniblten(i,k) = ws_run_dqni1(k, jcol)
       enddo
    endif
    if(bl_mynn_cloudmix .and. bl_mynn_mixscalars .and. flag_qnifa) then
       do k = kts,kte
          rqnifablten(i,k) = ws_run_dqnifa1(k, jcol)
       enddo
    endif
    if(bl_mynn_cloudmix .and. bl_mynn_mixscalars .and. flag_qnwfa) then
       do k = kts,kte
          rqnwfablten(i,k) = ws_run_dqnwfa1(k, jcol)
       enddo
    endif
    if(bl_mynn_cloudmix .and. bl_mynn_mixscalars .and. flag_qnbca) then
       do k = kts,kte
          rqnbcablten(i,k) = ws_run_dqnbca1(k, jcol)
       enddo
    endif
    do k = kts,kte
       rqozblten(i,k) = 0._kind_phys
    enddo

    !inout arrays:
    kpbl(i)       = kpbl1

    pblh(i)  = pblh1

    do k = kts,kte
       cldfra_bl(i,k) = ws_run_cldfra_bl1(k, jcol)
       qc_bl(i,k)     = ws_run_qc_bl1(k, jcol)
       qi_bl(i,k)     = ws_run_qi_bl1(k, jcol)
    enddo

    do k = kts,kte
       el_pbl(i,k)  = ws_run_el_pbl1(k, jcol)
       qke(i,k)     = ws_run_qke1(k, jcol)
       qke_adv(i,k) = ws_run_qke_adv1(k, jcol)
       cov(i,k)     = ws_run_cov1(k, jcol)
       qsq(i,k)     = ws_run_qsq1(k, jcol)
       tsq(i,k)     = ws_run_tsq1(k, jcol)
       sh(i,k)      = ws_run_sh1(k, jcol)
       sm(i,k)      = ws_run_sm1(k, jcol)
    enddo


    !the TKE budget is now given in m**2/s**-3 (Puhales, 2020):
    if(has_budget) then
       if(bl_mynn_tkebudget) then
          !lower boundary condtions (using similarity relationships such as the prognostic equation for Qke)
          k = kts
          ws_run_qshear1(k, jcol) = 4.*(ust1**3*phi_m/(karman*ws_run_dz1(k, jcol)))-ws_run_qshear1(k+1, jcol) ! staggered
          ws_run_qbuoy1(k, jcol)  = 4.*(-ust1**3*zet/(karman*ws_run_dz1(k, jcol)))-ws_run_qbuoy1(k+1, jcol)   ! staggered

          !unstaggering shear and buoy and trasnfering all TKE budget to 2D arrays:
          do k = kts,kte-1
             qshear(i,k) = 0.5*(ws_run_qshear1(k, jcol) + ws_run_qshear1(k+1, jcol)) ! unstaggering in z
             qbuoy(i,k)  = 0.5*(ws_run_qbuoy1(k, jcol)  + ws_run_qbuoy1(k+1, jcol))  ! unstaggering in z
             qwt(i,k)    = ws_run_qwt1(k, jcol)
             qdiss(i,k)  = ws_run_qdiss1(k, jcol)
             dqke(i,k)   = (ws_run_qke1(k, jcol)-dqke(i,k))*0.5/delt
          enddo
          !upper boundary conditions
          k = kte
          qshear(i,k) = 0._kind_phys
          qbuoy(i,k)  = 0._kind_phys
          qwt(i,k)    = 0._kind_phys
          qdiss(i,k)  = 0._kind_phys
          dqke(i,k)   = 0._kind_phys
       else
          do k = kts,kte
             qshear(i,k) = 0._kind_phys
             qbuoy(i,k)  = 0._kind_phys
             qwt(i,k)    = 0._kind_phys
             qdiss(i,k)  = 0._kind_phys
             dqke(i,k)   = 0._kind_phys
          enddo
       endif
    endif


    !optional inout arrays for updraft/downdraft properties:
    if(bl_mynn_edmf .and. bl_mynn_output) then
       do k = kts,kte
          edmf_a(i,k)   = ws_run_edmf_a1(k, jcol)
          edmf_w(i,k)   = ws_run_edmf_w1(k, jcol)
          edmf_qt(i,k)  = ws_run_edmf_qt1(k, jcol)
          edmf_thl(i,k) = ws_run_edmf_thl1(k, jcol)
          edmf_ent(i,k) = ws_run_edmf_ent1(k, jcol)
          edmf_qc(i,k)  = ws_run_edmf_qc1(k, jcol)
          sub_thl(i,k)  = ws_run_sub_thl1(k, jcol)
          sub_sqv(i,k)  = ws_run_sub_sqv1(k, jcol)
          det_thl(i,k)  = ws_run_det_thl1(k, jcol)
          det_sqv(i,k)  = ws_run_det_sqv1(k, jcol)
       enddo
    else
       do k = kts,kte
          edmf_a(i,k)   = 0._kind_phys
          edmf_w(i,k)   = 0._kind_phys
          edmf_qt(i,k)  = 0._kind_phys
          edmf_thl(i,k) = 0._kind_phys
          edmf_ent(i,k) = 0._kind_phys
          edmf_qc(i,k)  = 0._kind_phys
          sub_thl(i,k)  = 0._kind_phys
          sub_sqv(i,k)  = 0._kind_phys
          det_thl(i,k)  = 0._kind_phys
          det_sqv(i,k)  = 0._kind_phys
       enddo
    endif
    if(bl_mynn_edmf_dd .and. bl_mynn_output) then
       if(has_dd) then
          do k = kts,kte
             edmf_a_dd(i,k)   = ws_run_edmf_a_dd1(k, jcol)
             edmf_w_dd(i,k)   = ws_run_edmf_w_dd1(k, jcol)
             edmf_qt_dd(i,k)  = ws_run_edmf_qt_dd1(k, jcol)
             edmf_thl_dd(i,k) = ws_run_edmf_thl_dd1(k, jcol)
             edmf_ent_dd(i,k) = ws_run_edmf_ent_dd1(k, jcol)
             edmf_qc_dd(i,k)  = ws_run_edmf_qc_dd1(k, jcol)
          enddo
       endif
    endif

    !output arrays:
    do k = kts,kte
       exch_h(i,k) = ws_run_exch_h1(k, jcol)
       exch_m(i,k) = ws_run_exch_m1(k, jcol)
    enddo

 enddo

 end subroutine bl_mynn_run

!=================================================================================================================
 end module bl_mynn
!=================================================================================================================
