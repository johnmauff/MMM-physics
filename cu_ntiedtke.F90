!=================================================================================================================
 module cu_ntiedtke_common
 use ccpp_kind_types,only: kind_phys


 implicit none
 save

 real(kind=kind_phys):: alf
 real(kind=kind_phys):: als
 real(kind=kind_phys):: alv
 real(kind=kind_phys):: cpd
 real(kind=kind_phys):: g
 real(kind=kind_phys):: rd
 real(kind=kind_phys):: rv

 real(kind=kind_phys),parameter:: t13   = 1.0/3.0
 real(kind=kind_phys),parameter:: tmelt = 273.16
 real(kind=kind_phys),parameter:: c1es  = 610.78
 real(kind=kind_phys),parameter:: c3les = 17.2693882
 real(kind=kind_phys),parameter:: c3ies = 21.875
 real(kind=kind_phys),parameter:: c4les = 35.86
 real(kind=kind_phys),parameter:: c4ies = 7.66

 real(kind=kind_phys),parameter:: rtwat = tmelt
 real(kind=kind_phys),parameter:: rtber = tmelt-5.
 real(kind=kind_phys),parameter:: rtice = tmelt-23.

 integer,parameter:: momtrans = 2
 real(kind=kind_phys),parameter:: entrdd  = 2.0e-4
 real(kind=kind_phys),parameter:: cmfcmax = 1.0
 real(kind=kind_phys),parameter:: cmfcmin = 1.e-10
 real(kind=kind_phys),parameter:: cmfdeps = 0.30
 real(kind=kind_phys),parameter:: zdnoprc = 2.0e4
 real(kind=kind_phys),parameter:: cprcon  = 1.4e-3
 real(kind=kind_phys),parameter:: pgcoef  = 0.7

 real(kind=kind_phys):: rcpd
 real(kind=kind_phys):: c2es
 real(kind=kind_phys):: c5les
 real(kind=kind_phys):: c5ies
 real(kind=kind_phys):: r5alvcp
 real(kind=kind_phys):: r5alscp
 real(kind=kind_phys):: ralvdcp
 real(kind=kind_phys):: ralsdcp
 real(kind=kind_phys):: ralfdcp
 real(kind=kind_phys):: vtmpc1
 real(kind=kind_phys):: zrg
 !--- constants set in cu_ntiedtke_init, read in device code (gpu-port-mmm-ntiedtke)
 !$acc declare create(alf,als,alv,cpd,g,rd,rv,rcpd,c2es)
 !$acc declare create(c5les,c5ies,r5alvcp,r5alscp,ralvdcp,ralsdcp,ralfdcp,vtmpc1,zrg)

 logical,parameter:: nonequil = .true.
 logical,parameter:: lmfpen   = .true.
 logical,parameter:: lmfmid   = .true.
 logical,parameter:: lmfscv   = .true.
 logical,parameter:: lmfdd    = .true.
 logical,parameter:: lmfdudv  = .true.


!=================================================================================================================
 end module cu_ntiedtke_common
!=================================================================================================================
 module cu_ntiedtke_workspace
!--- persistent work arrays of cu_ntiedtke_run and the cumastrn call tree, formerly their
!    automatic arrays (gpu-port-mmm-ntiedtke). Shapes as before, (ncol[,nlev]): with one GPU
!    thread per column each thread uses its own row. Allocated (and created on the device) by
!    cu_ntiedtke_ws_ensure, reallocated only when ncol or nlev change.
 use ccpp_kind_types,only: kind_phys
 implicit none
 save
 private
 public:: cu_ntiedtke_ws_ensure
 public:: ws_ent_zentr,ws_duv_zdudt,ws_duv_zdvdt,ws_duv_zdp,ws_duv_zuen,ws_duv_zven
 public:: ws_duv_zmfuu,ws_duv_zmfdu,ws_duv_zmfuv,ws_duv_zmfdv,ws_dtq_zdtdt,ws_dtq_zdqdt
 public:: ws_dtq_zdp,ws_flx_idbas,ws_flx_rhevap,ws_ddr_llo2,ws_ddr_itopde,ws_ddr_zdmfen
 public:: ws_ddr_zdmfde,ws_ddr_zcond,ws_ddr_zoentr,ws_ddr_zbuoy,ws_ddr_zph,ws_dlf_llo2
 public:: ws_dlf_ikhsmin,ws_dlf_zcond,ws_dlf_zph,ws_dlf_zhsmin,ws_dlf_ztenwb,ws_dlf_zqenwb
 public:: ws_asc_loflag,ws_asc_llo1,ws_asc_jlx,ws_asc_eta,ws_asc_dz,ws_asc_zoentr
 public:: ws_asc_zdpmean,ws_asc_zph,ws_asc_zdmfen,ws_asc_zdmfde,ws_asc_zmfuu,ws_asc_zmfuv
 public:: ws_asc_zpbase,ws_asc_zqold,ws_asc_zluold,ws_asc_zprecip,ws_asc_zlrain,ws_asc_zbuo
 public:: ws_asc_kup,ws_asc_zodetr,ws_asc_pdmfen,ws_typ_lldcum,ws_typ_loflag,ws_typ_deepflag
 public:: ws_typ_resetflag,ws_typ_kctop,ws_typ_kcbot,ws_typ_zcbase,ws_typ_itoppacel,ws_typ_klab
 public:: ws_typ_eta,ws_typ_dz,ws_typ_coef,ws_typ_zqold,ws_typ_zph,ws_typ_dh
 public:: ws_typ_dhen,ws_typ_kup,ws_typ_vptu,ws_typ_vten,ws_typ_ptu,ws_typ_pqu
 public:: ws_typ_plu,ws_typ_zbuo,ws_typ_abuoy,ws_typ_plude,ws_ini_loflag,ws_ini_zph
 public:: ws_ini_zwmax,ws_mst_loddraf,ws_mst_llo2,ws_mst_kdpl,ws_mst_idtop,ws_mst_ictop0
 public:: ws_mst_ilwmin,ws_mst_ilab,ws_mst_zmfs,ws_mst_zsfl,ws_mst_zcape,ws_mst_zcape1
 public:: ws_mst_zcape2,ws_mst_ztauc,ws_mst_ztaubl,ws_mst_zheat,ws_mst_wup,ws_mst_zdqcv
 public:: ws_mst_wbase,ws_mst_zmfuub,ws_mst_upbl,ws_mst_zhcbase,ws_mst_zmfub,ws_mst_zmfub1
 public:: ws_mst_zdhpbl,ws_mst_zmfuvb,ws_mst_zsum12,ws_mst_zsum22,ws_mst_zrfl,ws_mst_pmfude_rate
 public:: ws_mst_pmfdde_rate,ws_mst_zdpmel,ws_mst_zmfuus,ws_mst_zmfdus,ws_mst_zuv2,ws_mst_ztenu
 public:: ws_mst_ztenv,ws_mst_ztenh,ws_mst_zqenh,ws_mst_zqsenh,ws_mst_ztd,ws_mst_zqd
 public:: ws_mst_zmfus,ws_mst_zmfds,ws_mst_zmfuq,ws_mst_zmfdq,ws_mst_zdmfup,ws_mst_zdmfdp
 public:: ws_mst_zmful,ws_mst_zuu,ws_mst_zvu,ws_mst_zud,ws_mst_zvd,ws_mst_zlglac
 public:: ws_mst_pmflxr,ws_mst_pmflxs,ws_run_locum,ws_run_icbot,ws_run_ictop,ws_run_ktype
 public:: ws_run_pqhfl,ws_run_prsfc,ws_run_pssfc,ws_run_phhfl,ws_run_zrain,ws_run_scale_fac
 public:: ws_run_scale_fac2,ws_run_pum1,ws_run_pvm1,ws_run_ztt,ws_run_ptte,ws_run_pqte
 public:: ws_run_pvom,ws_run_pvol,ws_run_pverv,ws_run_pgeo,ws_run_zqq,ws_run_pcte
 public:: ws_run_ztp1,ws_run_zqp1,ws_run_ztu,ws_run_zqu,ws_run_zlu,ws_run_zlude
 public:: ws_run_zmfu,ws_run_zmfd,ws_run_zqsat,ws_run_pgeoh
 real(kind=kind_phys),allocatable,dimension(:):: ws_ent_zentr
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_duv_zdudt
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_duv_zdvdt
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_duv_zdp
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_duv_zuen
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_duv_zven
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_duv_zmfuu
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_duv_zmfdu
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_duv_zmfuv
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_duv_zmfdv
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_dtq_zdtdt
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_dtq_zdqdt
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_dtq_zdp
 integer,allocatable,dimension(:):: ws_flx_idbas
 real(kind=kind_phys),allocatable,dimension(:):: ws_flx_rhevap
 logical,allocatable,dimension(:):: ws_ddr_llo2
 integer,allocatable,dimension(:):: ws_ddr_itopde
 real(kind=kind_phys),allocatable,dimension(:):: ws_ddr_zdmfen
 real(kind=kind_phys),allocatable,dimension(:):: ws_ddr_zdmfde
 real(kind=kind_phys),allocatable,dimension(:):: ws_ddr_zcond
 real(kind=kind_phys),allocatable,dimension(:):: ws_ddr_zoentr
 real(kind=kind_phys),allocatable,dimension(:):: ws_ddr_zbuoy
 real(kind=kind_phys),allocatable,dimension(:):: ws_ddr_zph
 logical,allocatable,dimension(:):: ws_dlf_llo2
 integer,allocatable,dimension(:):: ws_dlf_ikhsmin
 real(kind=kind_phys),allocatable,dimension(:):: ws_dlf_zcond
 real(kind=kind_phys),allocatable,dimension(:):: ws_dlf_zph
 real(kind=kind_phys),allocatable,dimension(:):: ws_dlf_zhsmin
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_dlf_ztenwb
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_dlf_zqenwb
 logical,allocatable,dimension(:):: ws_asc_loflag
 logical,allocatable,dimension(:):: ws_asc_llo1
 integer,allocatable,dimension(:):: ws_asc_jlx
 real(kind=kind_phys),allocatable,dimension(:):: ws_asc_eta
 real(kind=kind_phys),allocatable,dimension(:):: ws_asc_dz
 real(kind=kind_phys),allocatable,dimension(:):: ws_asc_zoentr
 real(kind=kind_phys),allocatable,dimension(:):: ws_asc_zdpmean
 real(kind=kind_phys),allocatable,dimension(:):: ws_asc_zph
 real(kind=kind_phys),allocatable,dimension(:):: ws_asc_zdmfen
 real(kind=kind_phys),allocatable,dimension(:):: ws_asc_zdmfde
 real(kind=kind_phys),allocatable,dimension(:):: ws_asc_zmfuu
 real(kind=kind_phys),allocatable,dimension(:):: ws_asc_zmfuv
 real(kind=kind_phys),allocatable,dimension(:):: ws_asc_zpbase
 real(kind=kind_phys),allocatable,dimension(:):: ws_asc_zqold
 real(kind=kind_phys),allocatable,dimension(:):: ws_asc_zluold
 real(kind=kind_phys),allocatable,dimension(:):: ws_asc_zprecip
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_asc_zlrain
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_asc_zbuo
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_asc_kup
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_asc_zodetr
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_asc_pdmfen
 logical,allocatable,dimension(:):: ws_typ_lldcum
 logical,allocatable,dimension(:):: ws_typ_loflag
 logical,allocatable,dimension(:):: ws_typ_deepflag
 logical,allocatable,dimension(:):: ws_typ_resetflag
 integer,allocatable,dimension(:):: ws_typ_kctop
 integer,allocatable,dimension(:):: ws_typ_kcbot
 integer,allocatable,dimension(:):: ws_typ_zcbase
 integer,allocatable,dimension(:):: ws_typ_itoppacel
 integer,allocatable,dimension(:,:):: ws_typ_klab
 real(kind=kind_phys),allocatable,dimension(:):: ws_typ_eta
 real(kind=kind_phys),allocatable,dimension(:):: ws_typ_dz
 real(kind=kind_phys),allocatable,dimension(:):: ws_typ_coef
 real(kind=kind_phys),allocatable,dimension(:):: ws_typ_zqold
 real(kind=kind_phys),allocatable,dimension(:):: ws_typ_zph
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_typ_dh
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_typ_dhen
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_typ_kup
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_typ_vptu
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_typ_vten
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_typ_ptu
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_typ_pqu
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_typ_plu
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_typ_zbuo
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_typ_abuoy
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_typ_plude
 logical,allocatable,dimension(:):: ws_ini_loflag
 real(kind=kind_phys),allocatable,dimension(:):: ws_ini_zph
 real(kind=kind_phys),allocatable,dimension(:):: ws_ini_zwmax
 logical,allocatable,dimension(:):: ws_mst_loddraf
 logical,allocatable,dimension(:):: ws_mst_llo2
 integer,allocatable,dimension(:):: ws_mst_kdpl
 integer,allocatable,dimension(:):: ws_mst_idtop
 integer,allocatable,dimension(:):: ws_mst_ictop0
 integer,allocatable,dimension(:):: ws_mst_ilwmin
 integer,allocatable,dimension(:,:):: ws_mst_ilab
 real(kind=kind_phys),allocatable,dimension(:):: ws_mst_zmfs
 real(kind=kind_phys),allocatable,dimension(:):: ws_mst_zsfl
 real(kind=kind_phys),allocatable,dimension(:):: ws_mst_zcape
 real(kind=kind_phys),allocatable,dimension(:):: ws_mst_zcape1
 real(kind=kind_phys),allocatable,dimension(:):: ws_mst_zcape2
 real(kind=kind_phys),allocatable,dimension(:):: ws_mst_ztauc
 real(kind=kind_phys),allocatable,dimension(:):: ws_mst_ztaubl
 real(kind=kind_phys),allocatable,dimension(:):: ws_mst_zheat
 real(kind=kind_phys),allocatable,dimension(:):: ws_mst_wup
 real(kind=kind_phys),allocatable,dimension(:):: ws_mst_zdqcv
 real(kind=kind_phys),allocatable,dimension(:):: ws_mst_wbase
 real(kind=kind_phys),allocatable,dimension(:):: ws_mst_zmfuub
 real(kind=kind_phys),allocatable,dimension(:):: ws_mst_upbl
 real(kind=kind_phys),allocatable,dimension(:):: ws_mst_zhcbase
 real(kind=kind_phys),allocatable,dimension(:):: ws_mst_zmfub
 real(kind=kind_phys),allocatable,dimension(:):: ws_mst_zmfub1
 real(kind=kind_phys),allocatable,dimension(:):: ws_mst_zdhpbl
 real(kind=kind_phys),allocatable,dimension(:):: ws_mst_zmfuvb
 real(kind=kind_phys),allocatable,dimension(:):: ws_mst_zsum12
 real(kind=kind_phys),allocatable,dimension(:):: ws_mst_zsum22
 real(kind=kind_phys),allocatable,dimension(:):: ws_mst_zrfl
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_mst_pmfude_rate
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_mst_pmfdde_rate
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_mst_zdpmel
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_mst_zmfuus
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_mst_zmfdus
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_mst_zuv2
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_mst_ztenu
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_mst_ztenv
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_mst_ztenh
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_mst_zqenh
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_mst_zqsenh
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_mst_ztd
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_mst_zqd
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_mst_zmfus
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_mst_zmfds
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_mst_zmfuq
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_mst_zmfdq
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_mst_zdmfup
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_mst_zdmfdp
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_mst_zmful
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_mst_zuu
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_mst_zvu
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_mst_zud
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_mst_zvd
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_mst_zlglac
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_mst_pmflxr
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_mst_pmflxs
 logical,allocatable,dimension(:):: ws_run_locum
 integer,allocatable,dimension(:):: ws_run_icbot
 integer,allocatable,dimension(:):: ws_run_ictop
 integer,allocatable,dimension(:):: ws_run_ktype
 real(kind=kind_phys),allocatable,dimension(:):: ws_run_pqhfl
 real(kind=kind_phys),allocatable,dimension(:):: ws_run_prsfc
 real(kind=kind_phys),allocatable,dimension(:):: ws_run_pssfc
 real(kind=kind_phys),allocatable,dimension(:):: ws_run_phhfl
 real(kind=kind_phys),allocatable,dimension(:):: ws_run_zrain
 real(kind=kind_phys),allocatable,dimension(:):: ws_run_scale_fac
 real(kind=kind_phys),allocatable,dimension(:):: ws_run_scale_fac2
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_run_pum1
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_run_pvm1
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_run_ztt
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_run_ptte
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_run_pqte
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_run_pvom
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_run_pvol
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_run_pverv
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_run_pgeo
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_run_zqq
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_run_pcte
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_run_ztp1
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_run_zqp1
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_run_ztu
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_run_zqu
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_run_zlu
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_run_zlude
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_run_zmfu
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_run_zmfd
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_run_zqsat
 real(kind=kind_phys),allocatable,dimension(:,:):: ws_run_pgeoh
 !$acc declare create(ws_ent_zentr,ws_duv_zdudt,ws_duv_zdvdt,ws_duv_zdp,ws_duv_zuen)
 !$acc declare create(ws_duv_zven,ws_duv_zmfuu,ws_duv_zmfdu,ws_duv_zmfuv,ws_duv_zmfdv)
 !$acc declare create(ws_dtq_zdtdt,ws_dtq_zdqdt,ws_dtq_zdp,ws_flx_idbas,ws_flx_rhevap)
 !$acc declare create(ws_ddr_llo2,ws_ddr_itopde,ws_ddr_zdmfen,ws_ddr_zdmfde,ws_ddr_zcond)
 !$acc declare create(ws_ddr_zoentr,ws_ddr_zbuoy,ws_ddr_zph,ws_dlf_llo2,ws_dlf_ikhsmin)
 !$acc declare create(ws_dlf_zcond,ws_dlf_zph,ws_dlf_zhsmin,ws_dlf_ztenwb,ws_dlf_zqenwb)
 !$acc declare create(ws_asc_loflag,ws_asc_llo1,ws_asc_jlx,ws_asc_eta,ws_asc_dz)
 !$acc declare create(ws_asc_zoentr,ws_asc_zdpmean,ws_asc_zph,ws_asc_zdmfen,ws_asc_zdmfde)
 !$acc declare create(ws_asc_zmfuu,ws_asc_zmfuv,ws_asc_zpbase,ws_asc_zqold,ws_asc_zluold)
 !$acc declare create(ws_asc_zprecip,ws_asc_zlrain,ws_asc_zbuo,ws_asc_kup,ws_asc_zodetr)
 !$acc declare create(ws_asc_pdmfen,ws_typ_lldcum,ws_typ_loflag,ws_typ_deepflag,ws_typ_resetflag)
 !$acc declare create(ws_typ_kctop,ws_typ_kcbot,ws_typ_zcbase,ws_typ_itoppacel,ws_typ_klab)
 !$acc declare create(ws_typ_eta,ws_typ_dz,ws_typ_coef,ws_typ_zqold,ws_typ_zph)
 !$acc declare create(ws_typ_dh,ws_typ_dhen,ws_typ_kup,ws_typ_vptu,ws_typ_vten)
 !$acc declare create(ws_typ_ptu,ws_typ_pqu,ws_typ_plu,ws_typ_zbuo,ws_typ_abuoy)
 !$acc declare create(ws_typ_plude,ws_ini_loflag,ws_ini_zph,ws_ini_zwmax,ws_mst_loddraf)
 !$acc declare create(ws_mst_llo2,ws_mst_kdpl,ws_mst_idtop,ws_mst_ictop0,ws_mst_ilwmin)
 !$acc declare create(ws_mst_ilab,ws_mst_zmfs,ws_mst_zsfl,ws_mst_zcape,ws_mst_zcape1)
 !$acc declare create(ws_mst_zcape2,ws_mst_ztauc,ws_mst_ztaubl,ws_mst_zheat,ws_mst_wup)
 !$acc declare create(ws_mst_zdqcv,ws_mst_wbase,ws_mst_zmfuub,ws_mst_upbl,ws_mst_zhcbase)
 !$acc declare create(ws_mst_zmfub,ws_mst_zmfub1,ws_mst_zdhpbl,ws_mst_zmfuvb,ws_mst_zsum12)
 !$acc declare create(ws_mst_zsum22,ws_mst_zrfl,ws_mst_pmfude_rate,ws_mst_pmfdde_rate,ws_mst_zdpmel)
 !$acc declare create(ws_mst_zmfuus,ws_mst_zmfdus,ws_mst_zuv2,ws_mst_ztenu,ws_mst_ztenv)
 !$acc declare create(ws_mst_ztenh,ws_mst_zqenh,ws_mst_zqsenh,ws_mst_ztd,ws_mst_zqd)
 !$acc declare create(ws_mst_zmfus,ws_mst_zmfds,ws_mst_zmfuq,ws_mst_zmfdq,ws_mst_zdmfup)
 !$acc declare create(ws_mst_zdmfdp,ws_mst_zmful,ws_mst_zuu,ws_mst_zvu,ws_mst_zud)
 !$acc declare create(ws_mst_zvd,ws_mst_zlglac,ws_mst_pmflxr,ws_mst_pmflxs,ws_run_locum)
 !$acc declare create(ws_run_icbot,ws_run_ictop,ws_run_ktype,ws_run_pqhfl,ws_run_prsfc)
 !$acc declare create(ws_run_pssfc,ws_run_phhfl,ws_run_zrain,ws_run_scale_fac,ws_run_scale_fac2)
 !$acc declare create(ws_run_pum1,ws_run_pvm1,ws_run_ztt,ws_run_ptte,ws_run_pqte)
 !$acc declare create(ws_run_pvom,ws_run_pvol,ws_run_pverv,ws_run_pgeo,ws_run_zqq)
 !$acc declare create(ws_run_pcte,ws_run_ztp1,ws_run_zqp1,ws_run_ztu,ws_run_zqu)
 !$acc declare create(ws_run_zlu,ws_run_zlude,ws_run_zmfu,ws_run_zmfd,ws_run_zqsat)
 !$acc declare create(ws_run_pgeoh)

 contains

 subroutine cu_ntiedtke_ws_ensure(ncol,nlev)
 !! Makes sure the workspace has ncol columns and nlev levels.
 integer,intent(in):: ncol,nlev
 if (allocated(ws_duv_zdudt)) then
    if (size(ws_duv_zdudt,1) == ncol .and. size(ws_duv_zdudt,2) == nlev) return
    deallocate(ws_ent_zentr,ws_duv_zdudt,ws_duv_zdvdt,ws_duv_zdp,ws_duv_zuen,ws_duv_zven)
    deallocate(ws_duv_zmfuu,ws_duv_zmfdu,ws_duv_zmfuv,ws_duv_zmfdv,ws_dtq_zdtdt,ws_dtq_zdqdt)
    deallocate(ws_dtq_zdp,ws_flx_idbas,ws_flx_rhevap,ws_ddr_llo2,ws_ddr_itopde,ws_ddr_zdmfen)
    deallocate(ws_ddr_zdmfde,ws_ddr_zcond,ws_ddr_zoentr,ws_ddr_zbuoy,ws_ddr_zph,ws_dlf_llo2)
    deallocate(ws_dlf_ikhsmin,ws_dlf_zcond,ws_dlf_zph,ws_dlf_zhsmin,ws_dlf_ztenwb,ws_dlf_zqenwb)
    deallocate(ws_asc_loflag,ws_asc_llo1,ws_asc_jlx,ws_asc_eta,ws_asc_dz,ws_asc_zoentr)
    deallocate(ws_asc_zdpmean,ws_asc_zph,ws_asc_zdmfen,ws_asc_zdmfde,ws_asc_zmfuu,ws_asc_zmfuv)
    deallocate(ws_asc_zpbase,ws_asc_zqold,ws_asc_zluold,ws_asc_zprecip,ws_asc_zlrain,ws_asc_zbuo)
    deallocate(ws_asc_kup,ws_asc_zodetr,ws_asc_pdmfen,ws_typ_lldcum,ws_typ_loflag,ws_typ_deepflag)
    deallocate(ws_typ_resetflag,ws_typ_kctop,ws_typ_kcbot,ws_typ_zcbase,ws_typ_itoppacel,ws_typ_klab)
    deallocate(ws_typ_eta,ws_typ_dz,ws_typ_coef,ws_typ_zqold,ws_typ_zph,ws_typ_dh)
    deallocate(ws_typ_dhen,ws_typ_kup,ws_typ_vptu,ws_typ_vten,ws_typ_ptu,ws_typ_pqu)
    deallocate(ws_typ_plu,ws_typ_zbuo,ws_typ_abuoy,ws_typ_plude,ws_ini_loflag,ws_ini_zph)
    deallocate(ws_ini_zwmax,ws_mst_loddraf,ws_mst_llo2,ws_mst_kdpl,ws_mst_idtop,ws_mst_ictop0)
    deallocate(ws_mst_ilwmin,ws_mst_ilab,ws_mst_zmfs,ws_mst_zsfl,ws_mst_zcape,ws_mst_zcape1)
    deallocate(ws_mst_zcape2,ws_mst_ztauc,ws_mst_ztaubl,ws_mst_zheat,ws_mst_wup,ws_mst_zdqcv)
    deallocate(ws_mst_wbase,ws_mst_zmfuub,ws_mst_upbl,ws_mst_zhcbase,ws_mst_zmfub,ws_mst_zmfub1)
    deallocate(ws_mst_zdhpbl,ws_mst_zmfuvb,ws_mst_zsum12,ws_mst_zsum22,ws_mst_zrfl,ws_mst_pmfude_rate)
    deallocate(ws_mst_pmfdde_rate,ws_mst_zdpmel,ws_mst_zmfuus,ws_mst_zmfdus,ws_mst_zuv2,ws_mst_ztenu)
    deallocate(ws_mst_ztenv,ws_mst_ztenh,ws_mst_zqenh,ws_mst_zqsenh,ws_mst_ztd,ws_mst_zqd)
    deallocate(ws_mst_zmfus,ws_mst_zmfds,ws_mst_zmfuq,ws_mst_zmfdq,ws_mst_zdmfup,ws_mst_zdmfdp)
    deallocate(ws_mst_zmful,ws_mst_zuu,ws_mst_zvu,ws_mst_zud,ws_mst_zvd,ws_mst_zlglac)
    deallocate(ws_mst_pmflxr,ws_mst_pmflxs,ws_run_locum,ws_run_icbot,ws_run_ictop,ws_run_ktype)
    deallocate(ws_run_pqhfl,ws_run_prsfc,ws_run_pssfc,ws_run_phhfl,ws_run_zrain,ws_run_scale_fac)
    deallocate(ws_run_scale_fac2,ws_run_pum1,ws_run_pvm1,ws_run_ztt,ws_run_ptte,ws_run_pqte)
    deallocate(ws_run_pvom,ws_run_pvol,ws_run_pverv,ws_run_pgeo,ws_run_zqq,ws_run_pcte)
    deallocate(ws_run_ztp1,ws_run_zqp1,ws_run_ztu,ws_run_zqu,ws_run_zlu,ws_run_zlude)
    deallocate(ws_run_zmfu,ws_run_zmfd,ws_run_zqsat,ws_run_pgeoh)
 endif
 allocate(ws_ent_zentr(ncol))
 allocate(ws_duv_zdudt(ncol,nlev))
 allocate(ws_duv_zdvdt(ncol,nlev))
 allocate(ws_duv_zdp(ncol,nlev))
 allocate(ws_duv_zuen(ncol,nlev))
 allocate(ws_duv_zven(ncol,nlev))
 allocate(ws_duv_zmfuu(ncol,nlev))
 allocate(ws_duv_zmfdu(ncol,nlev))
 allocate(ws_duv_zmfuv(ncol,nlev))
 allocate(ws_duv_zmfdv(ncol,nlev))
 allocate(ws_dtq_zdtdt(ncol,nlev))
 allocate(ws_dtq_zdqdt(ncol,nlev))
 allocate(ws_dtq_zdp(ncol,nlev))
 allocate(ws_flx_idbas(ncol))
 allocate(ws_flx_rhevap(ncol))
 allocate(ws_ddr_llo2(ncol))
 allocate(ws_ddr_itopde(ncol))
 allocate(ws_ddr_zdmfen(ncol))
 allocate(ws_ddr_zdmfde(ncol))
 allocate(ws_ddr_zcond(ncol))
 allocate(ws_ddr_zoentr(ncol))
 allocate(ws_ddr_zbuoy(ncol))
 allocate(ws_ddr_zph(ncol))
 allocate(ws_dlf_llo2(ncol))
 allocate(ws_dlf_ikhsmin(ncol))
 allocate(ws_dlf_zcond(ncol))
 allocate(ws_dlf_zph(ncol))
 allocate(ws_dlf_zhsmin(ncol))
 allocate(ws_dlf_ztenwb(ncol,nlev))
 allocate(ws_dlf_zqenwb(ncol,nlev))
 allocate(ws_asc_loflag(ncol))
 allocate(ws_asc_llo1(ncol))
 allocate(ws_asc_jlx(ncol))
 allocate(ws_asc_eta(ncol))
 allocate(ws_asc_dz(ncol))
 allocate(ws_asc_zoentr(ncol))
 allocate(ws_asc_zdpmean(ncol))
 allocate(ws_asc_zph(ncol))
 allocate(ws_asc_zdmfen(ncol))
 allocate(ws_asc_zdmfde(ncol))
 allocate(ws_asc_zmfuu(ncol))
 allocate(ws_asc_zmfuv(ncol))
 allocate(ws_asc_zpbase(ncol))
 allocate(ws_asc_zqold(ncol))
 allocate(ws_asc_zluold(ncol))
 allocate(ws_asc_zprecip(ncol))
 allocate(ws_asc_zlrain(ncol,nlev))
 allocate(ws_asc_zbuo(ncol,nlev))
 allocate(ws_asc_kup(ncol,nlev))
 allocate(ws_asc_zodetr(ncol,nlev))
 allocate(ws_asc_pdmfen(ncol,nlev))
 allocate(ws_typ_lldcum(ncol))
 allocate(ws_typ_loflag(ncol))
 allocate(ws_typ_deepflag(ncol))
 allocate(ws_typ_resetflag(ncol))
 allocate(ws_typ_kctop(ncol))
 allocate(ws_typ_kcbot(ncol))
 allocate(ws_typ_zcbase(ncol))
 allocate(ws_typ_itoppacel(ncol))
 allocate(ws_typ_klab(ncol,nlev))
 allocate(ws_typ_eta(ncol))
 allocate(ws_typ_dz(ncol))
 allocate(ws_typ_coef(ncol))
 allocate(ws_typ_zqold(ncol))
 allocate(ws_typ_zph(ncol))
 allocate(ws_typ_dh(ncol,nlev))
 allocate(ws_typ_dhen(ncol,nlev))
 allocate(ws_typ_kup(ncol,nlev))
 allocate(ws_typ_vptu(ncol,nlev))
 allocate(ws_typ_vten(ncol,nlev))
 allocate(ws_typ_ptu(ncol,nlev))
 allocate(ws_typ_pqu(ncol,nlev))
 allocate(ws_typ_plu(ncol,nlev))
 allocate(ws_typ_zbuo(ncol,nlev))
 allocate(ws_typ_abuoy(ncol,nlev))
 allocate(ws_typ_plude(ncol,nlev))
 allocate(ws_ini_loflag(ncol))
 allocate(ws_ini_zph(ncol))
 allocate(ws_ini_zwmax(ncol))
 allocate(ws_mst_loddraf(ncol))
 allocate(ws_mst_llo2(ncol))
 allocate(ws_mst_kdpl(ncol))
 allocate(ws_mst_idtop(ncol))
 allocate(ws_mst_ictop0(ncol))
 allocate(ws_mst_ilwmin(ncol))
 allocate(ws_mst_ilab(ncol,nlev))
 allocate(ws_mst_zmfs(ncol))
 allocate(ws_mst_zsfl(ncol))
 allocate(ws_mst_zcape(ncol))
 allocate(ws_mst_zcape1(ncol))
 allocate(ws_mst_zcape2(ncol))
 allocate(ws_mst_ztauc(ncol))
 allocate(ws_mst_ztaubl(ncol))
 allocate(ws_mst_zheat(ncol))
 allocate(ws_mst_wup(ncol))
 allocate(ws_mst_zdqcv(ncol))
 allocate(ws_mst_wbase(ncol))
 allocate(ws_mst_zmfuub(ncol))
 allocate(ws_mst_upbl(ncol))
 allocate(ws_mst_zhcbase(ncol))
 allocate(ws_mst_zmfub(ncol))
 allocate(ws_mst_zmfub1(ncol))
 allocate(ws_mst_zdhpbl(ncol))
 allocate(ws_mst_zmfuvb(ncol))
 allocate(ws_mst_zsum12(ncol))
 allocate(ws_mst_zsum22(ncol))
 allocate(ws_mst_zrfl(ncol))
 allocate(ws_mst_pmfude_rate(ncol,nlev))
 allocate(ws_mst_pmfdde_rate(ncol,nlev))
 allocate(ws_mst_zdpmel(ncol,nlev))
 allocate(ws_mst_zmfuus(ncol,nlev))
 allocate(ws_mst_zmfdus(ncol,nlev))
 allocate(ws_mst_zuv2(ncol,nlev))
 allocate(ws_mst_ztenu(ncol,nlev))
 allocate(ws_mst_ztenv(ncol,nlev))
 allocate(ws_mst_ztenh(ncol,nlev))
 allocate(ws_mst_zqenh(ncol,nlev))
 allocate(ws_mst_zqsenh(ncol,nlev))
 allocate(ws_mst_ztd(ncol,nlev))
 allocate(ws_mst_zqd(ncol,nlev))
 allocate(ws_mst_zmfus(ncol,nlev))
 allocate(ws_mst_zmfds(ncol,nlev))
 allocate(ws_mst_zmfuq(ncol,nlev))
 allocate(ws_mst_zmfdq(ncol,nlev))
 allocate(ws_mst_zdmfup(ncol,nlev))
 allocate(ws_mst_zdmfdp(ncol,nlev))
 allocate(ws_mst_zmful(ncol,nlev))
 allocate(ws_mst_zuu(ncol,nlev))
 allocate(ws_mst_zvu(ncol,nlev))
 allocate(ws_mst_zud(ncol,nlev))
 allocate(ws_mst_zvd(ncol,nlev))
 allocate(ws_mst_zlglac(ncol,nlev))
 allocate(ws_mst_pmflxr(ncol,nlev+1))
 allocate(ws_mst_pmflxs(ncol,nlev+1))
 allocate(ws_run_locum(ncol))
 allocate(ws_run_icbot(ncol))
 allocate(ws_run_ictop(ncol))
 allocate(ws_run_ktype(ncol))
 allocate(ws_run_pqhfl(ncol))
 allocate(ws_run_prsfc(ncol))
 allocate(ws_run_pssfc(ncol))
 allocate(ws_run_phhfl(ncol))
 allocate(ws_run_zrain(ncol))
 allocate(ws_run_scale_fac(ncol))
 allocate(ws_run_scale_fac2(ncol))
 allocate(ws_run_pum1(ncol,nlev))
 allocate(ws_run_pvm1(ncol,nlev))
 allocate(ws_run_ztt(ncol,nlev))
 allocate(ws_run_ptte(ncol,nlev))
 allocate(ws_run_pqte(ncol,nlev))
 allocate(ws_run_pvom(ncol,nlev))
 allocate(ws_run_pvol(ncol,nlev))
 allocate(ws_run_pverv(ncol,nlev))
 allocate(ws_run_pgeo(ncol,nlev))
 allocate(ws_run_zqq(ncol,nlev))
 allocate(ws_run_pcte(ncol,nlev))
 allocate(ws_run_ztp1(ncol,nlev))
 allocate(ws_run_zqp1(ncol,nlev))
 allocate(ws_run_ztu(ncol,nlev))
 allocate(ws_run_zqu(ncol,nlev))
 allocate(ws_run_zlu(ncol,nlev))
 allocate(ws_run_zlude(ncol,nlev))
 allocate(ws_run_zmfu(ncol,nlev))
 allocate(ws_run_zmfd(ncol,nlev))
 allocate(ws_run_zqsat(ncol,nlev))
 allocate(ws_run_pgeoh(ncol,nlev+1))
 end subroutine cu_ntiedtke_ws_ensure

 end module cu_ntiedtke_workspace
!=================================================================================================================

 module cu_ntiedtke
 use ccpp_kind_types,only: kind_phys
 use cu_ntiedtke_common
 use cu_ntiedtke_workspace


 implicit none
 private
 public:: cu_ntiedtke_run,     &
          cu_ntiedtke_init,    &
          cu_ntiedtke_finalize


 contains


!=================================================================================================================
!>\section arg_table_cu_ntiedtke_init
!!\html\include cu_ntiedtke_init.html
!!
 subroutine cu_ntiedtke_init(con_cp,con_rd,con_rv,con_xlv,con_xls,con_xlf,con_grav,errmsg,errflg)
!=================================================================================================================

!input arguments:
 real(kind=kind_phys),intent(in):: &
    con_cp,  &
    con_rd,  &
    con_rv,  &
    con_xlv, &
    con_xls, &
    con_xlf, &
    con_grav

!--- output arguments:
 character(len=*),intent(out):: errmsg
 integer,intent(out):: errflg

!-----------------------------------------------------------------------------------------------------------------

 alf = con_xlf
 als = con_xls
 alv = con_xlv
 cpd = con_cp
 g   = con_grav
 rd  = con_rd
 rv  = con_rv

 rcpd    = 1.0/con_cp
 c2es    = c1es*con_rd/con_rv
 c5les   = c3les*(tmelt-c4les)
 c5ies   = c3ies*(tmelt-c4ies)
 r5alvcp = c5les*con_xlv*rcpd
 r5alscp = c5ies*con_xls*rcpd
 ralvdcp = con_xlv*rcpd
 ralsdcp = con_xls*rcpd
 ralfdcp = con_xlf*rcpd
 vtmpc1  = con_rv/con_rd-1.0
 zrg     = 1.0/con_grav
 !$acc update device(alf,als,alv,cpd,g,rd,rv,rcpd,c2es)
 !$acc update device(c5les,c5ies,r5alvcp,r5alscp,ralvdcp,ralsdcp,ralfdcp,vtmpc1,zrg)

 errmsg = 'cu_ntiedtke_init OK'
 errflg = 0

 end subroutine cu_ntiedtke_init

!=================================================================================================================
!>\section arg_table_cu_ntiedtke_finalize
!!\html\include cu_ntiedtke_finalize.html
!!
 subroutine cu_ntiedtke_finalize(errmsg,errflg)
!=================================================================================================================

!--- output arguments:
 character(len=*),intent(out):: errmsg
 integer,intent(out):: errflg

!-----------------------------------------------------------------------------------------------------------------

 errmsg = 'cu_ntiedtke_finalize OK'
 errflg = 0

 end subroutine cu_ntiedtke_finalize

!=================================================================================================================
!>\section arg_table_cu_ntiedtke_run
!!\html\include cu_ntiedtke_run.html
!!
!     level 1 subroutine 'cu_ntiedkte_run'
      subroutine cu_ntiedtke_run(pu,pv,pt,pqv,pqc,pqi,pqvf,ptf,poz,pzz,pomg, &
     &         pap,paph,evap,hfx,zprecc,lndj,lq,km,km1,dt,dx,errmsg,errflg)
!=================================================================================================================
!     this is the interface between the model and the mass flux convection module
!     m.tiedtke      e.c.m.w.f.      1989
!     j.morcrette                    1992
!--------------------------------------------
!     modifications
!     C. zhang & Yuqing Wang         2011-2017
!
!     modified from IPRC IRAM - yuqing wang, university of hawaii (ICTP REGCM4.4).
!
!     The current version is stable.  There are many updates to the old Tiedtke scheme (cu_physics=6)
!     update notes:
!     the new Tiedtke scheme is similar to the Tiedtke scheme used in REGCM4 and ECMWF cy40r1.
!     the major differences to the old Tiedtke (cu_physics=6) scheme are,
!        (a) New trigger functions for deep and shallow convections (Jakob and Siebesma 2003;
!            Bechtold et al. 2004, 2008, 2014).
!        (b) Non-equilibrium situations are considered in the closure for deep convection
!            (Bechtold et al. 2014).
!        (c) New convection time scale for the deep convection closure (Bechtold et al. 2008).
!        (d) New entrainment and detrainment rates for all convection types (Bechtold et al. 2008).
!        (e) New formula for the conversion from cloud water/ice to rain/snow (Sundqvist 1978).
!        (f) Different way to include cloud scale pressure gradients (Gregory et al. 1997;
!            Wu and Yanai 1994)
!
!     other reference: tiedtke (1989, mwr, 117, 1779-1800)
!                      IFS documentation - cy33r1, cy37r2, cy38r1, cy40r1
!
!     Note for climate simulation of Tropical Cyclones
!     This version of Tiedtke scheme was tested with YSU PBL scheme, RRTMG radation
!     schemes, and WSM6 microphysics schemes, at horizontal resolution around 20 km
!     Set: momtrans = 2.
!     pgcoef   = 0.7 to 1.0 is good depends on the basin
!     nonequil = .false.

!     Note for the diurnal simulation of precipitaton
!     When nonequil = .true., the CAPE is relaxed toward to a value from PBL
!     It can improve the diurnal precipitation over land.

!--- input arguments:
      integer,intent(in):: lq,km,km1
      integer,intent(in),dimension(:),contiguous:: lndj

      real(kind=kind_phys),intent(in):: dt
      real(kind=kind_phys),intent(in),dimension(:),contiguous:: dx
      real(kind=kind_phys),intent(in),dimension(:):: evap,hfx
      real(kind=kind_phys),intent(in),dimension(:,:):: pqvf,ptf
      real(kind=kind_phys),intent(in),dimension(:,:):: poz,pomg
      real(kind=kind_phys),intent(in),dimension(:,:),contiguous:: pap
      real(kind=kind_phys),intent(in),dimension(:,:):: pzz
      real(kind=kind_phys),intent(in),dimension(:,:),contiguous:: paph

!--- inout arguments:
      real(kind=kind_phys),intent(inout),dimension(:):: zprecc
      real(kind=kind_phys),intent(inout),dimension(:,:):: pu,pv,pt,pqv,pqc,pqi

!--- output arguments:
      character(len=*),intent(out):: errmsg
      integer,intent(out):: errflg

!--- local variables and arrays:
      integer:: i,j,k
      integer:: ib,nblk,jst,jen

      real(kind=kind_phys):: ztmst,fliq,fice,ztc,zalf,tt
      real(kind=kind_phys):: ztpp1,zew,zqs,zcor
      real(kind=kind_phys):: dxref



!-----------------------------------------------------------------------------------------------------------------
!
      call cu_ntiedtke_ws_ensure(lq,km)

      ztmst=dt
!
!  set scale-dependency factor when dx is < 15 km
!
      dxref = 15000.

! Column blocks (gpu-port-mmm-ntiedtke): on the CPU one block of all columns, as before; on the
! GPU one column per thread (jst = jen), cumastrn and its callees are acc routine seq and their
! work arrays the persistent workspace (cu_ntiedtke_workspace).
#ifdef _OPENACC
      nblk = lq
#else
      nblk = 1
#endif
      !$acc parallel loop gang vector default(present) &
      !$acc   private(jst,jen,j,k,tt,zew,zqs,zcor,fliq,fice)
      do ib = 1, nblk
#ifdef _OPENACC
      jst = ib
      jen = ib
#else
      jst = 1
      jen = lq
#endif
         do j=jst,jen
         if (dx(j).lt.dxref) then
             ws_run_scale_fac(j) = (1.06133+log(dxref/dx(j)))**3
             ws_run_scale_fac2(j) = ws_run_scale_fac(j)**0.5
         else
             ws_run_scale_fac(j) = 1.+1.33e-5*dx(j)
             ws_run_scale_fac2(j) = 1.
         end if
         end do
!
!  masv flux diagnostics.
!
         do j=jst,jen
           ws_run_zrain(j)=0.0
           ws_run_locum(j)=.false.
           ws_run_prsfc(j)=0.0
           ws_run_pssfc(j)=0.0
           ws_run_pqhfl(j)=evap(j)
           ws_run_phhfl(j)=hfx(j)
           ws_run_pgeoh(j,km1)=g*pzz(j,km1)
         end do
!
!     convert model variables for mflux scheme
!
         do k=1,km
           do j=jst,jen
             ws_run_pcte(j,k)=0.0
             ws_run_pvom(j,k)=0.0
             ws_run_pvol(j,k)=0.0
             ws_run_ztp1(j,k)=pt(j,k)
             ws_run_zqp1(j,k)=pqv(j,k)/(1.0+pqv(j,k))
             ws_run_pum1(j,k)=pu(j,k)
             ws_run_pvm1(j,k)=pv(j,k)
             ws_run_pverv(j,k)=pomg(j,k)
             ws_run_pgeo(j,k)=g*poz(j,k)
             ws_run_pgeoh(j,k)=g*pzz(j,k)
             tt=ws_run_ztp1(j,k)
             zew  = foeewm(tt)
             zqs  = zew/pap(j,k)
             zqs  = min(0.5_kind_phys,zqs)
             zcor = 1./(1.-vtmpc1*zqs)
             ws_run_zqsat(j,k)=zqs*zcor
             ws_run_pqte(j,k)=pqvf(j,k)
             ws_run_zqq(j,k) =ws_run_pqte(j,k)
             ws_run_ptte(j,k)=ptf(j,k)
             ws_run_ztt(j,k) =ws_run_ptte(j,k)
           end do
         end do
!
!-----------------------------------------------------------------------
!*    2.     call 'cumastrn'(master-routine for cumulus parameterization)
!
         call cumastrn        &
     &    (lq, jst, jen,       km,       km1,      km-1,    ws_run_ztp1,  &
     &     ws_run_zqp1,     ws_run_pum1,     ws_run_pvm1,     ws_run_pverv,   ws_run_zqsat, &
     &     ws_run_pqhfl,    ztmst,    pap,      paph,    ws_run_pgeo,  &
     &     ws_run_ptte,     ws_run_pqte,     ws_run_pvom,     ws_run_pvol,    ws_run_prsfc, &
     &     ws_run_pssfc,    ws_run_locum,                              &
     &     ws_run_ktype,    ws_run_icbot,    ws_run_ictop,    ws_run_ztu,     ws_run_zqu,   &
     &     ws_run_zlu,      ws_run_zlude,    ws_run_zmfu,     ws_run_zmfd,    ws_run_zrain, &
     &     ws_run_pcte,     ws_run_phhfl,    lndj,     ws_run_pgeoh,   dx,    &
     &     ws_run_scale_fac, ws_run_scale_fac2)
!
!     to include the cloud water and cloud ice detrained from convection
!
         do k=1,km
         do j=jst,jen
         if(ws_run_pcte(j,k).gt.0.) then
           fliq=foealfa(ws_run_ztp1(j,k))
           fice=1.0-fliq
           pqc(j,k)=pqc(j,k)+fliq*ws_run_pcte(j,k)*ztmst
           pqi(j,k)=pqi(j,k)+fice*ws_run_pcte(j,k)*ztmst
         endif
         end do
         end do
!
         do k=1,km
           do j=jst,jen
             pt(j,k)=  ws_run_ztp1(j,k)+(ws_run_ptte(j,k)-ws_run_ztt(j,k))*ztmst
             ws_run_zqp1(j,k)=ws_run_zqp1(j,k)+(ws_run_pqte(j,k)-ws_run_zqq(j,k))*ztmst
             pqv(j,k)=ws_run_zqp1(j,k)/(1.0-ws_run_zqp1(j,k))
           end do
         end do

         do j=jst,jen
           zprecc(j)=max(0.0_kind_phys,(ws_run_prsfc(j)+ws_run_pssfc(j))*ztmst)
         end do

         if (lmfdudv) then
           do k=1,km
             do j=jst,jen
               pu(j,k)=pu(j,k)+ws_run_pvom(j,k)*ztmst
               pv(j,k)=pv(j,k)+ws_run_pvol(j,k)*ztmst
             end do
           end do
         endif
!
      end do

      errmsg = 'cu_ntiedtke_run OK'
      errflg = 0
!
      return
      end subroutine cu_ntiedtke_run

!#############################################################
!
!             level 2 subroutines
!
!#############################################################
!***********************************************************
!           subroutine cumastrn
!***********************************************************
      subroutine cumastrn  &
     &    (klon, jst, jen,     klev,     klevp1,   klevm1,   pten,  &
     &     pqen,     puen,     pven,     pverv,    pqsen, &
     &     pqhfl,    ztmst,    pap,      paph,     pgeo,  &
     &     ptte,     pqte,     pvom,     pvol,     prsfc, &
     &     pssfc,    ldcum,                               &
     &     ktype,    kcbot,    kctop,    ptu,      pqu,   &
     &     plu,      plude,    pmfu,     pmfd,     prain, &
     &     pcte,     phhfl,    lndj,     zgeoh,    dx,    &
     &     scale_fac,  scale_fac2)
      !$acc routine seq
      implicit none
!
!***cumastrn*  master routine for cumulus massflux-scheme
!     m.tiedtke      e.c.m.w.f.      1986/1987/1989
!     modifications
!     y.wang         i.p.r.c         2001
!     c.zhang                        2012
!***purpose
!   -------
!          this routine computes the physical tendencies of the
!     prognostic variables t,q,u and v due to convective processes.
!     processes considered are: convective fluxes, formation of
!     precipitation, evaporation of falling rain below cloud base,
!     saturated cumulus downdrafts.
!***method
!   ------
!     parameterization is done using a massflux-scheme.
!        (1) define constants and parameters
!        (2) specify values (t,q,qs...) at half levels and
!            initialize updraft- and downdraft-values in 'cuinin'
!        (3) calculate cloud base in 'cutypen', calculate cloud types in cutypen,
!            and specify cloud base massflux
!        (4) do cloud ascent in 'cuascn' in absence of downdrafts
!        (5) do downdraft calculations:
!              (a) determine values at lfs in 'cudlfsn'
!              (b) determine moist descent in 'cuddrafn'
!              (c) recalculate cloud base massflux considering the
!                  effect of cu-downdrafts
!        (6) do final adjusments to convective fluxes in 'cuflxn',
!            do evaporation in subcloud layer
!        (7) calculate increments of t and q in 'cudtdqn'
!        (8) calculate increments of u and v in 'cududvn'
!***externals.
!   ----------
!       cuinin:  initializes values at vertical grid used in cu-parametr.
!       cutypen: cloud bypes, 1: deep cumulus 2: shallow cumulus
!       cuascn:  cloud ascent for entraining plume
!       cudlfsn: determines values at lfs for downdrafts
!       cuddrafn:does moist descent for cumulus downdrafts
!       cuflxn:  final adjustments to convective fluxes (also in pbl)
!       cudqdtn: updates tendencies for t and q
!       cududvn: updates tendencies for u and v
!***switches.
!   --------
!          lmfmid=.t.   midlevel convection is switched on
!          lmfdd=.t.    cumulus downdrafts switched on
!          lmfdudv=.t.  cumulus friction switched on
!***
!     model parameters (defined in subroutine cuparam)
!     ------------------------------------------------
!     entrdd     entrainment rate for cumulus downdrafts
!     cmfcmax    maximum massflux value allowed for
!     cmfcmin    minimum massflux value (for safety)
!     cmfdeps    fractional massflux for downdrafts at lfs
!     cprcon     coefficient for conversion from cloud water to rain
!***reference.
!   ----------
!          paper on massflux scheme (tiedtke,1989)
!-----------------------------------------------------------------

!--- input arguments:
      real(kind=kind_phys):: zz_st   ! one store per element (nvfortran device dropped-store bug)
      integer,intent(in):: klev,klon,klevp1,klevm1
      integer,intent(in):: jst,jen   ! column range (gpu-port-mmm-ntiedtke)
      integer,intent(in),dimension(klon):: lndj

      real(kind=kind_phys),intent(in):: ztmst
      real(kind=kind_phys),intent(in),dimension(klon):: dx
      real(kind=kind_phys),intent(in),dimension(klon):: pqhfl,phhfl
      real(kind=kind_phys),intent(in),dimension(klon):: scale_fac,scale_fac2
      real(kind=kind_phys),intent(in),dimension(klon,klev):: pten,pqen,puen,pven,pverv
      real(kind=kind_phys),intent(in),dimension(klon,klev):: pap,pgeo
      real(kind=kind_phys),intent(in),dimension(klon,klevp1):: paph,zgeoh

!--- inout arguments:
      integer,intent(inout),dimension(klon):: ktype,kcbot,kctop
      logical,intent(inout),dimension(klon):: ldcum

      real(kind=kind_phys),intent(inout),dimension(klon):: pqsen
      real(kind=kind_phys),intent(inout),dimension(klon):: prsfc,pssfc,prain
      real(kind=kind_phys),intent(inout),dimension(klon,klev):: pcte,ptte,pqte,pvom,pvol
      real(kind=kind_phys),intent(inout),dimension(klon,klev):: ptu,pqu,plu,plude,pmfu,pmfd

!--- local variables and arrays:
      logical:: llo1

      integer:: jl,jk,ik
      integer:: ikb,ikt,icum,itopm2

      real(kind=kind_phys):: zcons,zcons2,zqumqe,zdqmin,zdh,zmfmax
      real(kind=kind_phys):: zalfaw,zalv,zqalv,zc5ldcp,zc4les,zhsat,zgam,zzz,zhhat
      real(kind=kind_phys):: zpbmpt,zro,zdz,zdp,zeps,zfac,wspeed
      real(kind=kind_phys):: zduten,zdvten,ztdis,pgf_u,pgf_v
      real(kind=kind_phys):: zlon
      real(kind=kind_phys):: ztau,zerate,zderate,zmfa

!-------------------------------------------
!     1.    specify constants and parameters
!-------------------------------------------
      zcons=1./(g*ztmst)
      zcons2=3./(g*ztmst)

!--------------------------------------------------------------
!*    2.    initialize values at vertical grid points in 'cuini'
!--------------------------------------------------------------
      call cuinin &
     &    (klon, jst, jen,     klev,     klevp1,   klevm1,   pten,  &
     &     pqen,     pqsen,    puen,     pven,     pverv, &
     &     pgeo,     paph,     zgeoh,    ws_mst_ztenh,    ws_mst_zqenh, &
     &     ws_mst_zqsenh,   ws_mst_ilwmin,   ptu,      pqu,      ws_mst_ztd,   &
     &     ws_mst_zqd,      ws_mst_zuu,      ws_mst_zvu,      ws_mst_zud,      ws_mst_zvd,   &
     &     pmfu,     pmfd,     ws_mst_zmfus,    ws_mst_zmfds,    ws_mst_zmfuq, &
     &     ws_mst_zmfdq,    ws_mst_zdmfup,   ws_mst_zdmfdp,   ws_mst_zdpmel,   plu,   &
     &     plude,    ws_mst_ilab)

!----------------------------------
!*    3.0   cloud base calculations
!----------------------------------
!*         (a) determine cloud base values in 'cutypen',
!              and the cumulus type 1 or 2
!          -------------------------------------------
       call cutypen &
     &     ( klon, jst, jen,     klev,     klevp1,   klevm1,     pqen, &
     &      ws_mst_ztenh,    ws_mst_zqenh,     ws_mst_zqsenh,    zgeoh,     paph, &
     &      phhfl,    pqhfl,       pgeo,    pqsen,      pap, &
     &       pten,     lndj,        ptu,      pqu,     ws_mst_ilab, &
     &      ldcum,    kcbot,     ws_mst_ictop0,    ktype,    ws_mst_wbase, &
     &        plu,    ws_mst_kdpl)

!*         (b) assign the first guess mass flux at cloud base
!              ------------------------------------------
       do jl=jst,jen
         ws_mst_zdhpbl(jl)=0.0
         ws_mst_upbl(jl) = 0.0
         ws_mst_idtop(jl)=0
       end do

       do jk=2,klev
       do jl=jst,jen
         if(jk.ge.kcbot(jl) .and. ldcum(jl)) then
            ws_mst_zdhpbl(jl)=ws_mst_zdhpbl(jl)+(alv*pqte(jl,jk)+cpd*ptte(jl,jk))&
     &                 *(paph(jl,jk+1)-paph(jl,jk))
            if(lndj(jl) .eq. 0) then
              wspeed = sqrt(puen(jl,jk)**2 + pven(jl,jk)**2)
              ws_mst_upbl(jl) = ws_mst_upbl(jl) + wspeed*(paph(jl,jk+1)-paph(jl,jk))
            end if
         end if
       end do
       end do

      do jl=jst,jen
        if(ldcum(jl)) then
           ikb=kcbot(jl)
           zmfmax = (paph(jl,ikb)-paph(jl,ikb-1))*zcons2
           if(ktype(jl) == 1) then
             ws_mst_zmfub(jl)= 0.1*zmfmax
           else if ( ktype(jl) == 2 ) then
             zqumqe = pqu(jl,ikb) + plu(jl,ikb) - ws_mst_zqenh(jl,ikb)
             zdqmin = max(0.01*ws_mst_zqenh(jl,ikb),1.e-10)
             zdh = cpd*(ptu(jl,ikb)-ws_mst_ztenh(jl,ikb)) + alv*zqumqe
             zdh = g*max(zdh,1.e5*zdqmin)
             if ( ws_mst_zdhpbl(jl) > 0. ) then
               zz_st = ws_mst_zdhpbl(jl)/zdh
               zz_st = min(zz_st,zmfmax)
               ws_mst_zmfub(jl) = zz_st
             else
               ws_mst_zmfub(jl) = 0.1*zmfmax
               ldcum(jl) = .false.
             end if
            end if
        else
           ws_mst_zmfub(jl) = 0.
        end if
      end do
!------------------------------------------------------
!*    4.0   determine cloud ascent for entraining plume
!------------------------------------------------------
!*    (a) do ascent in 'cuasc'in absence of downdrafts
!----------------------------------------------------------
      call cuascn &
     &    (klon, jst, jen,     klev,     klevp1,   klevm1,   ws_mst_ztenh,   &
     &     ws_mst_zqenh,    puen,     pven,     pten,     pqen,    &
     &     pqsen,    pgeo,     zgeoh,    pap,      paph,    &
     &     pqte,     pverv,    ws_mst_ilwmin,   ldcum,    ws_mst_zhcbase, &
     &     ktype,    ws_mst_ilab,     ptu,      pqu,      plu,     &
     &     ws_mst_zuu,      ws_mst_zvu,      pmfu,     ws_mst_zmfub,             &
     &     ws_mst_zmfus,    ws_mst_zmfuq,    ws_mst_zmful,    plude,    ws_mst_zdmfup,  &
     &     kcbot,    kctop,    ws_mst_ictop0,   icum,     ztmst,   &
     &     ws_mst_zqsenh,   ws_mst_zlglac,   lndj,     ws_mst_wup,      ws_mst_wbase,   &
     &     ws_mst_kdpl,     ws_mst_pmfude_rate)

!*     (b) check cloud depth and change entrainment rate accordingly
!          calculate precipitation rate (for downdraft calculation)
!------------------------------------------------------------------
      do jl=jst,jen
        if ( ldcum(jl) ) then
          ikb = kcbot(jl)
          itopm2 = kctop(jl)
          zpbmpt = paph(jl,ikb) - paph(jl,itopm2)
          if ( ktype(jl) == 1 .and. zpbmpt <  zdnoprc ) ktype(jl) = 2
          if ( ktype(jl) == 2 .and. zpbmpt >= zdnoprc ) ktype(jl) = 1
          ws_mst_ictop0(jl) = kctop(jl)
        end if
        ws_mst_zrfl(jl)=ws_mst_zdmfup(jl,1)
      end do

      do jk=2,klev
        do jl=jst,jen
          ws_mst_zrfl(jl)=ws_mst_zrfl(jl)+ws_mst_zdmfup(jl,jk)
        end do
      end do

      do jk = 1,klev
      do jl = jst,jen
        pmfd(jl,jk) = 0.
        ws_mst_zmfds(jl,jk) = 0.
        ws_mst_zmfdq(jl,jk) = 0.
        ws_mst_zdmfdp(jl,jk) = 0.
        ws_mst_zdpmel(jl,jk) = 0.
      end do
      end do

!-----------------------------------------
!*    6.0   cumulus downdraft calculations
!-----------------------------------------
      if(lmfdd) then
!*      (a) determine lfs in 'cudlfsn'
!--------------------------------------
        call cudlfsn &
     &    (klon, jst, jen,     klev,&
     &     kcbot,    kctop,    lndj,   ldcum,  &
     &     ws_mst_ztenh,    ws_mst_zqenh,    puen,   pven,   &
     &     pten,     pqsen,    pgeo,           &
     &     zgeoh,    paph,     ptu,    pqu,   plu, &
     &     ws_mst_zuu,      ws_mst_zvu,      ws_mst_zmfub,  ws_mst_zrfl,   &
     &     ws_mst_ztd,      ws_mst_zqd,      ws_mst_zud,    ws_mst_zvd,    &
     &     pmfd,     ws_mst_zmfds,    ws_mst_zmfdq,  ws_mst_zdmfdp, &
     &     ws_mst_idtop,    ws_mst_loddraf)
!*     (b)  determine downdraft t,q and fluxes in 'cuddrafn'
!------------------------------------------------------------
        call cuddrafn &
     &    (klon, jst, jen,     klev,     ws_mst_loddraf,                  &
     &     ws_mst_ztenh,    ws_mst_zqenh,    puen,     pven,           &
     &     pgeo,     zgeoh,    paph,     ws_mst_zrfl,           &
     &     ws_mst_ztd,      ws_mst_zqd,      ws_mst_zud,      ws_mst_zvd,      pmfu, &
     &     pmfd,     ws_mst_zmfds,    ws_mst_zmfdq,    ws_mst_zdmfdp,   ws_mst_pmfdde_rate)
!-----------------------------------------------------------
      end if
!
!-----------------------------------------------------------------------
!* 6.0          closure and clean work
! ------
!-- 6.1 recalculate cloud base massflux from a cape closure
!       for deep convection (ktype=1)
!
      do jl=jst,jen
      if(ldcum(jl) .and. ktype(jl) .eq. 1) then
        ikb = kcbot(jl)
        ikt = kctop(jl)
        ws_mst_zheat(jl)=0.0
        ws_mst_zcape(jl)=0.0
        ws_mst_zcape1(jl)=0.0
        ws_mst_zcape2(jl)=0.0
        ws_mst_zmfub1(jl)=ws_mst_zmfub(jl)

        ws_mst_ztauc(jl)  = (zgeoh(jl,ikt)-zgeoh(jl,ikb)) / &
                   ((2.+ min(15.0_kind_phys,ws_mst_wup(jl)))*g)
        if(lndj(jl) .eq. 0) then
          ws_mst_upbl(jl) = 2.+ ws_mst_upbl(jl)/(paph(jl,klev+1)-paph(jl,ikb))
          zz_st = (zgeoh(jl,ikb)-zgeoh(jl,klev+1))/(g*ws_mst_upbl(jl))
          zz_st = min(300._kind_phys, zz_st)
          ws_mst_ztaubl(jl) = zz_st
        else
          ws_mst_ztaubl(jl) = ws_mst_ztauc(jl)
        end if
      end if
      end do
!
      do jk = 1 , klev
      do jl = jst , jen
        llo1 = ldcum(jl) .and. ktype(jl) .eq. 1
        if ( llo1 .and. jk <= kcbot(jl) .and. jk > kctop(jl) ) then
          ikb = kcbot(jl)
          zdz = pgeo(jl,jk-1)-pgeo(jl,jk)
          zdp = pap(jl,jk)-pap(jl,jk-1)
          ws_mst_zheat(jl) = ws_mst_zheat(jl) + ((pten(jl,jk-1)-pten(jl,jk)+zdz*rcpd) / &
                      ws_mst_ztenh(jl,jk)+vtmpc1*(pqen(jl,jk-1)-pqen(jl,jk))) * &
                      (g*(pmfu(jl,jk)+pmfd(jl,jk)))
          ws_mst_zcape1(jl) = ws_mst_zcape1(jl) + ((ptu(jl,jk)-ws_mst_ztenh(jl,jk))/ws_mst_ztenh(jl,jk) + &
                      vtmpc1*(pqu(jl,jk)-ws_mst_zqenh(jl,jk))-plu(jl,jk))*zdp
        end if

        if ( llo1 .and. jk >= kcbot(jl) ) then
        if((paph(jl,klev+1)-paph(jl,ws_mst_kdpl(jl)))<50.e2) then
          zdp = paph(jl,jk+1)-paph(jl,jk)
          ws_mst_zcape2(jl) = ws_mst_zcape2(jl) + ws_mst_ztaubl(jl)* &
                     ((1.+vtmpc1*pqen(jl,jk))*ptte(jl,jk)+vtmpc1*pten(jl,jk)*pqte(jl,jk))*zdp
        end if
        end if
      end do
      end do

      do jl=jst,jen
       if(ldcum(jl).and.ktype(jl).eq.1) then
           ikb = kcbot(jl)
           ikt = kctop(jl)
           zz_st = ws_mst_ztauc(jl)
           zz_st = max(ztmst,zz_st)
           zz_st = max(360._kind_phys,zz_st)
           zz_st = min(10800._kind_phys,zz_st)
           ws_mst_ztauc(jl) = zz_st
           ztau = ws_mst_ztauc(jl) * scale_fac(jl)
           if(nonequil) then
             ws_mst_zcape2(jl)= max(0._kind_phys,ws_mst_zcape2(jl))
             ws_mst_zcape(jl) = max(0._kind_phys,min(ws_mst_zcape1(jl)-ws_mst_zcape2(jl),5000.))
           else
             ws_mst_zcape(jl) = max(0._kind_phys,min(ws_mst_zcape1(jl),5000.))
           end if
           ws_mst_zheat(jl) = max(1.e-4_kind_phys,ws_mst_zheat(jl))
           zz_st = (ws_mst_zcape(jl)*ws_mst_zmfub(jl))/(ws_mst_zheat(jl)*ztau)
           zz_st = max(zz_st,0.001)
           zmfmax=(paph(jl,ikb)-paph(jl,ikb-1))*zcons2
           zz_st=min(zz_st,zmfmax)
           ws_mst_zmfub1(jl) = zz_st
       end if
      end do
!
!*  6.2   recalculate convective fluxes due to effect of
!         downdrafts on boundary layer moist static energy budget (ktype=2)
!--------------------------------------------------------
       do jl=jst,jen
         if(ldcum(jl) .and. ktype(jl) .eq. 2) then
           ikb=kcbot(jl)
           if(pmfd(jl,ikb).lt.0.0 .and. ws_mst_loddraf(jl)) then
              zeps=-pmfd(jl,ikb)/max(ws_mst_zmfub(jl),cmfcmin)
           else
              zeps=0.
           endif
           zqumqe=pqu(jl,ikb)+plu(jl,ikb)-  &
     &            zeps*ws_mst_zqd(jl,ikb)-(1.-zeps)*ws_mst_zqenh(jl,ikb)
           zdqmin=max(0.01*ws_mst_zqenh(jl,ikb),cmfcmin)
           zmfmax=(paph(jl,ikb)-paph(jl,ikb-1))*zcons2
!  using moist static engergy closure instead of moisture closure
           zdh=cpd*(ptu(jl,ikb)-zeps*ws_mst_ztd(jl,ikb)- &
     &       (1.-zeps)*ws_mst_ztenh(jl,ikb))+alv*zqumqe
           zdh=g*max(zdh,1.e5*zdqmin)
           if(ws_mst_zdhpbl(jl).gt.0.)then
             ws_mst_zmfub1(jl)=ws_mst_zdhpbl(jl)/zdh
           else
             ws_mst_zmfub1(jl) = ws_mst_zmfub(jl)
           end if
           zz_st = ws_mst_zmfub1(jl)
           zz_st = zz_st/scale_fac2(jl)
           zz_st = min(zz_st,zmfmax)
           ws_mst_zmfub1(jl) = zz_st
         end if

!*  6.3   mid-level convection - nothing special
!---------------------------------------------------------
         if(ldcum(jl) .and. ktype(jl) .eq. 3 ) then
            ws_mst_zmfub1(jl) = ws_mst_zmfub(jl)
         end if

       end do

!*  6.4   scaling the downdraft mass flux
!---------------------------------------------------------
       do jk=1,klev
       do jl=jst,jen
        if( ldcum(jl) ) then
           zfac=ws_mst_zmfub1(jl)/max(ws_mst_zmfub(jl),cmfcmin)
           pmfd(jl,jk)=pmfd(jl,jk)*zfac
           ws_mst_zmfds(jl,jk)=ws_mst_zmfds(jl,jk)*zfac
           ws_mst_zmfdq(jl,jk)=ws_mst_zmfdq(jl,jk)*zfac
           ws_mst_zdmfdp(jl,jk)=ws_mst_zdmfdp(jl,jk)*zfac
           ws_mst_pmfdde_rate(jl,jk) = ws_mst_pmfdde_rate(jl,jk)*zfac
        end if
       end do
       end do

!*  6.5   scaling the updraft mass flux
! --------------------------------------------------------
    do jl = jst,jen
      if ( ldcum(jl) ) ws_mst_zmfs(jl) = ws_mst_zmfub1(jl)/max(cmfcmin,ws_mst_zmfub(jl))
    end do
    do jk = 2 , klev
      do jl = jst,jen
        if ( ldcum(jl) .and. jk >= kctop(jl)-1 ) then
          ikb = kcbot(jl)
          if ( jk>ikb ) then
            zdz = ((paph(jl,klev+1)-paph(jl,jk))/(paph(jl,klev+1)-paph(jl,ikb)))
            pmfu(jl,jk) = pmfu(jl,ikb)*zdz
          end if
          zmfmax = (paph(jl,jk)-paph(jl,jk-1))*zcons2
          if ( pmfu(jl,jk)*ws_mst_zmfs(jl) > zmfmax ) then
            ws_mst_zmfs(jl) = min(ws_mst_zmfs(jl),zmfmax/pmfu(jl,jk))
          end if
        end if
      end do
    end do
    do jk = 2 , klev
      do jl = jst,jen
        if ( ldcum(jl) .and. jk <= kcbot(jl) .and. jk >= kctop(jl)-1 ) then
          pmfu(jl,jk) = pmfu(jl,jk)*ws_mst_zmfs(jl)
          ws_mst_zmfus(jl,jk) = ws_mst_zmfus(jl,jk)*ws_mst_zmfs(jl)
          ws_mst_zmfuq(jl,jk) = ws_mst_zmfuq(jl,jk)*ws_mst_zmfs(jl)
          ws_mst_zmful(jl,jk) = ws_mst_zmful(jl,jk)*ws_mst_zmfs(jl)
          ws_mst_zdmfup(jl,jk) = ws_mst_zdmfup(jl,jk)*ws_mst_zmfs(jl)
          plude(jl,jk) = plude(jl,jk)*ws_mst_zmfs(jl)
          ws_mst_pmfude_rate(jl,jk) = ws_mst_pmfude_rate(jl,jk)*ws_mst_zmfs(jl)
        end if
      end do
    end do

!*    6.6  if ktype = 2, kcbot=kctop is not allowed
! ---------------------------------------------------
    do jl = jst,jen
      if ( ktype(jl) == 2 .and. &
           kcbot(jl) == kctop(jl) .and. kcbot(jl) >= klev-1 ) then
        ldcum(jl) = .false.
        ktype(jl) = 0
      end if
    end do

    if ( .not. lmfscv .or. .not. lmfpen ) then
      do jl = jst,jen
        ws_mst_llo2(jl) = .false.
        if ( (.not. lmfscv .and. ktype(jl) == 2) .or. &
             (.not. lmfpen .and. ktype(jl) == 1) ) then
          ws_mst_llo2(jl) = .true.
          ldcum(jl) = .false.
        end if
      end do
    end if

!*   6.7  set downdraft mass fluxes to zero above cloud top
!----------------------------------------------------
    do jl = jst,jen
      if ( ws_mst_loddraf(jl) .and. ws_mst_idtop(jl) <= kctop(jl) ) then
        ws_mst_idtop(jl) = kctop(jl) + 1
      end if
    end do
    do jk = 2 , klev
      do jl = jst,jen
        if ( ws_mst_loddraf(jl) ) then
          if ( jk < ws_mst_idtop(jl) ) then
            pmfd(jl,jk) = 0.
            ws_mst_zmfds(jl,jk) = 0.
            ws_mst_zmfdq(jl,jk) = 0.
            ws_mst_pmfdde_rate(jl,jk) = 0.
            ws_mst_zdmfdp(jl,jk) = 0.
          else if ( jk == ws_mst_idtop(jl) ) then
            ws_mst_pmfdde_rate(jl,jk) = 0.
          end if
        end if
      end do
    end do
!----------------------------------------------------------
!*    7.0      determine final convective fluxes in 'cuflx'
!----------------------------------------------------------
       call cuflxn                                      &
     &  (  klon, jst, jen,     klev,     ztmst                    &
     &  ,  pten,     pqen,     pqsen,    ws_mst_ztenh,   ws_mst_zqenh &
     &  ,  paph,     pap,      zgeoh,    lndj,    ldcum &
     &  ,  kcbot,    kctop,    ws_mst_idtop,    itopm2         &
     &  ,  ktype,    ws_mst_loddraf                            &
     &  ,  pmfu,     pmfd,     ws_mst_zmfus,    ws_mst_zmfds          &
     &  ,  ws_mst_zmfuq,    ws_mst_zmfdq,    ws_mst_zmful,    plude          &
     &  ,  ws_mst_zdmfup,   ws_mst_zdmfdp,   ws_mst_zdpmel,   ws_mst_zlglac         &
     &  ,  prain,    ws_mst_pmfdde_rate, ws_mst_pmflxr, ws_mst_pmflxs )

! some adjustments needed
    do jl=jst,jen
      ws_mst_zmfs(jl) = 1.
      ws_mst_zmfuub(jl)=0.
    end do
    do jk = 2 , klev
      do jl = jst,jen
        if ( ws_mst_loddraf(jl) .and. jk >= ws_mst_idtop(jl)-1 ) then
          zmfmax = pmfu(jl,jk)*0.98
          if ( pmfd(jl,jk)+zmfmax+1.e-15 < 0. ) then
            ws_mst_zmfs(jl) = min(ws_mst_zmfs(jl),-zmfmax/pmfd(jl,jk))
          end if
        end if
      end do
    end do

    do jk = 2 , klev
      do jl = jst , jen
        if ( ws_mst_zmfs(jl) < 1. .and. jk >= ws_mst_idtop(jl)-1 ) then
          pmfd(jl,jk) = pmfd(jl,jk)*ws_mst_zmfs(jl)
          ws_mst_zmfds(jl,jk) = ws_mst_zmfds(jl,jk)*ws_mst_zmfs(jl)
          ws_mst_zmfdq(jl,jk) = ws_mst_zmfdq(jl,jk)*ws_mst_zmfs(jl)
          ws_mst_pmfdde_rate(jl,jk) = ws_mst_pmfdde_rate(jl,jk)*ws_mst_zmfs(jl)
          ws_mst_zmfuub(jl) = ws_mst_zmfuub(jl) - (1.-ws_mst_zmfs(jl))*ws_mst_zdmfdp(jl,jk)
          ws_mst_pmflxr(jl,jk+1) = ws_mst_pmflxr(jl,jk+1) + ws_mst_zmfuub(jl)
          ws_mst_zdmfdp(jl,jk) = ws_mst_zdmfdp(jl,jk)*ws_mst_zmfs(jl)
        end if
      end do
    end do

    do jk = 2 , klev - 1
      do jl = jst, jen
        if ( ws_mst_loddraf(jl) .and. jk >= ws_mst_idtop(jl)-1 ) then
          zerate = -pmfd(jl,jk) + pmfd(jl,jk-1) + ws_mst_pmfdde_rate(jl,jk)
          if ( zerate < 0. ) then
            ws_mst_pmfdde_rate(jl,jk) = ws_mst_pmfdde_rate(jl,jk) - zerate
          end if
        end if
        if ( ldcum(jl) .and. jk >= kctop(jl)-1 ) then
          zerate = pmfu(jl,jk) - pmfu(jl,jk+1) + ws_mst_pmfude_rate(jl,jk)
          if ( zerate < 0. ) then
            ws_mst_pmfude_rate(jl,jk) = ws_mst_pmfude_rate(jl,jk) - zerate
          end if
          ws_mst_zdmfup(jl,jk) = ws_mst_pmflxr(jl,jk+1) + ws_mst_pmflxs(jl,jk+1) - &
                          ws_mst_pmflxr(jl,jk) - ws_mst_pmflxs(jl,jk)
          ws_mst_zdmfdp(jl,jk) = 0.
        end if
      end do
    end do

! avoid negative humidities at ddraught top
    do jl = jst,jen
      if ( ws_mst_loddraf(jl) ) then
        jk = ws_mst_idtop(jl)
        ik = min(jk+1,klev)
        if ( ws_mst_zmfdq(jl,jk) < 0.3*ws_mst_zmfdq(jl,ik) ) then
            ws_mst_zmfdq(jl,jk) = 0.3*ws_mst_zmfdq(jl,ik)
        end if
      end if
    end do

! avoid negative humidities near cloud top because gradient of precip flux
! and detrainment / liquid water flux are too large
    do jk = 2 , klev
      do jl = jst, jen
        if ( ldcum(jl) .and. jk >= kctop(jl)-1 .and. jk < kcbot(jl) ) then
          zdz = ztmst*g/(paph(jl,jk+1)-paph(jl,jk))
          zmfa = ws_mst_zmfuq(jl,jk+1) + ws_mst_zmfdq(jl,jk+1) - &
                 ws_mst_zmfuq(jl,jk) - ws_mst_zmfdq(jl,jk) + &
                 ws_mst_zmful(jl,jk+1) - ws_mst_zmful(jl,jk) + ws_mst_zdmfup(jl,jk)
          zmfa = (zmfa-plude(jl,jk))*zdz
          if ( pqen(jl,jk)+zmfa < 0. ) then
            plude(jl,jk) = plude(jl,jk) + 2.*(pqen(jl,jk)+zmfa)/zdz
          end if
          if ( plude(jl,jk) < 0. ) plude(jl,jk) = 0.
        end if
        if ( .not. ldcum(jl) ) ws_mst_pmfude_rate(jl,jk) = 0.
        if ( abs(pmfd(jl,jk-1)) < 1.0e-20 ) ws_mst_pmfdde_rate(jl,jk) = 0.
      end do
    end do

    do jl=jst,jen
      prsfc(jl) = ws_mst_pmflxr(jl,klev+1)
      pssfc(jl) = ws_mst_pmflxs(jl,klev+1)
    end do

!----------------------------------------------------------------
!*    8.0      update tendencies for t and q in subroutine cudtdq
!----------------------------------------------------------------
      call cudtdqn(klon, jst, jen,klev,itopm2,kctop,ws_mst_idtop,ldcum,ws_mst_loddraf,         &
                 ztmst,paph,zgeoh,pgeo,pten,ws_mst_ztenh,pqen,ws_mst_zqenh,pqsen,    &
                 ws_mst_zlglac,plude,pmfu,pmfd,ws_mst_zmfus,ws_mst_zmfds,ws_mst_zmfuq,ws_mst_zmfdq,ws_mst_zmful, &
                 ws_mst_zdmfup,ws_mst_zdmfdp,ws_mst_zdpmel,ptte,pqte,pcte)
!----------------------------------------------------------------
!*    9.0      update tendencies for u and u in subroutine cududv
!----------------------------------------------------------------
      if(lmfdudv) then
      do jk = klev-1 , 2 , -1
        ik = jk + 1
        do jl = jst,jen
          if ( ldcum(jl) ) then
            if ( jk == kcbot(jl) .and. ktype(jl) < 3 ) then
              ikb = ws_mst_kdpl(jl)
              ws_mst_zuu(jl,jk) = puen(jl,ikb-1)
              ws_mst_zvu(jl,jk) = pven(jl,ikb-1)
            else if ( jk == kcbot(jl) .and. ktype(jl) == 3 ) then
              ws_mst_zuu(jl,jk) = puen(jl,jk-1)
              ws_mst_zvu(jl,jk) = pven(jl,jk-1)
            end if
            if ( jk < kcbot(jl) .and. jk >= kctop(jl) ) then
            if(momtrans .eq. 1)then
              zfac = 0.
              if ( ktype(jl) == 1 .or. ktype(jl) == 3 ) zfac = 2.
              if ( ktype(jl) == 1 .and. jk <= kctop(jl)+2 ) zfac = 3.
              zerate = pmfu(jl,jk) - pmfu(jl,ik) + &
                (1.+zfac)*ws_mst_pmfude_rate(jl,jk)
              zderate = (1.+zfac)*ws_mst_pmfude_rate(jl,jk)
              zmfa = 1./max(cmfcmin,pmfu(jl,jk))
              ws_mst_zuu(jl,jk) = (ws_mst_zuu(jl,ik)*pmfu(jl,ik) + &
                zerate*puen(jl,jk)-zderate*ws_mst_zuu(jl,ik))*zmfa
              ws_mst_zvu(jl,jk) = (ws_mst_zvu(jl,ik)*pmfu(jl,ik) + &
                zerate*pven(jl,jk)-zderate*ws_mst_zvu(jl,ik))*zmfa
            else
              pgf_u = -pgcoef*0.5*(pmfu(jl,ik)*(puen(jl,ik)-puen(jl,jk))+&
                                   pmfu(jl,jk)*(puen(jl,jk)-puen(jl,jk-1)))
              pgf_v = -pgcoef*0.5*(pmfu(jl,ik)*(pven(jl,ik)-pven(jl,jk))+&
                                   pmfu(jl,jk)*(pven(jl,jk)-pven(jl,jk-1)))
              zerate = pmfu(jl,jk) - pmfu(jl,ik) + ws_mst_pmfude_rate(jl,jk)
              zderate = ws_mst_pmfude_rate(jl,jk)
              zmfa = 1./max(cmfcmin,pmfu(jl,jk))
              ws_mst_zuu(jl,jk) = (ws_mst_zuu(jl,ik)*pmfu(jl,ik) + &
                zerate*puen(jl,jk)-zderate*ws_mst_zuu(jl,ik)+pgf_u)*zmfa
              ws_mst_zvu(jl,jk) = (ws_mst_zvu(jl,ik)*pmfu(jl,ik) + &
                zerate*pven(jl,jk)-zderate*ws_mst_zvu(jl,ik)+pgf_v)*zmfa
            end if
            end if
          end if
        end do
      end do

      if(lmfdd) then
      do jk = 3 , klev
        ik = jk - 1
        do jl = jst,jen
          if ( ldcum(jl) ) then
            if ( jk == ws_mst_idtop(jl) ) then
              ws_mst_zud(jl,jk) = 0.5*(ws_mst_zuu(jl,jk)+puen(jl,ik))
              ws_mst_zvd(jl,jk) = 0.5*(ws_mst_zvu(jl,jk)+pven(jl,ik))
            else if ( jk > ws_mst_idtop(jl) ) then
              zerate = -pmfd(jl,jk) + pmfd(jl,ik) + ws_mst_pmfdde_rate(jl,jk)
              zmfa = 1./min(-cmfcmin,pmfd(jl,jk))
              ws_mst_zud(jl,jk) = (ws_mst_zud(jl,ik)*pmfd(jl,ik) - &
                zerate*puen(jl,ik)+ws_mst_pmfdde_rate(jl,jk)*ws_mst_zud(jl,ik))*zmfa
              ws_mst_zvd(jl,jk) = (ws_mst_zvd(jl,ik)*pmfd(jl,ik) - &
                zerate*pven(jl,ik)+ws_mst_pmfdde_rate(jl,jk)*ws_mst_zvd(jl,ik))*zmfa
            end if
          end if
        end do
      end do
      end if
!   --------------------------------------------------
!   rescale massfluxes for stability in Momentum
!------------------------------------------------------------------------
      do jl=jst,jen   ! this call's columns only (whole-array form raced between GPU threads)
        ws_mst_zmfs(jl) = 1.
      end do
      do jk = 2 , klev
        do jl = jst, jen
          if ( ldcum(jl) .and. jk >= kctop(jl)-1 ) then
            zmfmax = (paph(jl,jk)-paph(jl,jk-1))*zcons
            if ( pmfu(jl,jk) > zmfmax .and. jk >= kctop(jl) ) then
              ws_mst_zmfs(jl) = min(ws_mst_zmfs(jl),zmfmax/pmfu(jl,jk))
            end if
          end if
        end do
      end do
      do jk = 1 , klev
        do jl = jst, jen
          ws_mst_zmfuus(jl,jk) = pmfu(jl,jk)
          ws_mst_zmfdus(jl,jk) = pmfd(jl,jk)
          if ( ldcum(jl) .and. jk >= kctop(jl)-1 ) then
            ws_mst_zmfuus(jl,jk) = pmfu(jl,jk)*ws_mst_zmfs(jl)
            ws_mst_zmfdus(jl,jk) = pmfd(jl,jk)*ws_mst_zmfs(jl)
          end if
        end do
      end do
!*  9.1          update u and v in subroutine cududvn
!-------------------------------------------------------------------
     do jk = 1 , klev
        do jl = jst, jen
          ws_mst_ztenu(jl,jk) = pvom(jl,jk)
          ws_mst_ztenv(jl,jk) = pvol(jl,jk)
        end do
      end do

      call cududvn(klon, jst, jen,klev,itopm2,ktype,kcbot,kctop, &
                  ldcum,ztmst,paph,puen,pven,ws_mst_zmfuus,ws_mst_zmfdus,ws_mst_zuu,  &
                  ws_mst_zud,ws_mst_zvu,ws_mst_zvd,pvom,pvol)

!  calculate KE dissipation
      do jl = jst, jen
        ws_mst_zsum12(jl) = 0.
        ws_mst_zsum22(jl) = 0.
      end do
        do jk = 1 , klev
          do jl = jst, jen
            ws_mst_zuv2(jl,jk) = 0.
            if ( ldcum(jl) .and. jk >= kctop(jl)-1 ) then
              zdz = (paph(jl,jk+1)-paph(jl,jk))
              zduten = pvom(jl,jk) - ws_mst_ztenu(jl,jk)
              zdvten = pvol(jl,jk) - ws_mst_ztenv(jl,jk)
              ws_mst_zuv2(jl,jk) = sqrt(zduten**2+zdvten**2)
              ws_mst_zsum22(jl) = ws_mst_zsum22(jl) + ws_mst_zuv2(jl,jk)*zdz
              ws_mst_zsum12(jl) = ws_mst_zsum12(jl) - &
                (puen(jl,jk)*zduten+pven(jl,jk)*zdvten)*zdz
            end if
          end do
        end do
        do jk = 1 , klev
          do jl = jst, jen
            if ( ldcum(jl) .and. jk>=kctop(jl)-1 ) then
              ztdis = rcpd*ws_mst_zsum12(jl)*ws_mst_zuv2(jl,jk)/max(1.e-15_kind_phys,ws_mst_zsum22(jl))
              ptte(jl,jk) = ptte(jl,jk) + ztdis
            end if
          end do
        end do

      end if

!----------------------------------------------------------------------
!*   10.           IN CASE THAT EITHER DEEP OR SHALLOW IS SWITCHED OFF
! NEED TO SET SOME VARIABLES A POSTERIORI TO ZERO
! ---------------------------------------------------
    if ( .not. lmfscv .or. .not. lmfpen ) then
      do jk = 2 , klev
        do jl = jst, jen
          if ( ws_mst_llo2(jl) .and. jk >= kctop(jl)-1 ) then
            ptu(jl,jk) = pten(jl,jk)
            pqu(jl,jk) = pqen(jl,jk)
            plu(jl,jk) = 0.
            ws_mst_pmfude_rate(jl,jk) = 0.
            ws_mst_pmfdde_rate(jl,jk) = 0.
          end if
        end do
      end do
      do jl = jst, jen
        if ( ws_mst_llo2(jl) ) then
          kctop(jl) = klev - 1
          kcbot(jl) = klev - 1
        end if
      end do
    end if

      return
      end subroutine cumastrn

!**********************************************
!    level 3  subroutine cuinin
!**********************************************
!
      subroutine cuinin &
     &    (klon, jst, jen,     klev,     klevp1,   klevm1,   pten,  &
     &     pqen,     pqsen,    puen,     pven,     pverv, &
     &     pgeo,     paph,     pgeoh,    ptenh,    pqenh, &
     &     pqsenh,   klwmin,   ptu,      pqu,      ptd,   &
     &     pqd,      puu,      pvu,      pud,      pvd,   &
     &     pmfu,     pmfd,     pmfus,    pmfds,    pmfuq, &
     &     pmfdq,    pdmfup,   pdmfdp,   pdpmel,   plu,   &
     &     plude,    klab)
      !$acc routine seq
      implicit none
!      m.tiedtke         e.c.m.w.f.     12/89
!***purpose
!   -------
!          this routine interpolates large-scale fields of t,q etc.
!          to half levels (i.e. grid for massflux scheme),
!          and initializes values for updrafts and downdrafts
!***interface
!   ---------
!          this routine is called from *cumastr*.
!***method.
!  --------
!          for extrapolation to half levels see tiedtke(1989)
!***externals
!   ---------
!          *cuadjtq* to specify qs at half levels
! ----------------------------------------------------------------

!--- input arguments:
      real(kind=kind_phys):: zz_st   ! one store per element (nvfortran device dropped-store bug)
      integer,intent(in):: klon,klev,klevp1,klevm1
      integer,intent(in):: jst,jen   ! column range (gpu-port-mmm-ntiedtke)

      real(kind=kind_phys),intent(in),dimension(klon,klev):: pten,pqen,pqsen,puen,pven
      real(kind=kind_phys),intent(in),dimension(klon,klev):: pgeo,pverv
      real(kind=kind_phys),intent(in),dimension(klon,klev+1):: paph,pgeoh

!--- output arguments:
      integer,intent(out),dimension(klon):: klwmin
      integer,intent(out),dimension(klon,klev):: klab

      real(kind=kind_phys),intent(out),dimension(klon,klev):: ptenh,pqenh,pqsenh
      real(kind=kind_phys),intent(out),dimension(klon,klev):: ptu,ptd,pqu,pqd,plu
      real(kind=kind_phys),intent(out),dimension(klon,klev):: puu,pud,pvu,pvd

!--- inout arguments:
      real(kind=kind_phys),intent(inout),dimension(klon,klev):: pmfu,pmfd,pmfus,pmfds,pmfuq,pmfdq
      real(kind=kind_phys),intent(inout),dimension(klon,klev):: pdmfup,pdmfdp,plude,pdpmel

!--- local variables and arrays:
      integer::  jl,jk
      integer::  icall,ik
      real(kind=kind_phys):: zzs

!------------------------------------------------------------
!*    1.       specify large scale parameters at half levels
!*             adjust temperature fields if staticly unstable
!*             find level of maximum vertical velocity
! -----------------------------------------------------------
      do jk=2,klev
      do jl=jst,jen
        ptenh(jl,jk)=(max(cpd*pten(jl,jk-1)+pgeo(jl,jk-1), &
     &             cpd*pten(jl,jk)+pgeo(jl,jk))-pgeoh(jl,jk))*rcpd
        pqenh(jl,jk) = pqen(jl,jk-1)
        pqsenh(jl,jk)= pqsen(jl,jk-1)
        ws_ini_zph(jl)=paph(jl,jk)
        ws_ini_loflag(jl)=.true.
      end do

      if ( jk >= klev-1 .or. jk < 2 ) cycle
      ik=jk
      icall=0
      call cuadjtqn(klon, jst, jen,klev,ik,ws_ini_zph,ptenh,pqsenh,ws_ini_loflag,icall)
      do jl=jst,jen
        zz_st=min(pqen(jl,jk-1),pqsen(jl,jk-1)) &
     &            +(pqsenh(jl,jk)-pqsen(jl,jk-1))
        zz_st=max(zz_st,0.)
        pqenh(jl,jk) = zz_st
      end do
      end do

      do jl=jst,jen
        ptenh(jl,klev)=(cpd*pten(jl,klev)+pgeo(jl,klev)- &
     &                pgeoh(jl,klev))*rcpd
        pqenh(jl,klev)=pqen(jl,klev)
        ptenh(jl,1)=pten(jl,1)
        pqenh(jl,1)=pqen(jl,1)
        klwmin(jl)=klev
        ws_ini_zwmax(jl)=0.
      end do

      do jk=klevm1,2,-1
      do jl=jst,jen
        zzs=max(cpd*ptenh(jl,jk)+pgeoh(jl,jk), &
     &        cpd*ptenh(jl,jk+1)+pgeoh(jl,jk+1))
        ptenh(jl,jk)=(zzs-pgeoh(jl,jk))*rcpd
      end do
      end do

      do jk=klev,3,-1
      do jl=jst,jen
        if(pverv(jl,jk).lt.ws_ini_zwmax(jl)) then
           ws_ini_zwmax(jl)=pverv(jl,jk)
           klwmin(jl)=jk
        end if
      end do
      end do
!-----------------------------------------------------------
!*    2.0      initialize values for updrafts and downdrafts
!-----------------------------------------------------------
      do jk=1,klev
      ik=jk-1
      if(jk.eq.1) ik=1
      do jl=jst,jen
      ptu(jl,jk)=ptenh(jl,jk)
      ptd(jl,jk)=ptenh(jl,jk)
      pqu(jl,jk)=pqenh(jl,jk)
      pqd(jl,jk)=pqenh(jl,jk)
      plu(jl,jk)=0.
      puu(jl,jk)=puen(jl,ik)
      pud(jl,jk)=puen(jl,ik)
      pvu(jl,jk)=pven(jl,ik)
      pvd(jl,jk)=pven(jl,ik)
      klab(jl,jk)=0
      end do
      end do
      return
      end subroutine cuinin

!---------------------------------------------------------
!  level 3 subroutines
!--------------------------------------------------------
      subroutine cutypen &
     &   (  klon, jst, jen,    klev,     klevp1,   klevm1,     pqen, &
     &     ptenh,   pqenh,     pqsenh,    pgeoh,     paph, &
     &       hfx,     qfx,       pgeo,    pqsen,      pap, &
     &      pten,    lndj,       cutu,     cuqu,    culab, &
     &     ldcum,   cubot,      cutop,    ktype,    wbase, &
     &      culu,    kdpl)
      !$acc routine seq
!      zhang & wang      iprc           2011-2013
!***purpose.
!   --------
!          to produce first guess updraught for cu-parameterizations
!          calculates condensation level, and sets updraught base variables and
!          first guess cloud type
!***interface
!   ---------
!          this routine is called from *cumastr*.
!          input are environm. values of t,q,p,phi at half levels.
!          it returns cloud types as follows;
!                 ktype=1 for deep cumulus
!                 ktype=2 for shallow cumulus
!***method.
!  --------
!          based on a simplified updraught equation
!            partial(hup)/partial(z)=eta(h - hup)
!            eta is the entrainment rate for test parcel
!            h stands for dry static energy or the total water specific humidity
!            references: christian jakob, 2003: a new subcloud model for
!            mass-flux convection schemes
!                        influence on triggering, updraft properties, and model
!                        climate, mon.wea.rev.
!                        131, 2765-2778
!            and
!                        ifs documentation - cy36r1,cy38r1
!***input variables:
!       ptenh [ztenh] - environment temperature on half levels. (cuini)
!       pqenh [zqenh] - env. specific humidity on half levels. (cuini)
!       pgeoh [zgeoh] - geopotential on half levels, (mssflx)
!       paph - pressure of half levels. (mssflx)
!       rho  - density of the lowest model level
!       qfx  - net upward moisture flux at the surface (kg/m^2/s)
!       hfx  - net upward heat flux at the surface (w/m^2)
!***variables output by cutype:
!       ktype - convection type - 1: penetrative  (cumastr)
!                                 2: stratocumulus (cumastr)
!                                 3: mid-level  (cuasc)
!       information for updraft parcel (ptu,pqu,plu,kcbot,klab,kdpl...)
! ----------------------------------------------------------------
!-------------------------------------------------------------------
      implicit none
!-------------------------------------------------------------------

!--- input arguments:
      real(kind=kind_phys):: zz_st   ! one store per element (nvfortran device dropped-store bug)
      integer,intent(in):: klon,klev,klevp1,klevm1
      integer,intent(in):: jst,jen   ! column range (gpu-port-mmm-ntiedtke)
      integer,intent(in),dimension(klon):: lndj

      real(kind=kind_phys),intent(in),dimension(klon):: qfx,hfx
      real(kind=kind_phys),intent(in),dimension(klon,klev):: pap,pgeo
      real(kind=kind_phys),intent(in),dimension(klon,klev):: pten,pqen,pqsen
      real(kind=kind_phys),intent(in),dimension(klon,klev):: ptenh,pqenh,pqsenh
      real(kind=kind_phys),intent(in),dimension(klon,klevp1):: paph,pgeoh

!--- output arguments:
      logical,intent(out),dimension(klon):: ldcum

      integer,intent(out),dimension(klon):: ktype
      integer,intent(out),dimension(klon):: cubot,cutop,kdpl
      integer,intent(out),dimension(klon,klev):: culab

      real(kind=kind_phys),intent(out),dimension(klon):: wbase
      real(kind=kind_phys),intent(out),dimension(klon,klev):: cutu,cuqu,culu

!--- local variables and arrays:
      logical:: needreset

      integer:: jl,jk,ik,icall,levels
      integer:: nk,is,ikb,ikt

      real(kind=kind_phys):: rho,part1,part2,root,conw,deltt,deltq
      real(kind=kind_phys):: zz,zdken,zdq
      real(kind=kind_phys):: fscale,crirh1,pp
      real(kind=kind_phys):: atop1,atop2,abot
      real(kind=kind_phys):: tmix,zmix,qmix,pmix
      real(kind=kind_phys):: zlglac,dp
      real(kind=kind_phys):: zqsu,zcor,zdp,zesdp,zalfaw,zfacw,zfaci,zfac,zdsdp,zdqsdt,zdtdp
      real(kind=kind_phys):: zpdifftop, zpdiffbot


!--------------------------------------------------------------
      do jl=jst,jen
        ws_typ_kcbot(jl)=klev
        ws_typ_kctop(jl)=klev
        kdpl(jl) =klev
        ktype(jl)=0
        wbase(jl)=0.
        ldcum(jl)=.false.
      end do

!-----------------------------------------------------------
! let's do test,and check the shallow convection first
! the first level is klev
! define deltat and deltaq
!-----------------------------------------------------------
      do jk=1,klev
      do jl=jst,jen
          ws_typ_plu(jl,jk)=culu(jl,jk)  ! parcel liquid water
          ws_typ_ptu(jl,jk)=cutu(jl,jk)  ! parcel temperature
          ws_typ_pqu(jl,jk)=cuqu(jl,jk)  ! parcel specific humidity
          ws_typ_klab(jl,jk)=culab(jl,jk)
           ws_typ_dh(jl,jk)=0.0  ! parcel dry static energy
         ws_typ_dhen(jl,jk)=0.0  ! environment dry static energy
          ws_typ_kup(jl,jk)=0.0  ! updraught kinetic energy for parcel
         ws_typ_vptu(jl,jk)=0.0  ! parcel virtual temperature considering water-loading
         ws_typ_vten(jl,jk)=0.0  ! environment virtual temperature
         ws_typ_zbuo(jl,jk)=0.0  ! parcel buoyancy
         ws_typ_abuoy(jl,jk)=0.0
      end do
      end do

      do jl=jst,jen
         ws_typ_zqold(jl) = 0.
         ws_typ_lldcum(jl) = .false.
         ws_typ_loflag(jl) = .true.
      end do

! check the levels from lowest level to second top level
      do jk=klevm1,2,-1

! define the variables at the first level
      if(jk .eq. klevm1) then
      do jl=jst,jen
        rho=pap(jl,klev)/ &
     &         (rd*(pten(jl,klev)*(1.+vtmpc1*pqen(jl,klev))))
        part1 = 1.5*0.4*pgeo(jl,klev)/ &
     &              (rho*pten(jl,klev))
        part2 = -hfx(jl)*rcpd-vtmpc1*pten(jl,klev)*qfx(jl)
        root  = 0.001-part1*part2
        if(part2 .lt. 0.) then
           conw  = 1.2*(root)**t13
           deltt = max(1.5*hfx(jl)/(rho*cpd*conw),0.)
           deltq = max(1.5*qfx(jl)/(rho*conw),0.)
           ws_typ_kup(jl,klev) = 0.5*(conw**2)
           ws_typ_pqu(jl,klev)= pqenh(jl,klev) + deltq
          ws_typ_dhen(jl,klev)= pgeoh(jl,klev) + ptenh(jl,klev)*cpd
           ws_typ_dh(jl,klev) = ws_typ_dhen(jl,klev)  + deltt*cpd
          ws_typ_ptu(jl,klev) = (ws_typ_dh(jl,klev)-pgeoh(jl,klev))*rcpd
          ws_typ_vptu(jl,klev)=ws_typ_ptu(jl,klev)*(1.+vtmpc1*ws_typ_pqu(jl,klev))
          ws_typ_vten(jl,klev)=ptenh(jl,klev)*(1.+vtmpc1*pqenh(jl,klev))
          ws_typ_zbuo(jl,klev)=(ws_typ_vptu(jl,klev)-ws_typ_vten(jl,klev))/ws_typ_vten(jl,klev)
          ws_typ_klab(jl,klev) = 1
        else
          ws_typ_loflag(jl) = .false.
        end if
      end do
      end if

      is=0
      do jl=jst,jen
         if(ws_typ_loflag(jl))then
            is=is+1
         endif
      enddo
      if(is.eq.0) exit

! the next levels, we use the variables at the first level as initial values
      do jl=jst,jen
      if(ws_typ_loflag(jl)) then
        ws_typ_eta(jl) = 0.8/(pgeo(jl,jk)*zrg)+2.e-4
        ws_typ_dz(jl)  = (pgeoh(jl,jk)-pgeoh(jl,jk+1))*zrg
        ws_typ_coef(jl)= 0.5*ws_typ_eta(jl)*ws_typ_dz(jl)
        ws_typ_dhen(jl,jk) = pgeoh(jl,jk) + cpd*ptenh(jl,jk)
        ws_typ_dh(jl,jk) = (ws_typ_coef(jl)*(ws_typ_dhen(jl,jk+1)+ws_typ_dhen(jl,jk))&
     &              +(1.-ws_typ_coef(jl))*ws_typ_dh(jl,jk+1))/(1.+ws_typ_coef(jl))
        ws_typ_pqu(jl,jk) =(ws_typ_coef(jl)*(pqenh(jl,jk+1)+pqenh(jl,jk))&
     &              +(1.-ws_typ_coef(jl))*ws_typ_pqu(jl,jk+1))/(1.+ws_typ_coef(jl))
        ws_typ_ptu(jl,jk) = (ws_typ_dh(jl,jk)-pgeoh(jl,jk))*rcpd
        ws_typ_zqold(jl) = ws_typ_pqu(jl,jk)
        ws_typ_zph(jl)=paph(jl,jk)
      end if
      end do
! check if the parcel is saturated
      ik=jk
      icall=1
      call cuadjtqn(klon, jst, jen,klev,ik,ws_typ_zph,ws_typ_ptu,ws_typ_pqu,ws_typ_loflag,icall)
      do jl=jst,jen
        if( ws_typ_loflag(jl) ) then
          zdq = max((ws_typ_zqold(jl) - ws_typ_pqu(jl,jk)),0.)
          zz_st = ws_typ_plu(jl,jk+1) + zdq
          zlglac=zdq*((1.-foealfa(ws_typ_ptu(jl,jk))) - &
                      (1.-foealfa(ws_typ_ptu(jl,jk+1))))
          zz_st = min(zz_st,5.e-3)
          ws_typ_plu(jl,jk) = zz_st
          ws_typ_dh(jl,jk) =  pgeoh(jl,jk) + cpd*(ws_typ_ptu(jl,jk)+ralfdcp*zlglac)
! compute the updraft speed
          ws_typ_vptu(jl,jk) = ws_typ_ptu(jl,jk)*(1.+vtmpc1*ws_typ_pqu(jl,jk)-ws_typ_plu(jl,jk))+&
                        ralfdcp*zlglac
          ws_typ_vten(jl,jk) = ptenh(jl,jk)*(1.+vtmpc1*pqenh(jl,jk))
          ws_typ_zbuo(jl,jk) = (ws_typ_vptu(jl,jk) - ws_typ_vten(jl,jk))/ws_typ_vten(jl,jk)
          ws_typ_abuoy(jl,jk)=(ws_typ_zbuo(jl,jk)+ws_typ_zbuo(jl,jk+1))*0.5*g
          atop1 = 1.0 - 2.*ws_typ_coef(jl)
          atop2 = 2.0*ws_typ_dz(jl)*ws_typ_abuoy(jl,jk)
          abot =  1.0 + 2.*ws_typ_coef(jl)
          ws_typ_kup(jl,jk)  = (atop1*ws_typ_kup(jl,jk+1) + atop2) / abot

! let's find the exact cloud base
         if ( ws_typ_plu(jl,jk) > 0. .and. ws_typ_klab(jl,jk+1) == 1 ) then
              ik = jk + 1
              zqsu = foeewm(ws_typ_ptu(jl,ik))/paph(jl,ik)
              zqsu = min(0.5_kind_phys,zqsu)
              zcor = 1./(1.-vtmpc1*zqsu)
              zqsu = zqsu*zcor
              zdq = min(0._kind_phys,ws_typ_pqu(jl,ik)-zqsu)
              zalfaw = foealfa(ws_typ_ptu(jl,ik))
              zfacw = c5les/((ws_typ_ptu(jl,ik)-c4les)**2)
              zfaci = c5ies/((ws_typ_ptu(jl,ik)-c4ies)**2)
              zfac = zalfaw*zfacw + (1.-zalfaw)*zfaci
              zesdp = foeewm(ws_typ_ptu(jl,ik))/paph(jl,ik)
              zcor = 1./(1.-vtmpc1*zesdp)
              zdqsdt = zfac*zcor*zqsu
              zdtdp = rd*ws_typ_ptu(jl,ik)/(cpd*paph(jl,ik))
              zdp = zdq/(zdqsdt*zdtdp)
              ws_typ_zcbase(jl) = paph(jl,ik) + zdp
! chose nearest half level as cloud base (jk or jk+1)
              zpdifftop = ws_typ_zcbase(jl) - paph(jl,jk)
              zpdiffbot = paph(jl,jk+1) - ws_typ_zcbase(jl)
              if ( zpdifftop > zpdiffbot .and. ws_typ_kup(jl,jk+1) > 0. ) then
                ikb = min(klev-1,jk+1)
                ws_typ_klab(jl,ikb) = 2
                ws_typ_klab(jl,jk) = 2
                ws_typ_kcbot(jl) = ikb
                ws_typ_plu(jl,jk+1) = 1.0e-8
              else if ( zpdifftop <= zpdiffbot .and.ws_typ_kup(jl,jk) > 0. ) then
                ws_typ_klab(jl,jk) = 2
                ws_typ_kcbot(jl) = jk
              end if
          end if

          if(ws_typ_kup(jl,jk) .lt. 0.)then
            ws_typ_loflag(jl) = .false.
            if(ws_typ_plu(jl,jk+1) .gt. 0.) then
              ws_typ_kctop(jl) = jk
              ws_typ_lldcum(jl) = .true.
            else
              ws_typ_lldcum(jl) = .false.
            end if
          else 
            if(ws_typ_plu(jl,jk) .gt. 0.)then
              ws_typ_klab(jl,jk)=2
            else
              ws_typ_klab(jl,jk)=1
            end if
          end if
        end if
      end do

      end do ! end all the levels

      do jl=jst,jen
        ikb = ws_typ_kcbot(jl)
        ikt = ws_typ_kctop(jl)
        if(paph(jl,ikb) - paph(jl,ikt) > zdnoprc) ws_typ_lldcum(jl) = .false.
        if(ws_typ_lldcum(jl)) then
            ktype(jl) = 2
            ldcum(jl) = .true.
            wbase(jl) = sqrt(max(2.*ws_typ_kup(jl,ikb),0.))
            cubot(jl) = ikb
            cutop(jl) = ikt
            kdpl(jl)  = klev
        else
            cutop(jl) = -1
            cubot(jl) = -1
            kdpl(jl)  = klev - 1
            ldcum(jl) = .false.
            wbase(jl) = 0.
        end if
      end do

      do jk=klev,1,-1
       do jl=jst,jen
           ikt = ws_typ_kctop(jl)
           if(jk .ge. ikt)then
             culab(jl,jk) = ws_typ_klab(jl,jk)
             cutu(jl,jk)  = ws_typ_ptu(jl,jk)
             cuqu(jl,jk)  = ws_typ_pqu(jl,jk)
             culu(jl,jk)  = ws_typ_plu(jl,jk)
           end if
       end do
      end do

!-----------------------------------------------------------
! next, let's check the deep convection
! the first level is klevm1-1
! define deltat and deltaq
!----------------------------------------------------------
! we check the parcel starting level by level
! assume the mix-layer is 60hPa
      deltt = 0.2
      deltq = 1.0e-4
      do jl=jst,jen
        ws_typ_deepflag(jl) = .false.
      end do

      do jk=klev,1,-1
       do jl=jst,jen
         if((paph(jl,klev+1)-paph(jl,jk)) .lt. 350.e2) ws_typ_itoppacel(jl) = jk
       end do
      end do

      do levels=klevm1-1,klev/2+1,-1 ! loop starts
        do jk=1,klev
          do jl=jst,jen
             ws_typ_plu(jl,jk)=0.0  ! parcel liquid water
             ws_typ_ptu(jl,jk)=0.0  ! parcel temperature
             ws_typ_pqu(jl,jk)=0.0  ! parcel specific humidity
             ws_typ_dh(jl,jk)=0.0   ! parcel dry static energy
             ws_typ_dhen(jl,jk)=0.0  ! environment dry static energy
             ws_typ_kup(jl,jk)=0.0   ! updraught kinetic energy for parcel
             ws_typ_vptu(jl,jk)=0.0  ! parcel virtual temperature consideringwater-loading
             ws_typ_vten(jl,jk)=0.0  ! environment virtual temperature
             ws_typ_abuoy(jl,jk)=0.0
             ws_typ_zbuo(jl,jk)=0.0
             ws_typ_klab(jl,jk)=0
          end do
        end do

        do jl=jst,jen
           ws_typ_kcbot(jl)    =  levels
           ws_typ_kctop(jl)    =  levels
           ws_typ_zqold(jl)    = 0.
           ws_typ_lldcum(jl)   = .false.
           ws_typ_resetflag(jl)= .false.
           ws_typ_loflag(jl)   = (.not. ws_typ_deepflag(jl)) .and. (levels.ge.ws_typ_itoppacel(jl))
        end do

! start the inner loop to search the deep convection points
      do jk=levels,2,-1
        is=0
        do jl=jst,jen
         if(ws_typ_loflag(jl))then
            is=is+1
         endif
        enddo
        if(is.eq.0) exit

! define the variables at the departure level
        if(jk .eq. levels) then
          do jl=jst,jen
          if(ws_typ_loflag(jl)) then
            if((paph(jl,klev+1)-paph(jl,jk)) < 60.e2) then
              tmix=0.
              qmix=0.
              zmix=0.
              pmix=0.
              do nk=jk+2,jk,-1
              if(pmix < 50.e2) then
                dp = paph(jl,nk) - paph(jl,nk-1)
                tmix=tmix+dp*ptenh(jl,nk)
                qmix=qmix+dp*pqenh(jl,nk)
                zmix=zmix+dp*pgeoh(jl,nk)
                pmix=pmix+dp
              end if
              end do
              tmix=tmix/pmix
              qmix=qmix/pmix
              zmix=zmix/pmix
            else
              tmix=ptenh(jl,jk+1)
              qmix=pqenh(jl,jk+1)
              zmix=pgeoh(jl,jk+1)
            end if

            ws_typ_pqu(jl,jk+1) = qmix + deltq
            ws_typ_dhen(jl,jk+1)= zmix + tmix*cpd
            ws_typ_dh(jl,jk+1)  = ws_typ_dhen(jl,jk+1) + deltt*cpd
            ws_typ_ptu(jl,jk+1) = (ws_typ_dh(jl,jk+1)-pgeoh(jl,jk+1))*rcpd
            ws_typ_kup(jl,jk+1) = 0.5
            ws_typ_klab(jl,jk+1)= 1
            ws_typ_vptu(jl,jk+1)=ws_typ_ptu(jl,jk+1)*(1.+vtmpc1*ws_typ_pqu(jl,jk+1))
            ws_typ_vten(jl,jk+1)=ptenh(jl,jk+1)*(1.+vtmpc1*pqenh(jl,jk+1))
            ws_typ_zbuo(jl,jk+1)=(ws_typ_vptu(jl,jk+1)-ws_typ_vten(jl,jk+1))/ws_typ_vten(jl,jk+1)
          end if
          end do
        end if

! the next levels, we use the variables at the first level as initial values
        do jl=jst,jen
           if(ws_typ_loflag(jl)) then
! define the fscale
             fscale = min(1._kind_phys,(pqsen(jl,jk)/pqsen(jl,levels))**3)
             ws_typ_eta(jl) = 1.75e-3*fscale
             ws_typ_dz(jl)  = (pgeoh(jl,jk)-pgeoh(jl,jk+1))*zrg
             ws_typ_coef(jl)= 0.5*ws_typ_eta(jl)*ws_typ_dz(jl)
             ws_typ_dhen(jl,jk) = pgeoh(jl,jk) + cpd*ptenh(jl,jk)
             ws_typ_dh(jl,jk) = (ws_typ_coef(jl)*(ws_typ_dhen(jl,jk+1)+ws_typ_dhen(jl,jk))&
     &              +(1.-ws_typ_coef(jl))*ws_typ_dh(jl,jk+1))/(1.+ws_typ_coef(jl))
             ws_typ_pqu(jl,jk) =(ws_typ_coef(jl)*(pqenh(jl,jk+1)+pqenh(jl,jk))&
     &              +(1.-ws_typ_coef(jl))*ws_typ_pqu(jl,jk+1))/(1.+ws_typ_coef(jl))
             ws_typ_ptu(jl,jk) = (ws_typ_dh(jl,jk)-pgeoh(jl,jk))*rcpd
             ws_typ_zqold(jl) = ws_typ_pqu(jl,jk)
             ws_typ_zph(jl)=paph(jl,jk)
           end if
        end do
! check if the parcel is saturated
        ik=jk
        icall=1
        call cuadjtqn(klon, jst, jen,klev,ik,ws_typ_zph,ws_typ_ptu,ws_typ_pqu,ws_typ_loflag,icall)

      do jl=jst,jen
        if( ws_typ_loflag(jl) ) then
          zdq = max((ws_typ_zqold(jl) - ws_typ_pqu(jl,jk)),0.)
          zz_st = ws_typ_plu(jl,jk+1) + zdq
          zlglac=zdq*((1.-foealfa(ws_typ_ptu(jl,jk))) - &
                      (1.-foealfa(ws_typ_ptu(jl,jk+1))))
          zz_st = 0.5*zz_st
          ws_typ_plu(jl,jk) = zz_st
          ws_typ_dh(jl,jk) =  pgeoh(jl,jk) + cpd*(ws_typ_ptu(jl,jk)+ralfdcp*zlglac)
! compute the updraft speed
          ws_typ_vptu(jl,jk) = ws_typ_ptu(jl,jk)*(1.+vtmpc1*ws_typ_pqu(jl,jk)-ws_typ_plu(jl,jk))+&
                        ralfdcp*zlglac
          ws_typ_vten(jl,jk) = ptenh(jl,jk)*(1.+vtmpc1*pqenh(jl,jk))
          ws_typ_zbuo(jl,jk) = (ws_typ_vptu(jl,jk) - ws_typ_vten(jl,jk))/ws_typ_vten(jl,jk)
          ws_typ_abuoy(jl,jk)=(ws_typ_zbuo(jl,jk)+ws_typ_zbuo(jl,jk+1))*0.5*g
          atop1 = 1.0 - 2.*ws_typ_coef(jl)
          atop2 = 2.0*ws_typ_dz(jl)*ws_typ_abuoy(jl,jk)
          abot =  1.0 + 2.*ws_typ_coef(jl)
          ws_typ_kup(jl,jk)  = (atop1*ws_typ_kup(jl,jk+1) + atop2) / abot
! let's find the exact cloud base
          if ( ws_typ_plu(jl,jk) > 0. .and. ws_typ_klab(jl,jk+1) == 1 ) then
              ik = jk + 1
              zqsu = foeewm(ws_typ_ptu(jl,ik))/paph(jl,ik)
              zqsu = min(0.5_kind_phys,zqsu)
              zcor = 1./(1.-vtmpc1*zqsu)
              zqsu = zqsu*zcor
              zdq = min(0._kind_phys,ws_typ_pqu(jl,ik)-zqsu)
              zalfaw = foealfa(ws_typ_ptu(jl,ik))
              zfacw = c5les/((ws_typ_ptu(jl,ik)-c4les)**2)
              zfaci = c5ies/((ws_typ_ptu(jl,ik)-c4ies)**2)
              zfac = zalfaw*zfacw + (1.-zalfaw)*zfaci
              zesdp = foeewm(ws_typ_ptu(jl,ik))/paph(jl,ik)
              zcor = 1./(1.-vtmpc1*zesdp)
              zdqsdt = zfac*zcor*zqsu
              zdtdp = rd*ws_typ_ptu(jl,ik)/(cpd*paph(jl,ik))
              zdp = zdq/(zdqsdt*zdtdp)
              ws_typ_zcbase(jl) = paph(jl,ik) + zdp
! chose nearest half level as cloud base (jk or jk+1)
              zpdifftop = ws_typ_zcbase(jl) - paph(jl,jk)
              zpdiffbot = paph(jl,jk+1) - ws_typ_zcbase(jl)
              if ( zpdifftop > zpdiffbot .and. ws_typ_kup(jl,jk+1) > 0. ) then
                ikb = min(klev-1,jk+1)
                ws_typ_klab(jl,ikb) = 2
                ws_typ_klab(jl,jk) = 2
                ws_typ_kcbot(jl) = ikb
                ws_typ_plu(jl,jk+1) = 1.0e-8
              else if ( zpdifftop <= zpdiffbot .and.ws_typ_kup(jl,jk) > 0. ) then
                ws_typ_klab(jl,jk) = 2
                ws_typ_kcbot(jl) = jk
              end if
          end if

          if(ws_typ_kup(jl,jk) .lt. 0.)then
            ws_typ_loflag(jl) = .false.
            if(ws_typ_plu(jl,jk+1) .gt. 0.) then
              ws_typ_kctop(jl) = jk
              ws_typ_lldcum(jl) = .true.
            else
              ws_typ_lldcum(jl) = .false.
            end if
          else
            if(ws_typ_plu(jl,jk) .gt. 0.)then
              ws_typ_klab(jl,jk)=2
            else
              ws_typ_klab(jl,jk)=1
            end if
          end if
        end if
      end do

      end do ! end all the levels

      needreset = .false.
      do jl=jst,jen
        ikb = ws_typ_kcbot(jl)
        ikt = ws_typ_kctop(jl)
        if(paph(jl,ikb) - paph(jl,ikt) < zdnoprc) ws_typ_lldcum(jl) = .false.
        if(ws_typ_lldcum(jl)) then
         ktype(jl)    = 1
         ldcum(jl)    = .true.
         ws_typ_deepflag(jl) = .true.
         wbase(jl)    = sqrt(max(2.*ws_typ_kup(jl,ikb),0.))
         cubot(jl)    = ikb
         cutop(jl)    = ikt
         kdpl(jl)     = levels+1
         needreset    = .true.
         ws_typ_resetflag(jl)= .true.
        end if
      end do

      if(needreset) then
      do jk=klev,1,-1
        do jl=jst,jen
          if(ws_typ_resetflag(jl)) then
            ikt = ws_typ_kctop(jl)
            ikb = kdpl(jl)
            if(jk .le. ikb .and. jk .ge. ikt )then
             culab(jl,jk) = ws_typ_klab(jl,jk)
             cutu(jl,jk)  = ws_typ_ptu(jl,jk)
             cuqu(jl,jk)  = ws_typ_pqu(jl,jk)
             culu(jl,jk)  = ws_typ_plu(jl,jk)
            else
             culab(jl,jk) = 1
             cutu(jl,jk)  = ptenh(jl,jk)
             cuqu(jl,jk)  = pqenh(jl,jk)
             culu(jl,jk)  = 0.
            end if
            if ( jk .lt. ikt ) culab(jl,jk) = 0
          end if
        end do
      end do
      end if

      end do ! end all cycles

      return
      end subroutine cutypen

!-----------------------------------------------------------------
!    level 3 subroutines 'cuascn'
!-----------------------------------------------------------------
      subroutine cuascn &
     &    (klon, jst, jen,     klev,     klevp1,   klevm1,   ptenh,   &
     &     pqenh,    puen,     pven,     pten,     pqen,    &
     &     pqsen,    pgeo,     pgeoh,    pap,      paph,    &
     &     pqte,     pverv,    klwmin,   ldcum,    phcbase, &
     &     ktype,    klab,     ptu,      pqu,      plu,     &
     &     puu,      pvu,      pmfu,     pmfub,             &
     &     pmfus,    pmfuq,    pmful,    plude,    pdmfup,  &
     &     kcbot,    kctop,    kctop0,   kcum,     ztmst,   &
     &     pqsenh,   plglac,   lndj,     wup,      wbase,   &
     &     kdpl,     pmfude_rate)
      !$acc routine seq

      implicit none
!     this routine does the calculations for cloud ascents
!     for cumulus parameterization
!     m.tiedtke         e.c.m.w.f.     7/86 modif.  12/89
!     y.wang            iprc           11/01 modif.
!     c.zhang           iprc           05/12 modif.
!***purpose.
!   --------
!          to produce cloud ascents for cu-parametrization
!          (vertical profiles of t,q,l,u and v and corresponding
!           fluxes as well as precipitation rates)
!***interface
!   ---------
!          this routine is called from *cumastr*.
!***method.
!  --------
!          lift surface air dry-adiabatically to cloud base
!          and then calculate moist ascent for
!          entraining/detraining plume.
!          entrainment and detrainment rates differ for
!          shallow and deep cumulus convection.
!          in case there is no penetrative or shallow convection
!          check for possibility of mid level convection
!          (cloud base values calculated in *cubasmc*)
!***externals
!   ---------
!          *cuadjtqn* adjust t and q due to condensation in ascent
!          *cuentrn*  calculate entrainment/detrainment rates
!          *cubasmcn* calculate cloud base values for midlevel convection
!***reference
!   ---------
!          (tiedtke,1989)
!***input variables:
!       ptenh [ztenh] - environ temperature on half levels. (cuini)
!       pqenh [zqenh] - env. specific humidity on half levels. (cuini)
!       puen - environment wind u-component. (mssflx)
!       pven - environment wind v-component. (mssflx)
!       pten - environment temperature. (mssflx)
!       pqen - environment specific humidity. (mssflx)
!       pqsen - environment saturation specific humidity. (mssflx)
!       pgeo - geopotential. (mssflx)
!       pgeoh [zgeoh] - geopotential on half levels, (mssflx)
!       pap - pressure in pa.  (mssflx)
!       paph - pressure of half levels. (mssflx)
!       pqte - moisture convergence (delta q/delta t). (mssflx)
!       pverv - large scale vertical velocity (omega). (mssflx)
!       klwmin [ilwmin] - level of minimum omega. (cuini)
!       klab [ilab] - level label - 1: sub-cloud layer.
!                                   2: condensation level (cloud base)
!       pmfub [zmfub] - updraft mass flux at cloud base. (cumastr)
!***variables modified by cuasc:
!       ldcum - logical denoting profiles. (cubase)
!       ktype - convection type - 1: penetrative  (cumastr)
!                                 2: stratocumulus (cumastr)
!                                 3: mid-level  (cuasc)
!       ptu - cloud temperature.
!       pqu - cloud specific humidity.
!       plu - cloud liquid water (moisture condensed out)
!       puu [zuu] - cloud momentum u-component.
!       pvu [zvu] - cloud momentum v-component.
!       pmfu - updraft mass flux.
!       pmfus [zmfus] - updraft flux of dry static energy. (cubasmc)
!       pmfuq [zmfuq] - updraft flux of specific humidity.
!       pmful [zmful] - updraft flux of cloud liquid water.
!       plude - liquid water returned to environment by detrainment.
!       pdmfup [zmfup] -
!       kcbot - cloud base level. (cubase)
!       kctop - cloud top level
!       kctop0 [ictop0] - estimate of cloud top. (cumastr)
!       kcum [icum] - flag to control the call

!--- input arguments:
      real(kind=kind_phys):: zz_st   ! one store per element (nvfortran device dropped-store bug)
      integer,intent(in):: klev,klon,klevp1,klevm1
      integer,intent(in):: jst,jen   ! column range (gpu-port-mmm-ntiedtke)
      integer,intent(in),dimension(klon):: lndj
      integer,intent(in),dimension(klon):: klwmin
      integer,intent(in),dimension(klon):: kdpl

      real(kind=kind_phys),intent(in):: ztmst
      real(kind=kind_phys),intent(in),dimension(klon):: wbase
      real(kind=kind_phys),intent(in),dimension(klon,klev):: pten,pqen,pqsen,puen,pven,pqte,pverv
      real(kind=kind_phys),intent(in),dimension(klon,klev):: pap,pgeo
      real(kind=kind_phys),intent(in),dimension(klon,klevp1):: paph,pgeoh

!--- inout arguments:
      logical,intent(inout),dimension(klon):: ldcum

      integer,intent(inout):: kcum
      integer,intent(inout),dimension(klon):: kcbot,kctop,kctop0
      integer,intent(inout),dimension(klon,klev):: klab

      real(kind=kind_phys),intent(inout),dimension(klon):: phcbase
      real(kind=kind_phys),intent(inout),dimension(klon):: pmfub
      real(kind=kind_phys),intent(inout),dimension(klon,klev):: ptenh,pqenh,pqsenh
      real(kind=kind_phys),intent(inout),dimension(klon,klev):: ptu,pqu,plu,puu,pvu
      real(kind=kind_phys),intent(inout),dimension(klon,klev):: pmfu,pmfus,pmfuq,pmful,plude,pdmfup

!--- output arguments:
      integer,intent(out),dimension(klon):: ktype

      real(kind=kind_phys),intent(out),dimension(klon):: wup
      real(kind=kind_phys),intent(out),dimension(klon,klev):: plglac,pmfude_rate

!--- local variables and arrays:
      logical:: llo2,llo3

      integer:: jl,jk
      integer::ikb,icum,itopm2,ik,icall,is,jlm,jll

      real(kind=kind_phys):: zcons2,zfacbuo,zprcdgw,z_cwdrag,z_cldmax,z_cwifrac,z_cprc2
      real(kind=kind_phys):: zmftest,zmfmax,zqeen,zseen,zscde,zqude
      real(kind=kind_phys):: zmfusk,zmfuqk,zmfulk
      real(kind=kind_phys):: zbc,zbe,zkedke,zmfun,zwu,zprcon,zdt,zcbf,zzco
      real(kind=kind_phys):: zlcrit,zdfi,zc,zd,zint,zlnew,zvw,zvi,zalfaw,zrold
      real(kind=kind_phys):: zrnew,zz,zdmfeu,zdmfdu,dp
      real(kind=kind_phys):: zfac,zbuoc,zdkbuo,zdken,zvv,zarg,zchange,zxe,zxs,zdshrd
      real(kind=kind_phys):: atop1,atop2,abot


!--------------------------------
!*    1.       specify parameters
!--------------------------------
      zcons2=3./(g*ztmst)
      zfacbuo = 0.5/(1.+0.5)
      zprcdgw = cprcon*zrg
      z_cldmax = 5.e-3
      z_cwifrac = 0.5
      z_cprc2 = 0.5
      z_cwdrag = (3.0/8.0)*0.506/0.2
!---------------------------------
!     2.        set default values
!---------------------------------
      llo3 = .false.
      do jl=jst,jen
        ws_asc_zluold(jl)=0.
        wup(jl)=0.
        ws_asc_zdpmean(jl)=0.
        ws_asc_zoentr(jl)=0.
        if(.not.ldcum(jl)) then
          ktype(jl)=0
          kcbot(jl) = -1
          pmfub(jl) = 0.
          pqu(jl,klev) = 0.
        end if
      end do

 ! initialize variout quantities
      do jk=1,klev
      do jl=jst,jen
          if(jk.ne.kcbot(jl)) plu(jl,jk)=0.
          pmfu(jl,jk)=0.
          pmfus(jl,jk)=0.
          pmfuq(jl,jk)=0.
          pmful(jl,jk)=0.
          plude(jl,jk)=0.
          plglac(jl,jk)=0.
          pdmfup(jl,jk)=0.
          ws_asc_zlrain(jl,jk)=0.
          ws_asc_zbuo(jl,jk)=0.
          ws_asc_kup(jl,jk)=0.
          ws_asc_pdmfen(jl,jk) = 0.
          pmfude_rate(jl,jk) = 0.
          if(.not.ldcum(jl).or.ktype(jl).eq.3) klab(jl,jk)=0
          if(.not.ldcum(jl).and.paph(jl,jk).lt.4.e4) kctop0(jl)=jk
      end do
      end do

      do jl = jst,jen
        if ( ktype(jl) == 3 ) ldcum(jl) = .false.
      end do
!------------------------------------------------
!     3.0      initialize values at cloud base level
!------------------------------------------------
      do jl=jst,jen
        kctop(jl)=kcbot(jl)
        if(ldcum(jl)) then
          ikb = kcbot(jl)
          ws_asc_kup(jl,ikb) = 0.5*wbase(jl)**2
          pmfu(jl,ikb) = pmfub(jl)
          pmfus(jl,ikb) = pmfub(jl)*(cpd*ptu(jl,ikb)+pgeoh(jl,ikb))
          pmfuq(jl,ikb) = pmfub(jl)*pqu(jl,ikb)
          pmful(jl,ikb) = pmfub(jl)*plu(jl,ikb)
        end if
      end do
!
!-----------------------------------------------------------------
!     4.       do ascent: subcloud layer (klab=1) ,clouds (klab=2)
!              by doing first dry-adiabatic ascent and then
!              by adjusting t,q and l accordingly in *cuadjtqn*,
!              then check for buoyancy and set flags accordingly
!-----------------------------------------------------------------
!
      do jk=klevm1,3,-1
!             specify cloud base values for midlevel convection
!             in *cubasmc* in case there is not already convection
! ---------------------------------------------------------------------
      ik=jk
      call cubasmcn&
     &    (klon, jst, jen,     klev,     klevm1,   ik,      pten,          &
     &     pqen,     pqsen,    puen,     pven,    pverv,         &
     &     pgeo,     pgeoh,    ldcum,    ktype,   klab,  ws_asc_zlrain, &
     &     pmfu,     pmfub,    kcbot,    ptu,                    &
     &     pqu,      plu,      puu,      pvu,      pmfus,        &
     &     pmfuq,    pmful,    pdmfup)
      is = 0
      jlm = 0
      do jl = jst,jen
        ws_asc_loflag(jl) = .false.
        ws_asc_zprecip(jl) = 0.
        ws_asc_llo1(jl) = .false.
        is = is + klab(jl,jk+1)
        if ( klab(jl,jk+1) == 0 ) klab(jl,jk) = 0
        if ( (ldcum(jl) .and. klab(jl,jk+1) == 2) .or.   &
             (ktype(jl) == 3 .and. klab(jl,jk+1) == 1) ) then
          ws_asc_loflag(jl) = .true.
          jlm = jlm + 1
          ws_asc_jlx(jst-1+jlm) = jl   ! list in slots jst.. (one column per GPU thread)
        end if
        ws_asc_zph(jl) = paph(jl,jk)
        if ( ktype(jl) == 3 .and. jk == kcbot(jl) ) then
          zmfmax = (paph(jl,jk)-paph(jl,jk-1))*zcons2
          if ( pmfub(jl) > zmfmax ) then
            zfac = zmfmax/pmfub(jl)
            pmfu(jl,jk+1) = pmfu(jl,jk+1)*zfac
            pmfus(jl,jk+1) = pmfus(jl,jk+1)*zfac
            pmfuq(jl,jk+1) = pmfuq(jl,jk+1)*zfac
            pmfub(jl) = zmfmax
          end if
          pmfub(jl)=min(pmfub(jl),zmfmax)
        end if
      end do

      if(is.gt.0) llo3 = .true.
!
!*     specify entrainment rates in *cuentr*
! -------------------------------------
      ik=jk
      call cuentrn(klon, jst, jen,klev,ik,kcbot,ldcum,llo3, &
                  pgeoh,pmfu,ws_asc_zdmfen,ws_asc_zdmfde)
!
!      do adiabatic ascent for entraining/detraining plume
      if(llo3) then
! -------------------------------------------------------
!
        do jl = jst,jen
          ws_asc_zqold(jl) = 0.
        end do
        do jll = 1 , jlm
          jl = ws_asc_jlx(jst-1+jll)
          ws_asc_zdmfde(jl) = min(ws_asc_zdmfde(jl),0.75*pmfu(jl,jk+1))
          if ( jk == kcbot(jl) ) then
            zz_st = -1.75e-3*(min(1._kind_phys,pqen(jl,jk)/pqsen(jl,jk)) - &
                         1.)*(pgeoh(jl,jk)-pgeoh(jl,jk+1))*zrg
            zz_st = min(0.4_kind_phys,zz_st)*pmfu(jl,jk+1)
            ws_asc_zoentr(jl) = zz_st
          end if
          if ( jk < kcbot(jl) ) then
            zmfmax = (paph(jl,jk)-paph(jl,jk-1))*zcons2
            zxs = max(pmfu(jl,jk+1)-zmfmax,0.)
            wup(jl) = wup(jl) + ws_asc_kup(jl,jk+1)*(pap(jl,jk+1)-pap(jl,jk))
            ws_asc_zdpmean(jl) = ws_asc_zdpmean(jl) + pap(jl,jk+1) - pap(jl,jk)
            ws_asc_zdmfen(jl) = ws_asc_zoentr(jl)
            if ( ktype(jl) >= 2 ) then
              ws_asc_zdmfen(jl) = 2.0*ws_asc_zdmfen(jl)
              ws_asc_zdmfde(jl) = ws_asc_zdmfen(jl)
            end if
            ws_asc_zdmfde(jl) = ws_asc_zdmfde(jl) * &
                         (1.6-min(1._kind_phys,pqen(jl,jk)/pqsen(jl,jk)))
            zmftest = pmfu(jl,jk+1) + ws_asc_zdmfen(jl) - ws_asc_zdmfde(jl)
            zchange = max(zmftest-zmfmax,0.)
            zxe = max(zchange-zxs,0.)
            ws_asc_zdmfen(jl) = ws_asc_zdmfen(jl) - zxe
            zchange = zchange - zxe
            ws_asc_zdmfde(jl) = ws_asc_zdmfde(jl) + zchange
          end if
          ws_asc_pdmfen(jl,jk) = ws_asc_zdmfen(jl) - ws_asc_zdmfde(jl)
          pmfu(jl,jk) = pmfu(jl,jk+1) + ws_asc_zdmfen(jl) - ws_asc_zdmfde(jl)
          zqeen = pqenh(jl,jk+1)*ws_asc_zdmfen(jl)
          zseen = (cpd*ptenh(jl,jk+1)+pgeoh(jl,jk+1))*ws_asc_zdmfen(jl)
          zscde = (cpd*ptu(jl,jk+1)+pgeoh(jl,jk+1))*ws_asc_zdmfde(jl)
          zqude = pqu(jl,jk+1)*ws_asc_zdmfde(jl)
          plude(jl,jk) = plu(jl,jk+1)*ws_asc_zdmfde(jl)
          zmfusk = pmfus(jl,jk+1) + zseen - zscde
          zmfuqk = pmfuq(jl,jk+1) + zqeen - zqude
          zmfulk = pmful(jl,jk+1) - plude(jl,jk)
          plu(jl,jk) = zmfulk*(1./max(cmfcmin,pmfu(jl,jk)))
          pqu(jl,jk) = zmfuqk*(1./max(cmfcmin,pmfu(jl,jk)))
          zz_st = (zmfusk * &
            (1./max(cmfcmin,pmfu(jl,jk)))-pgeoh(jl,jk))*rcpd
          zz_st = max(100._kind_phys,zz_st)
          zz_st = min(400._kind_phys,zz_st)
          ptu(jl,jk) = zz_st
          ws_asc_zqold(jl) = pqu(jl,jk)
          ws_asc_zlrain(jl,jk) = ws_asc_zlrain(jl,jk+1)*(pmfu(jl,jk+1)-ws_asc_zdmfde(jl)) * &
                          (1./max(cmfcmin,pmfu(jl,jk)))
          ws_asc_zluold(jl) = plu(jl,jk)
        end do
! reset to environmental values if below departure level
        do jl = jst,jen
          if ( jk > kdpl(jl) ) then
            ptu(jl,jk) = ptenh(jl,jk)
            pqu(jl,jk) = pqenh(jl,jk)
            plu(jl,jk) = 0.
            ws_asc_zluold(jl) = plu(jl,jk)
          end if
        end do
!*             do corrections for moist ascent
!*             by adjusting t,q and l in *cuadjtq*
!------------------------------------------------
      ik=jk
      icall=1
!
      if ( jlm > 0 ) then
        call cuadjtqn(klon, jst, jen,klev,ik,ws_asc_zph,ptu,pqu,ws_asc_loflag,icall)
      end if
! compute the upfraft speed in cloud layer
        do jll = 1 , jlm
          jl = ws_asc_jlx(jst-1+jll)
          if ( pqu(jl,jk) /= ws_asc_zqold(jl) ) then
            plglac(jl,jk) = plu(jl,jk) * &
                           ((1.-foealfa(ptu(jl,jk)))- &
                            (1.-foealfa(ptu(jl,jk+1))))
            ptu(jl,jk) = ptu(jl,jk) + ralfdcp*plglac(jl,jk)
          end if
        end do
        do jll = 1 , jlm
          jl = ws_asc_jlx(jst-1+jll)
          if ( pqu(jl,jk) /= ws_asc_zqold(jl) ) then
            klab(jl,jk) = 2
            plu(jl,jk) = plu(jl,jk) + ws_asc_zqold(jl) - pqu(jl,jk)
            zbc = ptu(jl,jk)*(1.+vtmpc1*pqu(jl,jk)-plu(jl,jk+1) - &
              ws_asc_zlrain(jl,jk+1))
            zbe = ptenh(jl,jk)*(1.+vtmpc1*pqenh(jl,jk))
            ws_asc_zbuo(jl,jk) = zbc - zbe
! set flags for the case of midlevel convection
            if ( ktype(jl) == 3 .and. klab(jl,jk+1) == 1 ) then
              if ( ws_asc_zbuo(jl,jk) > -0.5 ) then
                ldcum(jl) = .true.
                kctop(jl) = jk
                ws_asc_kup(jl,jk) = 0.5
              else
                klab(jl,jk) = 0
                pmfu(jl,jk) = 0.
                plude(jl,jk) = 0.
                plu(jl,jk) = 0.
              end if
            end if
            if ( klab(jl,jk+1) == 2 ) then
              if ( ws_asc_zbuo(jl,jk) < 0. ) then
                ptenh(jl,jk) = 0.5*(pten(jl,jk)+pten(jl,jk-1))
                pqenh(jl,jk) = 0.5*(pqen(jl,jk)+pqen(jl,jk-1))
                ws_asc_zbuo(jl,jk) = zbc - ptenh(jl,jk)*(1.+vtmpc1*pqenh(jl,jk))
              end if
              zbuoc = (ws_asc_zbuo(jl,jk) / &
                (ptenh(jl,jk)*(1.+vtmpc1*pqenh(jl,jk)))+ws_asc_zbuo(jl,jk+1) / &
                (ptenh(jl,jk+1)*(1.+vtmpc1*pqenh(jl,jk+1))))*0.5
              zdkbuo = (pgeoh(jl,jk)-pgeoh(jl,jk+1))*zfacbuo*zbuoc
! mixing and "pressure" gradient term in upper troposphere
              if ( ws_asc_zdmfen(jl) > 0. ) then
                zdken = min(1._kind_phys,(1.+z_cwdrag)*ws_asc_zdmfen(jl) / &
                        max(cmfcmin,pmfu(jl,jk+1)))
              else
                zdken = min(1._kind_phys,(1.+z_cwdrag)*ws_asc_zdmfde(jl) / &
                        max(cmfcmin,pmfu(jl,jk+1)))
              end if
              ws_asc_kup(jl,jk) = (ws_asc_kup(jl,jk+1)*(1.-zdken)+zdkbuo) / &
                           (1.+zdken)
              if ( ws_asc_zbuo(jl,jk) < 0. ) then
                zkedke = ws_asc_kup(jl,jk)/max(1.e-10_kind_phys,ws_asc_kup(jl,jk+1))
                zkedke = max(0._kind_phys,min(1._kind_phys,zkedke))
                zmfun = sqrt(zkedke)*pmfu(jl,jk+1)
                ws_asc_zdmfde(jl) = max(ws_asc_zdmfde(jl),pmfu(jl,jk+1)-zmfun)
                plude(jl,jk) = plu(jl,jk+1)*ws_asc_zdmfde(jl)
                pmfu(jl,jk) = pmfu(jl,jk+1) + ws_asc_zdmfen(jl) - ws_asc_zdmfde(jl)
              end if
              if ( ws_asc_zbuo(jl,jk) > -0.2  ) then
                ikb = kcbot(jl)
                zz_st = 1.75e-3*(0.3-(min(1._kind_phys,pqen(jl,jk-1) /    &
                  pqsen(jl,jk-1))-1.))*(pgeoh(jl,jk-1)-pgeoh(jl,jk)) * &
                  zrg*min(1._kind_phys,pqsen(jl,jk)/pqsen(jl,ikb))**3
                zz_st = min(0.4_kind_phys,zz_st)*pmfu(jl,jk)
                ws_asc_zoentr(jl) = zz_st
              else
                ws_asc_zoentr(jl) = 0.
              end if
! erase values if below departure level
              if ( jk > kdpl(jl) ) then
                pmfu(jl,jk) = pmfu(jl,jk+1)
                ws_asc_kup(jl,jk) = 0.5
              end if
              if ( ws_asc_kup(jl,jk) > 0. .and. pmfu(jl,jk) > 0. ) then
                kctop(jl) = jk
                ws_asc_llo1(jl) = .true.
              else
                klab(jl,jk) = 0
                pmfu(jl,jk) = 0.
                ws_asc_kup(jl,jk) = 0.
                ws_asc_zdmfde(jl) = pmfu(jl,jk+1)
                plude(jl,jk) = plu(jl,jk+1)*ws_asc_zdmfde(jl)
              end if
! save detrainment rates for updraught
              if ( pmfu(jl,jk+1) > 0. ) pmfude_rate(jl,jk) = ws_asc_zdmfde(jl)
            end if
          else if ( ktype(jl) == 2 .and. pqu(jl,jk) == ws_asc_zqold(jl) ) then
            klab(jl,jk) = 0
            pmfu(jl,jk) = 0.
            ws_asc_kup(jl,jk) = 0.
            ws_asc_zdmfde(jl) = pmfu(jl,jk+1)
            plude(jl,jk) = plu(jl,jk+1)*ws_asc_zdmfde(jl)
            pmfude_rate(jl,jk) = ws_asc_zdmfde(jl)
          end if
        end do

        do jl = jst,jen
          if ( ws_asc_llo1(jl) ) then
! conversions only proceeds if plu is greater than a threshold liquid water
! content of 0.3 g/kg over water and 0.5 g/kg over land to prevent precipitation
! generation from small water contents.
            if ( lndj(jl).eq.1 ) then
              zdshrd = 5.e-4
            else
              zdshrd = 3.e-4
            end if
            ikb=kcbot(jl)
            if ( plu(jl,jk) > zdshrd )then
              zwu = min(15.0_kind_phys,sqrt(2.*max(0.1_kind_phys,ws_asc_kup(jl,jk+1))))
              zprcon = zprcdgw/(0.75*zwu)
! PARAMETERS FOR BERGERON-FINDEISEN PROCESS (T < -5C)
              zdt = min(rtber-rtice,max(rtber-ptu(jl,jk),0.))
              zcbf = 1. + z_cprc2*sqrt(zdt)
              zzco = zprcon*zcbf
              zlcrit = zdshrd/zcbf
              zdfi = pgeoh(jl,jk) - pgeoh(jl,jk+1)
              zc = (plu(jl,jk)-ws_asc_zluold(jl))
              zarg = (plu(jl,jk)/zlcrit)**2
              if ( zarg < 25.0 ) then
                zd = zzco*(1.-exp(-zarg))*zdfi
              else
                zd = zzco*zdfi
              end if
              zint = exp(-zd)
              zlnew = ws_asc_zluold(jl)*zint + zc/zd*(1.-zint)
              zlnew = max(0._kind_phys,min(plu(jl,jk),zlnew))
              zlnew = min(z_cldmax,zlnew)
              ws_asc_zprecip(jl) = max(0._kind_phys,ws_asc_zluold(jl)+zc-zlnew)
              pdmfup(jl,jk) = ws_asc_zprecip(jl)*pmfu(jl,jk)
              ws_asc_zlrain(jl,jk) = ws_asc_zlrain(jl,jk) + ws_asc_zprecip(jl)
              plu(jl,jk) = zlnew
            end if
          end if
        end do
        do jl = jst, jen
          if ( ws_asc_llo1(jl) ) then
            if ( ws_asc_zlrain(jl,jk) > 0. ) then
              zvw = 21.18*ws_asc_zlrain(jl,jk)**0.2
              zvi = z_cwifrac*zvw
              zalfaw = foealfa(ptu(jl,jk))
              zvv = zalfaw*zvw + (1.-zalfaw)*zvi
              zrold = ws_asc_zlrain(jl,jk) - ws_asc_zprecip(jl)
              zc = ws_asc_zprecip(jl)
              zwu = min(15.0_kind_phys,sqrt(2.*max(0.1_kind_phys,ws_asc_kup(jl,jk))))
              zd = zvv/zwu
              zint = exp(-zd)
              zrnew = zrold*zint + zc/zd*(1.-zint)
              zrnew = max(0._kind_phys,min(ws_asc_zlrain(jl,jk),zrnew))
              ws_asc_zlrain(jl,jk) = zrnew
            end if
          end if
        end do
        do jll = 1 , jlm
          jl = ws_asc_jlx(jst-1+jll)
          pmful(jl,jk) = plu(jl,jk)*pmfu(jl,jk)
          pmfus(jl,jk) = (cpd*ptu(jl,jk)+pgeoh(jl,jk))*pmfu(jl,jk)
          pmfuq(jl,jk) = pqu(jl,jk)*pmfu(jl,jk)
        end do
      end if
    end do
!----------------------------------------------------------------------
! 5.       final calculations
! ------------------
      do jl = jst,jen
       if ( kctop(jl) == -1 ) ldcum(jl) = .false.
        kcbot(jl) = max(kcbot(jl),kctop(jl))
        if ( ldcum(jl) ) then
          zz_st = wup(jl)
          zz_st = max(1.e-2_kind_phys,zz_st/max(1._kind_phys,ws_asc_zdpmean(jl)))
          zz_st = sqrt(2.*zz_st)
          wup(jl) = zz_st
        end if
      end do

      return
      end subroutine cuascn
!---------------------------------------------------------
!  level 3 souroutines
!--------------------------------------------------------
      subroutine cudlfsn   &
     &    (klon, jst, jen,     klev,                              &
     &     kcbot,    kctop,    lndj,   ldcum,           &
     &     ptenh,    pqenh,    puen,     pven,          &
     &     pten,     pqsen,    pgeo,                    &
     &     pgeoh,    paph,     ptu,      pqu,      plu, &
     &     puu,      pvu,      pmfub,    prfl,          &
     &     ptd,      pqd,      pud,      pvd,           &
     &     pmfd,     pmfds,    pmfdq,    pdmfdp,        &
     &     kdtop,    lddraf)
      !$acc routine seq

!          this routine calculates level of free sinking for
!          cumulus downdrafts and specifies t,q,u and v values

!          m.tiedtke         e.c.m.w.f.    12/86 modif. 12/89

!          purpose.
!          --------
!          to produce lfs-values for cumulus downdrafts
!          for massflux cumulus parameterization

!          interface
!          ---------
!          this routine is called from *cumastr*.
!          input are environmental values of t,q,u,v,p,phi
!          and updraft values t,q,u and v and also
!          cloud base massflux and cu-precipitation rate.
!          it returns t,q,u and v values and massflux at lfs.
!          method.

!          check for negative buoyancy of air of equal parts of
!          moist environmental air and cloud air.

!     parameter     description                                   units
!     ---------     -----------                                   -----
!     input parameters (integer):

!    *klon*         number of grid points per packet
!    *klev*         number of levels
!    *kcbot*        cloud base level
!    *kctop*        cloud top level

!    input parameters (logical):

!    *lndj*       land sea mask (1 for land)
!    *ldcum*        flag: .true. for convective points

!    input parameters (real):

!    *ptenh*        env. temperature (t+1) on half levels          k
!    *pqenh*        env. spec. humidity (t+1) on half levels     kg/kg
!    *puen*         provisional environment u-velocity (t+1)      m/s
!    *pven*         provisional environment v-velocity (t+1)      m/s
!    *pten*         provisional environment temperature (t+1)       k
!    *pqsen*        environment spec. saturation humidity (t+1)   kg/kg
!    *pgeo*         geopotential                                  m2/s2
!    *pgeoh*        geopotential on half levels                  m2/s2
!    *paph*         provisional pressure on half levels           pa
!    *ptu*          temperature in updrafts                        k
!    *pqu*          spec. humidity in updrafts                   kg/kg
!    *plu*          liquid water content in updrafts             kg/kg
!    *puu*          u-velocity in updrafts                        m/s
!    *pvu*          v-velocity in updrafts                        m/s
!    *pmfub*        massflux in updrafts at cloud base           kg/(m2*s)

!    updated parameters (real):

!    *prfl*         precipitation rate                           kg/(m2*s)

!    output parameters (real):

!    *ptd*          temperature in downdrafts                      k
!    *pqd*          spec. humidity in downdrafts                 kg/kg
!    *pud*          u-velocity in downdrafts                      m/s
!    *pvd*          v-velocity in downdrafts                      m/s
!    *pmfd*         massflux in downdrafts                       kg/(m2*s)
!    *pmfds*        flux of dry static energy in downdrafts       j/(m2*s)
!    *pmfdq*        flux of spec. humidity in downdrafts         kg/(m2*s)
!    *pdmfdp*       flux difference of precip. in downdrafts     kg/(m2*s)

!    output parameters (integer):

!    *kdtop*        top level of downdrafts

!    output parameters (logical):

!    *lddraf*       .true. if downdrafts exist

!          externals
!          ---------
!          *cuadjtq* for calculating wet bulb t and q at lfs
!----------------------------------------------------------------------

      implicit none

!--- input arguments:
      integer,intent(in):: klon
      integer,intent(in):: jst,jen   ! column range (gpu-port-mmm-ntiedtke)
      logical,intent(in),dimension(klon):: ldcum

      integer,intent(in):: klev
      integer,intent(in),dimension(klon):: lndj
      integer,intent(in),dimension(klon):: kcbot,kctop

      real(kind=kind_phys),intent(in),dimension(klon):: pmfub
      real(kind=kind_phys),intent(in),dimension(klon,klev):: pten,pqsen,pgeo,puen,pven
      real(kind=kind_phys),intent(in),dimension(klon,klev):: ptenh,pqenh
      real(kind=kind_phys),intent(in),dimension(klon,klev):: ptu,pqu,puu,pvu,plu
      real(kind=kind_phys),intent(in),dimension(klon,klev+1):: pgeoh,paph

!--- inout arguments:
      real(kind=kind_phys),intent(inout),dimension(klon):: prfl
      real(kind=kind_phys),intent(inout),dimension(klon,klev):: pud,pvd

!--- output arguments:
      logical,intent(out),dimension(klon):: lddraf
      integer,intent(out),dimension(klon):: kdtop

      real(kind=kind_phys),intent(out),dimension(klon,klev):: ptd,pqd,pmfd,pmfds,pmfdq,pdmfdp

!--- local variables and arrays:
      integer:: jl,jk
      integer:: is,ik,icall,ike

      real(kind=kind_phys):: zhsk,zttest,zqtest,zbuo,zmftop

!----------------------------------------------------------------------

!     1.           set default values for downdrafts
!                  ---------------------------------
      do jl=jst,jen
        lddraf(jl)=.false.
        kdtop(jl)=klev+1
        ws_dlf_ikhsmin(jl)=klev+1
        ws_dlf_zhsmin(jl)=1.e8
      enddo
!----------------------------------------------------------------------

!     2.           determine level of free sinking:
!                  downdrafts shall start at model level of minimum
!                  of saturation moist static energy or below
!                  respectively

!                  for every point and proceed as follows:

!                    (1) determine level of minimum of hs
!                    (2) determine wet bulb environmental t and q
!                    (3) do mixing with cumulus cloud air
!                    (4) check for negative buoyancy
!                    (5) if buoyancy>0 repeat (2) to (4) for next
!                        level below

!                  the assumption is that air of downdrafts is mixture
!                  of 50% cloud air + 50% environmental air at wet bulb
!                  temperature (i.e. which became saturated due to
!                  evaporation of rain and cloud water)
!                  ----------------------------------------------------
      do jk=3,klev-2
         do jl=jst,jen
           zhsk=cpd*pten(jl,jk)+pgeo(jl,jk) +  &
     &         foelhm(pten(jl,jk))*pqsen(jl,jk)
           if(zhsk .lt. ws_dlf_zhsmin(jl)) then
              ws_dlf_zhsmin(jl) = zhsk
              ws_dlf_ikhsmin(jl)= jk
           end if
         end do
      end do


      ike=klev-3
      do jk=3,ike

!     2.1          calculate wet-bulb temperature and moisture
!                  for environmental air in *cuadjtq*
!                  -------------------------------------------
        is=0
        do jl=jst,jen
          ws_dlf_ztenwb(jl,jk)=ptenh(jl,jk)
          ws_dlf_zqenwb(jl,jk)=pqenh(jl,jk)
          ws_dlf_zph(jl)=paph(jl,jk)
          ws_dlf_llo2(jl)=ldcum(jl).and.prfl(jl).gt.0..and..not.lddraf(jl).and.   &
     &     (jk.lt.kcbot(jl).and.jk.gt.kctop(jl)).and. jk.ge.ws_dlf_ikhsmin(jl)
          if(ws_dlf_llo2(jl))then
            is=is+1
          endif
        enddo
        if(is.eq.0) cycle

        ik=jk
        icall=2
        call cuadjtqn                                           &
     &   ( klon, jst, jen, klev, ik, ws_dlf_zph, ws_dlf_ztenwb, ws_dlf_zqenwb, ws_dlf_llo2, icall)

!     2.2          do mixing of cumulus and environmental air
!                  and check for negative buoyancy.
!                  then set values for downdraft at lfs.
!                  ----------------------------------------
        do jl=jst,jen
          if(ws_dlf_llo2(jl)) then
            zttest=0.5*(ptu(jl,jk)+ws_dlf_ztenwb(jl,jk))
            zqtest=0.5*(pqu(jl,jk)+ws_dlf_zqenwb(jl,jk))
            zbuo=zttest*(1.+vtmpc1  *zqtest)-                    &
     &       ptenh(jl,jk)*(1.+vtmpc1  *pqenh(jl,jk))
            ws_dlf_zcond(jl)=pqenh(jl,jk)-ws_dlf_zqenwb(jl,jk)
            zmftop=-cmfdeps*pmfub(jl)
            if(zbuo.lt.0..and.prfl(jl).gt.10.*zmftop*ws_dlf_zcond(jl)) then
              kdtop(jl)=jk
              lddraf(jl)=.true.
              ptd(jl,jk)=zttest
              pqd(jl,jk)=zqtest
              pmfd(jl,jk)=zmftop
              pmfds(jl,jk)=pmfd(jl,jk)*(cpd*ptd(jl,jk)+pgeoh(jl,jk))
              pmfdq(jl,jk)=pmfd(jl,jk)*pqd(jl,jk)
              pdmfdp(jl,jk-1)=-0.5*pmfd(jl,jk)*ws_dlf_zcond(jl)
              prfl(jl)=prfl(jl)+pdmfdp(jl,jk-1)
            endif
          endif
        enddo

      enddo

      return
      end subroutine cudlfsn

!---------------------------------------------------------
!  level 3 souroutines
!--------------------------------------------------------
!**********************************************
!       subroutine cuddrafn
!**********************************************
       subroutine cuddrafn                               &
     &   ( klon, jst, jen,     klev,    lddraf                     &
     &   , ptenh,    pqenh,    puen,     pven            &
     &   , pgeo,     pgeoh,    paph,     prfl            &
     &   , ptd,      pqd,      pud,      pvd,      pmfu  &
     &   , pmfd,     pmfds,    pmfdq,    pdmfdp,   pmfdde_rate )
      !$acc routine seq

!          this routine calculates cumulus downdraft descent

!          m.tiedtke         e.c.m.w.f.    12/86 modif. 12/89

!          purpose.
!          --------
!          to produce the vertical profiles for cumulus downdrafts
!          (i.e. t,q,u and v and fluxes)

!          interface
!          ---------

!          this routine is called from *cumastr*.
!          input is t,q,p,phi,u,v at half levels.
!          it returns fluxes of s,q and evaporation rate
!          and u,v at levels where downdraft occurs

!          method.
!          --------
!          calculate moist descent for entraining/detraining plume by
!          a) moving air dry-adiabatically to next level below and
!          b) correcting for evaporation to obtain saturated state.

!     parameter     description                                   units
!     ---------     -----------                                   -----
!     input parameters (integer):

!    *klon*         number of grid points per packet
!    *klev*         number of levels

!    input parameters (logical):

!    *lddraf*       .true. if downdrafts exist

!    input parameters (real):

!    *ptenh*        env. temperature (t+1) on half levels          k
!    *pqenh*        env. spec. humidity (t+1) on half levels     kg/kg
!    *puen*         provisional environment u-velocity (t+1)      m/s
!    *pven*         provisional environment v-velocity (t+1)      m/s
!    *pgeo*         geopotential                                  m2/s2
!    *paph*         provisional pressure on half levels           pa
!    *pmfu*         massflux updrafts                           kg/(m2*s)

!    updated parameters (real):

!    *prfl*         precipitation rate                           kg/(m2*s)

!    output parameters (real):

!    *ptd*          temperature in downdrafts                      k
!    *pqd*          spec. humidity in downdrafts                 kg/kg
!    *pud*          u-velocity in downdrafts                      m/s
!    *pvd*          v-velocity in downdrafts                      m/s
!    *pmfd*         massflux in downdrafts                       kg/(m2*s)
!    *pmfds*        flux of dry static energy in downdrafts       j/(m2*s)
!    *pmfdq*        flux of spec. humidity in downdrafts         kg/(m2*s)
!    *pdmfdp*       flux difference of precip. in downdrafts     kg/(m2*s)

!          externals
!          ---------
!          *cuadjtq* for adjusting t and q due to evaporation in
!          saturated descent
!----------------------------------------------------------------------
      implicit none

!--- input arguments:
      real(kind=kind_phys):: zz_st   ! one store per element (nvfortran device dropped-store bug)
      integer,intent(in)::klon
      integer,intent(in):: jst,jen   ! column range (gpu-port-mmm-ntiedtke)
      logical,intent(in),dimension(klon):: lddraf

      integer,intent(in)::klev

      real(kind=kind_phys),intent(in),dimension(klon,klev):: ptenh,pqenh,puen,pven
      real(kind=kind_phys),intent(in),dimension(klon,klev):: pgeo,pmfu
      real(kind=kind_phys),intent(in),dimension(klon,klev+1):: pgeoh,paph

!--- inout arguments:
      real(kind=kind_phys),intent(inout),dimension(klon):: prfl
      real(kind=kind_phys),intent(inout),dimension(klon,klev):: ptd,pqd,pud,pvd
      real(kind=kind_phys),intent(inout),dimension(klon,klev):: pmfd,pmfds,pmfdq,pdmfdp

!--- output arguments:
      real(kind=kind_phys),intent(inout),dimension(klon,klev):: pmfdde_rate

!--- local variables and arrays:
      logical:: llo1

      integer::  jl,jk
      integer::  is,ik,icall,ike

      real(kind=kind_phys):: zentr,zdz,zzentr,zseen,zqeen,zsdde,zqdde,zdmfdp
      real(kind=kind_phys):: zmfdsk,zmfdqk,zbuo,zrain,zbuoyz,zmfduk,zmfdvk

!----------------------------------------------------------------------
!     1.           calculate moist descent for cumulus downdraft by
!                     (a) calculating entrainment/detrainment rates,
!                         including organized entrainment dependent on
!                         negative buoyancy and assuming
!                         linear decrease of massflux in pbl
!                     (b) doing moist descent - evaporative cooling
!                         and moistening is calculated in *cuadjtq*
!                     (c) checking for negative buoyancy and
!                         specifying final t,q,u,v and downward fluxes
!                    -------------------------------------------------
      do jl=jst,jen
        ws_ddr_zoentr(jl)=0.
        ws_ddr_zbuoy(jl)=0.
        ws_ddr_zdmfen(jl)=0.
        ws_ddr_zdmfde(jl)=0.
      enddo

      do jk=klev,1,-1
       do jl=jst,jen
         pmfdde_rate(jl,jk) = 0.
         if((paph(jl,klev+1)-paph(jl,jk)).lt. 60.e2) ws_ddr_itopde(jl) = jk
       end do
      end do

      do jk=3,klev
        is=0
        do jl=jst,jen
          ws_ddr_zph(jl)=paph(jl,jk)
          ws_ddr_llo2(jl)=lddraf(jl).and.pmfd(jl,jk-1).lt.0.
          if(ws_ddr_llo2(jl)) then
            is=is+1
          endif
        enddo
        if(is.eq.0) cycle

        do jl=jst,jen
          if(ws_ddr_llo2(jl)) then
            zentr = entrdd*pmfd(jl,jk-1)*(pgeoh(jl,jk-1)-pgeoh(jl,jk))*zrg
            ws_ddr_zdmfen(jl)=zentr
            ws_ddr_zdmfde(jl)=zentr
          endif
        enddo
 
        do jl=jst,jen
          if(ws_ddr_llo2(jl)) then
          if(jk.gt.ws_ddr_itopde(jl)) then
            ws_ddr_zdmfen(jl)=0.
            ws_ddr_zdmfde(jl)=pmfd(jl,ws_ddr_itopde(jl))*                    &
     &       (paph(jl,jk)-paph(jl,jk-1))/                  &
     &       (paph(jl,klev+1)-paph(jl,ws_ddr_itopde(jl)))
          endif
          endif
        enddo

        do jl=jst,jen
          if(ws_ddr_llo2(jl)) then
          if(jk.le.ws_ddr_itopde(jl)) then
            zdz=-(pgeoh(jl,jk-1)-pgeoh(jl,jk))*zrg
            zzentr=ws_ddr_zoentr(jl)*zdz*pmfd(jl,jk-1)
            zz_st=ws_ddr_zdmfen(jl)
            zz_st=zz_st+zzentr
            zz_st=max(zz_st,0.3*pmfd(jl,jk-1))
            zz_st=max(zz_st,-0.75*pmfu(jl,jk)-   &
   &         (pmfd(jl,jk-1)-ws_ddr_zdmfde(jl)))
            zz_st=min(zz_st,0.)
            ws_ddr_zdmfen(jl) = zz_st
          endif
          endif
        enddo

        do jl=jst,jen
          if(ws_ddr_llo2(jl)) then
            pmfd(jl,jk)=pmfd(jl,jk-1)+ws_ddr_zdmfen(jl)-ws_ddr_zdmfde(jl)
            zseen=(cpd*ptenh(jl,jk-1)+pgeoh(jl,jk-1))*ws_ddr_zdmfen(jl)
            zqeen=pqenh(jl,jk-1)*ws_ddr_zdmfen(jl)
            zsdde=(cpd*ptd(jl,jk-1)+pgeoh(jl,jk-1))*ws_ddr_zdmfde(jl)
            zqdde=pqd(jl,jk-1)*ws_ddr_zdmfde(jl)
            zmfdsk=pmfds(jl,jk-1)+zseen-zsdde
            zmfdqk=pmfdq(jl,jk-1)+zqeen-zqdde
            pqd(jl,jk)=zmfdqk*(1./min(-cmfcmin,pmfd(jl,jk)))
            zz_st=(zmfdsk*(1./min(-cmfcmin,pmfd(jl,jk)))-&
     &                  pgeoh(jl,jk))*rcpd
            zz_st=min(400._kind_phys,zz_st)
            zz_st=max(100._kind_phys,zz_st)
            ptd(jl,jk) = zz_st
            ws_ddr_zcond(jl)=pqd(jl,jk)
          endif
        enddo

        ik=jk
        icall=2
        call cuadjtqn(klon, jst, jen, klev, ik, ws_ddr_zph, ptd, pqd, ws_ddr_llo2, icall )
                                                                          
        do jl=jst,jen
          if(ws_ddr_llo2(jl)) then
            ws_ddr_zcond(jl)=ws_ddr_zcond(jl)-pqd(jl,jk)
            zbuo=ptd(jl,jk)*(1.+vtmpc1  *pqd(jl,jk))-          &
     &      ptenh(jl,jk)*(1.+vtmpc1  *pqenh(jl,jk))
            if(prfl(jl).gt.0..and.pmfu(jl,jk).gt.0.) then
              zrain=prfl(jl)/pmfu(jl,jk)
              zbuo=zbuo-ptd(jl,jk)*zrain
            endif
            if(zbuo.ge.0 .or. prfl(jl).le.(pmfd(jl,jk)*ws_ddr_zcond(jl))) then
              pmfd(jl,jk)=0.
              zbuo=0.
            endif
            pmfds(jl,jk)=(cpd*ptd(jl,jk)+pgeoh(jl,jk))*pmfd(jl,jk)
            pmfdq(jl,jk)=pqd(jl,jk)*pmfd(jl,jk)
            zdmfdp=-pmfd(jl,jk)*ws_ddr_zcond(jl)
            pdmfdp(jl,jk-1)=zdmfdp
            prfl(jl)=prfl(jl)+zdmfdp

! compute organized entrainment for use at next level
            zbuoyz=zbuo/ptenh(jl,jk)
            zbuoyz=min(zbuoyz,0.0)
            zdz=-(pgeo(jl,jk-1)-pgeo(jl,jk))
            ws_ddr_zbuoy(jl)=ws_ddr_zbuoy(jl)+zbuoyz*zdz
            ws_ddr_zoentr(jl)=g*zbuoyz*0.5/(1.+ws_ddr_zbuoy(jl))
            pmfdde_rate(jl,jk) = -ws_ddr_zdmfde(jl)
          endif
        enddo

      enddo

      return
      end subroutine cuddrafn
!---------------------------------------------------------
!  level 3 souroutines  
!--------------------------------------------------------
       subroutine cuflxn &
     &  (  klon, jst, jen,     klev,     ztmst &                                                             
     &  ,  pten,     pqen,     pqsen,    ptenh,    pqenh &
     &  ,  paph,     pap,      pgeoh,    lndj,   ldcum   &
     &  ,  kcbot,    kctop,    kdtop,    ktopm2          &
     &  ,  ktype,    lddraf                              &
     &  ,  pmfu,     pmfd,     pmfus,    pmfds           &
     &  ,  pmfuq,    pmfdq,    pmful,    plude           &
     &  ,  pdmfup,   pdmfdp,   pdpmel,   plglac          &
     &  ,  prain,    pmfdde_rate, pmflxr, pmflxs )                                         
      !$acc routine seq
                                                                               
!          m.tiedtke         e.c.m.w.f.     7/86 modif. 12/89                  
                                                                               
!          purpose                                                             
!          -------                                                             
                                                                               
!          this routine does the final calculation of convective               
!          fluxes in the cloud layer and in the subcloud layer                 
                                                                               
!          interface                                                           
!          ---------                                                           
!          this routine is called from *cumastr*.                              
                                                                               
                                                                               
!     parameter     description                                   units        
!     ---------     -----------                                   -----        
!     input parameters (integer):                                              
                                                                               
!    *klon*         number of grid points per packet                           
!    *klev*         number of levels                                           
!    *kcbot*        cloud base level                                           
!    *kctop*        cloud top level                                            
!    *kdtop*        top level of downdrafts                                    
                                                                               
!    input parameters (logical):                                               
                                                                               
!    *lndj*       land sea mask (1 for land)                            
!    *ldcum*        flag: .true. for convective points                         
                                                                               
!    input parameters (real):                                                  
                                                                               
!    *ptsphy*       time step for the physics                       s          
!    *pten*         provisional environment temperature (t+1)       k          
!    *pqen*         provisional environment spec. humidity (t+1)  kg/kg        
!    *pqsen*        environment spec. saturation humidity (t+1)   kg/kg        
!    *ptenh*        env. temperature (t+1) on half levels           k          
!    *pqenh*        env. spec. humidity (t+1) on half levels      kg/kg        
!    *paph*         provisional pressure on half levels            pa          
!    *pap*          provisional pressure on full levels            pa          
!    *pgeoh*        geopotential on half levels                   m2/s2        
                                                                               
!    updated parameters (integer):                                             
                                                                               
!    *ktype*        set to zero if ldcum=.false.                               
                                                                               
!    updated parameters (logical):                                             
                                                                               
!    *lddraf*       set to .false. if ldcum=.false. or kdtop<kctop             
                                                                               
!    updated parameters (real):                                                
                                                                               
!    *pmfu*         massflux in updrafts                          kg/(m2*s)    
!    *pmfd*         massflux in downdrafts                        kg/(m2*s)    
!    *pmfus*        flux of dry static energy in updrafts          j/(m2*s)    
!    *pmfds*        flux of dry static energy in downdrafts        j/(m2*s)    
!    *pmfuq*        flux of spec. humidity in updrafts            kg/(m2*s)    
!    *pmfdq*        flux of spec. humidity in downdrafts          kg/(m2*s)    
!    *pmful*        flux of liquid water in updrafts              kg/(m2*s)    
!    *plude*        detrained liquid water                        kg/(m3*s)    
!    *pdmfup*       flux difference of precip. in updrafts        kg/(m2*s)    
!    *pdmfdp*       flux difference of precip. in downdrafts      kg/(m2*s)    
                                                                               
!    output parameters (real):                                                 
                                                                               
!    *pdpmel*       change in precip.-fluxes due to melting       kg/(m2*s)    
!    *plglac*       flux of frozen cloud water in updrafts        kg/(m2*s)    
!    *pmflxr*       convective rain flux                          kg/(m2*s)    
!    *pmflxs*       convective snow flux                          kg/(m2*s)    
!    *prain*        total precip. produced in conv. updrafts      kg/(m2*s)    
!                   (no evaporation in downdrafts)                             
                                                                               
!          externals                                                           
!          ---------                                                           
!          none                                                                
!----------------------------------------------------------------------        
      implicit none

!--- input arguments:
      integer,intent(in):: klon
      integer,intent(in):: jst,jen   ! column range (gpu-port-mmm-ntiedtke)
      logical,intent(in),dimension(klon):: ldcum

      integer,intent(in):: klev
      integer,intent(in),dimension(klon):: lndj
      integer,intent(in),dimension(klon):: kcbot,kctop,kdtop

      real(kind=kind_phys),intent(in):: ztmst
      real(kind=kind_phys),intent(in),dimension(klon,klev):: pten,ptenh,pqen,pqenh
      real(kind=kind_phys),intent(in),dimension(klon,klev):: pap
      real(kind=kind_phys),intent(in),dimension(klon,klev+1):: paph,pgeoh

!--- inout arguments:
      logical,intent(inout),dimension(klon):: lddraf

      integer,intent(inout):: ktopm2
      integer,intent(inout),dimension(klon):: ktype

      real(kind=kind_phys),intent(inout),dimension(klon,klev):: pmfu,pmfd,pmfus,pmfds
      real(kind=kind_phys),intent(inout),dimension(klon,klev):: pmfuq,pmfdq,pmful,plude
      real(kind=kind_phys),intent(inout),dimension(klon,klev):: pdmfup,pdmfdp
      real(kind=kind_phys),intent(inout),dimension(klon,klev):: pqsen

!--- output arguments:
      real(kind=kind_phys),dimension(klon):: prain
      real(kind=kind_phys),dimension(klon,klev):: pdpmel,plglac
      real(kind=kind_phys),dimension(klon,klev):: pmfdde_rate
      real(kind=kind_phys),dimension(klon,klev+1):: pmflxr,pmflxs

!--- local variables and arrays:
      logical:: llddraf

      integer:: jl,jk
      integer:: is,ik,icall,ike,ikb

      real(kind=kind_phys):: ztaumel,zcons1a,zcons1,zcons2,zcucov,zcpecons
      real(kind=kind_phys):: zalfaw,zrfl,zdrfl1,zrnew,zrmin,zrfln,zdrfl,zdenom
      real(kind=kind_phys):: zpdr,zpds,zzp,zfac,zsnmlt

!--------------------------------------------------------------------          
!*             specify constants  

      ztaumel=18000.
      zcons1a=cpd/(alf*g*ztaumel)
      zcons2=3./(g*ztmst)
      zcucov=0.05
      zcpecons=5.44e-4/g

!*    1.0          determine final convective fluxes                           
!                  ---------------------------------                           
      do jl=jst,jen
        prain(jl)=0.
        if(.not.ldcum(jl).or.kdtop(jl).lt.kctop(jl)) lddraf(jl)=.false.
        if(.not.ldcum(jl)) ktype(jl)=0
        ws_flx_idbas(jl) = klev
        if(lndj(jl) .eq. 1) then
          ws_flx_rhevap(jl) = 0.7
        else
          ws_flx_rhevap(jl) = 0.9
        end if
      enddo

      ktopm2= 2
      do jk=ktopm2,klev
        ikb = min(jk+1,klev)
        do jl=jst,jen
          pmflxr(jl,jk) = 0.
          pmflxs(jl,jk) = 0.
          pdpmel(jl,jk) = 0.
          if(ldcum(jl).and.jk.ge.kctop(jl)) then
            pmfus(jl,jk)=pmfus(jl,jk)-pmfu(jl,jk)*           &
     &       (cpd*ptenh(jl,jk)+pgeoh(jl,jk))
            pmfuq(jl,jk)=pmfuq(jl,jk)-pmfu(jl,jk)*pqenh(jl,jk)
            plglac(jl,jk)=pmfu(jl,jk)*plglac(jl,jk)
            llddraf = lddraf(jl) .and. jk >= kdtop(jl)
            if ( llddraf .and.jk.ge.kdtop(jl)) then
              pmfds(jl,jk) = pmfds(jl,jk)-pmfd(jl,jk) * &
                           (cpd*ptenh(jl,jk)+pgeoh(jl,jk))
              pmfdq(jl,jk) = pmfdq(jl,jk)-pmfd(jl,jk)*pqenh(jl,jk)
            else
              pmfd(jl,jk) = 0.
              pmfds(jl,jk) = 0.
              pmfdq(jl,jk) = 0.
              pdmfdp(jl,jk-1) = 0.
            end if
            if ( llddraf .and. pmfd(jl,jk) < 0. .and. &
               abs(pmfd(jl,ikb)) < 1.e-20 ) then
               ws_flx_idbas(jl) = jk
            end if
          else
            pmfu(jl,jk)=0.
            pmfd(jl,jk)=0.
            pmfus(jl,jk)=0.
            pmfds(jl,jk)=0.
            pmfuq(jl,jk)=0.
            pmfdq(jl,jk)=0.
            pmful(jl,jk)=0.
            plglac(jl,jk)=0.
            pdmfup(jl,jk-1)=0.
            pdmfdp(jl,jk-1)=0.
            plude(jl,jk-1)=0.
          endif
        enddo
      enddo

      do jl=jst,jen
        pmflxr(jl,klev+1) = 0.
        pmflxs(jl,klev+1) = 0.
      end do
      do jl=jst,jen
        if(ldcum(jl)) then
          ikb=kcbot(jl)
          ik=ikb+1
          zzp=((paph(jl,klev+1)-paph(jl,ik))/                  &
     &     (paph(jl,klev+1)-paph(jl,ikb)))
          if(ktype(jl).eq.3) then
            zzp=zzp**2
          endif
          pmfu(jl,ik)=pmfu(jl,ikb)*zzp
          pmfus(jl,ik)=(pmfus(jl,ikb)-                         &
     &         foelhm(ptenh(jl,ikb))*pmful(jl,ikb))*zzp
          pmfuq(jl,ik)=(pmfuq(jl,ikb)+pmful(jl,ikb))*zzp
          pmful(jl,ik)=0.
        endif
      enddo

      do jk=ktopm2,klev
        do jl=jst,jen
          if(ldcum(jl).and.jk.gt.kcbot(jl)+1) then
            ikb=kcbot(jl)+1
            zzp=((paph(jl,klev+1)-paph(jl,jk))/                &
     &       (paph(jl,klev+1)-paph(jl,ikb)))
            if(ktype(jl).eq.3) then
              zzp=zzp**2
            endif
            pmfu(jl,jk)=pmfu(jl,ikb)*zzp
            pmfus(jl,jk)=pmfus(jl,ikb)*zzp
            pmfuq(jl,jk)=pmfuq(jl,ikb)*zzp
            pmful(jl,jk)=0.
          endif
          ik = ws_flx_idbas(jl)
          llddraf = lddraf(jl) .and. jk > ik .and. ik < klev
          if ( llddraf .and. ik == kcbot(jl)+1 ) then
           zzp = ((paph(jl,klev+1)-paph(jl,jk))/(paph(jl,klev+1)-paph(jl,ik)))
           if ( ktype(jl) == 3 ) zzp = zzp*zzp
            pmfd(jl,jk) = pmfd(jl,ik)*zzp
            pmfds(jl,jk) = pmfds(jl,ik)*zzp
            pmfdq(jl,jk) = pmfdq(jl,ik)*zzp
            pmfdde_rate(jl,jk) = -(pmfd(jl,jk-1)-pmfd(jl,jk))
           else if ( llddraf .and. ik /= kcbot(jl)+1 .and. jk == ik+1 ) then
            pmfdde_rate(jl,jk) = -(pmfd(jl,jk-1)-pmfd(jl,jk))
           end if
        enddo
      enddo
!*    2.            calculate rain/snow fall rates                             
!*                  calculate melting of snow                                  
!*                  calculate evaporation of precip                            
!                   -------------------------------                            

        do jk=ktopm2,klev
        do jl=jst,jen
          if(ldcum(jl) .and. jk >=kctop(jl)-1 ) then
            prain(jl)=prain(jl)+pdmfup(jl,jk)
            if(pmflxs(jl,jk).gt.0..and.pten(jl,jk).gt.tmelt) then
              zcons1=zcons1a*(1.+0.5*(pten(jl,jk)-tmelt))
              zfac=zcons1*(paph(jl,jk+1)-paph(jl,jk))
              zsnmlt=min(pmflxs(jl,jk),zfac*(pten(jl,jk)-tmelt))
              pdpmel(jl,jk)=zsnmlt
              pqsen(jl,jk)=foeewm(pten(jl,jk)-zsnmlt/zfac)/pap(jl,jk)
            endif
            zalfaw=foealfa(pten(jl,jk))
          !
          ! No liquid precipitation above melting level
          !
            if ( pten(jl,jk) < tmelt .and. zalfaw > 0. ) then
              plglac(jl,jk) = plglac(jl,jk)+zalfaw*(pdmfup(jl,jk)+pdmfdp(jl,jk))
              zalfaw = 0.
            end if
            pmflxr(jl,jk+1)=pmflxr(jl,jk)+zalfaw*               &
     &       (pdmfup(jl,jk)+pdmfdp(jl,jk))+pdpmel(jl,jk)
            pmflxs(jl,jk+1)=pmflxs(jl,jk)+(1.-zalfaw)*          &
     &       (pdmfup(jl,jk)+pdmfdp(jl,jk))-pdpmel(jl,jk)
            if(pmflxr(jl,jk+1)+pmflxs(jl,jk+1).lt.0.0) then
              pdmfdp(jl,jk)=-(pmflxr(jl,jk)+pmflxs(jl,jk)+pdmfup(jl,jk))
              pmflxr(jl,jk+1)=0.0
              pmflxs(jl,jk+1)=0.0
              pdpmel(jl,jk)  =0.0
            else if ( pmflxr(jl,jk+1) < 0. ) then
              pmflxs(jl,jk+1) = pmflxs(jl,jk+1)+pmflxr(jl,jk+1)
              pmflxr(jl,jk+1) = 0.
            else if ( pmflxs(jl,jk+1) < 0. ) then
              pmflxr(jl,jk+1) = pmflxr(jl,jk+1)+pmflxs(jl,jk+1)
              pmflxs(jl,jk+1) = 0.
            end if
          endif
        enddo
      enddo
      do jk=ktopm2,klev
        do jl=jst,jen
          if(ldcum(jl).and.jk.ge.kcbot(jl)) then
            zrfl=pmflxr(jl,jk)+pmflxs(jl,jk)
            if(zrfl.gt.1.e-20) then
              zdrfl1=zcpecons*max(0._kind_phys,pqsen(jl,jk)-pqen(jl,jk))*zcucov* &
     &         (sqrt(paph(jl,jk)/paph(jl,klev+1))/5.09e-3*             &
     &         zrfl/zcucov)**0.5777*                                   &
     &         (paph(jl,jk+1)-paph(jl,jk))
              zrnew=zrfl-zdrfl1
              zrmin=zrfl-zcucov*max(0._kind_phys,ws_flx_rhevap(jl)*pqsen(jl,jk) &
     &              -pqen(jl,jk)) *zcons2*(paph(jl,jk+1)-paph(jl,jk))
              zrnew=max(zrnew,zrmin)
              zrfln=max(zrnew,0.)
              zdrfl=min(0._kind_phys,zrfln-zrfl)
              zdenom=1./max(1.e-20_kind_phys,pmflxr(jl,jk)+pmflxs(jl,jk))
              zalfaw=foealfa(pten(jl,jk))
              if ( pten(jl,jk) < tmelt ) zalfaw = 0.
              zpdr=zalfaw*pdmfdp(jl,jk)
              zpds=(1.-zalfaw)*pdmfdp(jl,jk)
              pmflxr(jl,jk+1)=pmflxr(jl,jk)+zpdr         &
     &         +pdpmel(jl,jk)+zdrfl*pmflxr(jl,jk)*zdenom
              pmflxs(jl,jk+1)=pmflxs(jl,jk)+zpds         &
     &         -pdpmel(jl,jk)+zdrfl*pmflxs(jl,jk)*zdenom
              pdmfup(jl,jk)=pdmfup(jl,jk)+zdrfl
              if ( pmflxr(jl,jk+1)+pmflxs(jl,jk+1) < 0. ) then
                pdmfup(jl,jk) = pdmfup(jl,jk)-(pmflxr(jl,jk+1)+pmflxs(jl,jk+1))
                pmflxr(jl,jk+1) = 0.
                pmflxs(jl,jk+1) = 0.
                pdpmel(jl,jk)   = 0.
              else if ( pmflxr(jl,jk+1) < 0. ) then
                pmflxs(jl,jk+1) = pmflxs(jl,jk+1)+pmflxr(jl,jk+1)
                pmflxr(jl,jk+1) = 0.
              else if ( pmflxs(jl,jk+1) < 0. ) then
                pmflxr(jl,jk+1) = pmflxr(jl,jk+1)+pmflxs(jl,jk+1)
                pmflxs(jl,jk+1) = 0.
              end if
            else
              pmflxr(jl,jk+1)=0.0
              pmflxs(jl,jk+1)=0.0
              pdmfdp(jl,jk)=0.0
              pdpmel(jl,jk)=0.0
            endif
          endif
        enddo
      enddo
                                      
      return
      end subroutine cuflxn 
!---------------------------------------------------------
!  level 3 subroutines  
!--------------------------------------------------------
     subroutine cudtdqn(klon, jst, jen,klev,ktopm2,kctop,kdtop,ldcum,          &
                     lddraf,ztmst,paph,pgeoh,pgeo,pten,ptenh,pqen,   &
                     pqenh,pqsen,plglac,plude,pmfu,pmfd,pmfus,pmfds, &
                     pmfuq,pmfdq,pmful,pdmfup,pdmfdp,pdpmel,ptent,ptenq,pcte)
      !$acc routine seq
    implicit none

!--- input arguments:
    integer,intent(in):: klon
    integer,intent(in):: jst,jen   ! column range (gpu-port-mmm-ntiedtke)
    logical,intent(in),dimension(klon):: ldcum,lddraf

    integer,intent(in):: klev,ktopm2
    integer,intent(in),dimension(klon):: kctop,kdtop

    real(kind=kind_phys),intent(in):: ztmst
    real(kind=kind_phys),intent(in),dimension(klon,klev):: pgeo
    real(kind=kind_phys),intent(in),dimension(klon,klev):: pten
    real(kind=kind_phys),intent(in),dimension(klon,klev):: pmfu,pmfus,pmfd,pmfds
    real(kind=kind_phys),intent(in),dimension(klon,klev):: pmfuq,pmfdq,pmful
    real(kind=kind_phys),intent(in),dimension(klon,klev):: plglac,plude,pdpmel
    real(kind=kind_phys),intent(in),dimension(klon,klev):: pdmfup,pdmfdp
    real(kind=kind_phys),intent(in),dimension(klon,klev):: pqen, ptenh,pqenh,pqsen
    real(kind=kind_phys),intent(in),dimension(klon,klev+1):: paph,pgeoh

!--- inout arguments:
    real(kind=kind_phys),intent(inout),dimension(klon,klev):: ptent,ptenq,pcte

!--- local variables and arrays:
    integer::  jk ,ik ,jl
    real(kind=kind_phys):: zalv ,zzp

    !*    1.0          SETUP AND INITIALIZATIONS
    ! -------------------------
    do jk = 1 , klev
      do jl = jst, jen
        if ( ldcum(jl) ) then
          ws_dtq_zdp(jl,jk) = g/(paph(jl,jk+1)-paph(jl,jk))
        end if
      end do
    end do
    !-----------------------------------------------------------------------
    !*    2.0          COMPUTE TENDENCIES
    ! ------------------
    do jk = ktopm2 , klev
      if ( jk < klev ) then
        do jl = jst,jen
          if ( ldcum(jl) ) then
            zalv = foelhm(pten(jl,jk))
            ws_dtq_zdtdt(jl,jk) = ws_dtq_zdp(jl,jk)*rcpd * &
              (pmfus(jl,jk+1)-pmfus(jl,jk)+pmfds(jl,jk+1) - &
               pmfds(jl,jk)+alf*plglac(jl,jk)-alf*pdpmel(jl,jk) - &
               zalv*(pmful(jl,jk+1)-pmful(jl,jk)-plude(jl,jk)-pdmfup(jl,jk)-pdmfdp(jl,jk)))
            ws_dtq_zdqdt(jl,jk) = ws_dtq_zdp(jl,jk)*(pmfuq(jl,jk+1) - &
              pmfuq(jl,jk)+pmfdq(jl,jk+1)-pmfdq(jl,jk)+pmful(jl,jk+1) - &
              pmful(jl,jk)-plude(jl,jk)-pdmfup(jl,jk)-pdmfdp(jl,jk))
          end if
        end do
      else
        do jl = jst,jen
          if ( ldcum(jl) ) then
            zalv = foelhm(pten(jl,jk))
            ws_dtq_zdtdt(jl,jk) = -ws_dtq_zdp(jl,jk)*rcpd * &
              (pmfus(jl,jk)+pmfds(jl,jk)+alf*pdpmel(jl,jk) - &
               zalv*(pmful(jl,jk)+pdmfup(jl,jk)+pdmfdp(jl,jk)+plude(jl,jk)))
            ws_dtq_zdqdt(jl,jk) = -ws_dtq_zdp(jl,jk)*(pmfuq(jl,jk) + plude(jl,jk) + &
              pmfdq(jl,jk)+(pmful(jl,jk)+pdmfup(jl,jk)+pdmfdp(jl,jk)))
          end if
        end do
      end if
    end do
  !---------------------------------------------------------------
  !*  3.0          UPDATE TENDENCIES
  !   -----------------
    do jk = ktopm2 , klev
     do jl = jst, jen
       if ( ldcum(jl) ) then
         ptent(jl,jk) = ptent(jl,jk) + ws_dtq_zdtdt(jl,jk)
         ptenq(jl,jk) = ptenq(jl,jk) + ws_dtq_zdqdt(jl,jk)
         pcte(jl,jk)  = ws_dtq_zdp(jl,jk)*plude(jl,jk)
       end if
     end do
    end do

    return
  end subroutine cudtdqn
!---------------------------------------------------------
!  level 3 subroutines  
!--------------------------------------------------------
    subroutine cududvn(klon, jst, jen,klev,ktopm2,ktype,kcbot,kctop,ldcum,  &
                    ztmst,paph,puen,pven,pmfu,pmfd,puu,pud,pvu,pvd,ptenu, &
                    ptenv)
      !$acc routine seq
    implicit none

!--- input arguments:
    integer,intent(in):: klon
    integer,intent(in):: jst,jen   ! column range (gpu-port-mmm-ntiedtke)
    logical,intent(in),dimension(klon):: ldcum
    integer,intent(in):: klev,ktopm2
    integer,intent(in),dimension(klon):: ktype,kcbot,kctop

    real(kind=kind_phys),intent(in):: ztmst
    real(kind=kind_phys),intent(in),dimension(klon,klev):: pmfu,pmfd,puen,pven
    real(kind=kind_phys),intent(in),dimension(klon,klev):: puu,pud,pvu,pvd
    real(kind=kind_phys),intent(in),dimension(klon,klev+1):: paph

!--- inout arguments:
    real(kind=kind_phys),intent(inout),dimension(klon,klev):: ptenu,ptenv

!--- local variables and arrays:
    integer:: ik,ikb,jk,jl

    real(kind=kind_phys):: zzp,zdtdt

!
    do jk = 1 , klev
      do jl = jst, jen
        if ( ldcum(jl) ) then
          ws_duv_zuen(jl,jk) = puen(jl,jk)
          ws_duv_zven(jl,jk) = pven(jl,jk)
          ws_duv_zdp(jl,jk) = g/(paph(jl,jk+1)-paph(jl,jk))
        end if
      end do
    end do
!----------------------------------------------------------------------
!*    1.0          CALCULATE FLUXES AND UPDATE U AND V TENDENCIES
! ----------------------------------------------
    do jk = ktopm2 , klev
      ik = jk - 1
      do jl = jst,jen
        if ( ldcum(jl) ) then
          ws_duv_zmfuu(jl,jk) = pmfu(jl,jk)*(puu(jl,jk)-ws_duv_zuen(jl,ik))
          ws_duv_zmfuv(jl,jk) = pmfu(jl,jk)*(pvu(jl,jk)-ws_duv_zven(jl,ik))
          ws_duv_zmfdu(jl,jk) = pmfd(jl,jk)*(pud(jl,jk)-ws_duv_zuen(jl,ik))
          ws_duv_zmfdv(jl,jk) = pmfd(jl,jk)*(pvd(jl,jk)-ws_duv_zven(jl,ik))
        end if
      end do
    end do
    ! linear fluxes below cloud
      do jk = ktopm2 , klev
        do jl = jst, jen
          if ( ldcum(jl) .and. jk > kcbot(jl) ) then
            ikb = kcbot(jl)
            zzp = ((paph(jl,klev+1)-paph(jl,jk))/(paph(jl,klev+1)-paph(jl,ikb)))
            if ( ktype(jl) == 3 ) zzp = zzp*zzp
            ws_duv_zmfuu(jl,jk) = ws_duv_zmfuu(jl,ikb)*zzp
            ws_duv_zmfuv(jl,jk) = ws_duv_zmfuv(jl,ikb)*zzp
            ws_duv_zmfdu(jl,jk) = ws_duv_zmfdu(jl,ikb)*zzp
            ws_duv_zmfdv(jl,jk) = ws_duv_zmfdv(jl,ikb)*zzp
          end if
        end do
      end do
!----------------------------------------------------------------------
!*    2.0          COMPUTE TENDENCIES
! ------------------
    do jk = ktopm2 , klev
      if ( jk < klev ) then
        ik = jk + 1
        do jl = jst,jen
          if ( ldcum(jl) ) then
            ws_duv_zdudt(jl,jk) = ws_duv_zdp(jl,jk) * &
                          (ws_duv_zmfuu(jl,ik)-ws_duv_zmfuu(jl,jk)+ws_duv_zmfdu(jl,ik)-ws_duv_zmfdu(jl,jk))
            ws_duv_zdvdt(jl,jk) = ws_duv_zdp(jl,jk) * &
                          (ws_duv_zmfuv(jl,ik)-ws_duv_zmfuv(jl,jk)+ws_duv_zmfdv(jl,ik)-ws_duv_zmfdv(jl,jk))
          end if
        end do
      else
        do jl = jst,jen
          if ( ldcum(jl) ) then
            ws_duv_zdudt(jl,jk) = -ws_duv_zdp(jl,jk)*(ws_duv_zmfuu(jl,jk)+ws_duv_zmfdu(jl,jk))
            ws_duv_zdvdt(jl,jk) = -ws_duv_zdp(jl,jk)*(ws_duv_zmfuv(jl,jk)+ws_duv_zmfdv(jl,jk))
          end if
        end do
      end if
    end do
!---------------------------------------------------------------------
!*  3.0        UPDATE TENDENCIES
!   -----------------
    do jk = ktopm2 , klev
      do jl = jst, jen
        if ( ldcum(jl) ) then
          ptenu(jl,jk) = ptenu(jl,jk) + ws_duv_zdudt(jl,jk)
          ptenv(jl,jk) = ptenv(jl,jk) + ws_duv_zdvdt(jl,jk)
        end if
      end do
    end do
!----------------------------------------------------------------------
    return
    end subroutine cududvn
!---------------------------------------------------------
!  level 3 subroutines
!--------------------------------------------------------
      subroutine cuadjtqn &
     &    (klon, jst, jen, klev, kk, psp, pt, pq, ldflag,  kcall)
      !$acc routine seq
!          m.tiedtke         e.c.m.w.f.     12/89
!          purpose.
!          --------
!          to produce t,q and l values for cloud ascent

!          interface
!          ---------
!          this routine is called from subroutines:
!              *cond*     (t and q at condensation level)
!              *cubase*   (t and q at condensation level)
!              *cuasc*    (t and q at cloud levels)
!              *cuini*    (environmental t and qs values at half levels)
!          input are unadjusted t and q values,
!          it returns adjusted values of t and q

!     parameter     description                                   units
!     ---------     -----------                                   -----
!     input parameters (integer):

!    *klon*         number of grid points per packet
!    *klev*         number of levels
!    *kk*           level
!    *kcall*        defines calculation as
!                      kcall=0  env. t and qs in*cuini*
!                      kcall=1  condensation in updrafts  (e.g. cubase, cuasc)
!                      kcall=2  evaporation in downdrafts (e.g. cudlfs,cuddraf)
!     input parameters (real):

!    *psp*          pressure                                        pa

!     updated parameters (real):

!    *pt*           temperature                                     k
!    *pq*           specific humidity                             kg/kg
!          externals
!          ---------
!          for condensation calculations.
!          the tables are initialised in *suphec*.

!----------------------------------------------------------------------             
                                                                                    
      implicit none   
                 
!--- input arguments:
      integer,intent(in):: klon
      integer,intent(in):: jst,jen   ! column range (gpu-port-mmm-ntiedtke)
      logical,intent(in),dimension(klon):: ldflag
      integer,intent(in):: kcall,kk,klev

      real(kind=kind_phys),intent(in),dimension(klon):: psp

!--- inout arguments:
      real(kind=kind_phys),intent(inout),dimension(klon,klev):: pt,pq

!--- local variables and arrays:
      integer:: jl,jk
      integer:: isum

      real(kind=kind_phys)::zqmax,zqsat,zcor,zqp,zcond,zcond1,zl,zi,zf
      real(kind=kind_phys)::zt,zq   ! one load/store per element (nvfortran device dropped-store bug)

!----------------------------------------------------------------------
!     1.           define constants
!                  ----------------
      zqmax=0.5

!     2.           calculate condensation and adjust t and q accordingly
!                  -----------------------------------------------------

      if ( kcall == 1 ) then
      do jl = jst,jen
        if ( ldflag(jl) ) then
          zt = pt(jl,kk)
          zq = pq(jl,kk)
          zqp = 1./psp(jl)
          zl = 1./(zt-c4les)
          zi = 1./(zt-c4ies)
          zqsat = c2es*(foealfa(zt)*exp(c3les*(zt-tmelt)*zl) + &
                (1.-foealfa(zt))*exp(c3ies*(zt-tmelt)*zi))
          zqsat = zqsat*zqp
          zqsat = min(0.5_kind_phys,zqsat)
          zcor = 1. - vtmpc1*zqsat
          zf = foealfa(zt)*r5alvcp*zl**2 + &
               (1.-foealfa(zt))*r5alscp*zi**2
          zcond = (zq*zcor**2-zqsat*zcor)/(zcor**2+zqsat*zf)
          if ( zcond > 0. ) then
            zt = zt + foeldcpm(zt)*zcond
            zq = zq - zcond
            zl = 1./(zt-c4les)
            zi = 1./(zt-c4ies)
            zqsat = c2es*(foealfa(zt) * &
              exp(c3les*(zt-tmelt)*zl)+(1.-foealfa(zt)) * &
              exp(c3ies*(zt-tmelt)*zi))
            zqsat = zqsat*zqp
            zqsat = min(0.5_kind_phys,zqsat)
            zcor = 1. - vtmpc1*zqsat
            zf = foealfa(zt)*r5alvcp*zl**2 + &
                 (1.-foealfa(zt))*r5alscp*zi**2
            zcond1 = (zq*zcor**2-zqsat*zcor)/(zcor**2+zqsat*zf)
            if ( abs(zcond) < 1.e-20 ) zcond1 = 0.
            zt = zt + foeldcpm(zt)*zcond1
            zq = zq - zcond1
          end if
          pt(jl,kk) = zt
          pq(jl,kk) = zq
        end if
      end do
      elseif ( kcall == 2 ) then
      do jl = jst,jen
        if ( ldflag(jl) ) then
          zt = pt(jl,kk)
          zq = pq(jl,kk)
          zqp = 1./psp(jl)
          zqsat = foeewm(zt)*zqp
          zqsat = min(0.5_kind_phys,zqsat)
          zcor = 1./(1.-vtmpc1*zqsat)
          zqsat = zqsat*zcor
          zcond = (zq-zqsat)/(1.+zqsat*zcor*foedem(zt))
          zcond = min(zcond,0.)
          zt = zt + foeldcpm(zt)*zcond
          zq = zq - zcond
          zqsat = foeewm(zt)*zqp
          zqsat = min(0.5_kind_phys,zqsat)
          zcor = 1./(1.-vtmpc1*zqsat)
          zqsat = zqsat*zcor
          zcond1 = (zq-zqsat)/(1.+zqsat*zcor*foedem(zt))
          if ( abs(zcond) < 1.e-20 ) zcond1 = min(zcond1,0.)
          zt = zt + foeldcpm(zt)*zcond1
          zq = zq - zcond1
          pt(jl,kk) = zt
          pq(jl,kk) = zq
        end if
      end do
      else if ( kcall == 0 ) then
      do jl = jst,jen
        zt = pt(jl,kk)
        zq = pq(jl,kk)
        zqp = 1./psp(jl)
        zqsat = foeewm(zt)*zqp
        zqsat = min(0.5_kind_phys,zqsat)
        zcor = 1./(1.-vtmpc1*zqsat)
        zqsat = zqsat*zcor
        zcond1 = (zq-zqsat)/(1.+zqsat*zcor*foedem(zt))
        zt = zt + foeldcpm(zt)*zcond1
        zq = zq - zcond1
        zqsat = foeewm(zt)*zqp
        zqsat = min(0.5_kind_phys,zqsat)
        zcor = 1./(1.-vtmpc1*zqsat)
        zqsat = zqsat*zcor
        zcond1 = (zq-zqsat)/(1.+zqsat*zcor*foedem(zt))
        zt = zt + foeldcpm(zt)*zcond1
        zq = zq - zcond1
        pt(jl,kk) = zt
        pq(jl,kk) = zq
      end do
      end if

      return
      end subroutine cuadjtqn
!---------------------------------------------------------
!  level 4 subroutines
!--------------------------------------------------------
      subroutine cubasmcn &
     &    (klon, jst, jen,     klev,     klevm1,  kk,     pten,          &
     &     pqen,     pqsen,    puen,    pven,   pverv,         &
     &     pgeo,     pgeoh,    ldcum,   ktype,  klab,  plrain, &
     &     pmfu,     pmfub,    kcbot,   ptu,                   &
     &     pqu,      plu,      puu,     pvu,    pmfus,         &
     &     pmfuq,    pmful,    pdmfup)
      !$acc routine seq
      implicit none
!      m.tiedtke         e.c.m.w.f.     12/89
!      c.zhang           iprc           05/2012
!***purpose.
!   --------
!          this routine calculates cloud base values
!          for midlevel convection
!***interface
!   ---------
!          this routine is called from *cuasc*.
!          input are environmental values t,q etc
!          it returns cloudbase values for midlevel convection
!***method.
!   -------
!          s. tiedtke (1989)
!***externals
!   ---------
!          none
! ----------------------------------------------------------------

!--- input arguments:
      integer,intent(in):: klon
      integer,intent(in):: jst,jen   ! column range (gpu-port-mmm-ntiedtke)
      logical,intent(in),dimension(klon):: ldcum
      integer,intent(in):: kk,klev,klevm1

      real(kind=kind_phys),intent(in),dimension(klon,klev):: pten,pqen,pqsen,pgeo,pverv
      real(kind=kind_phys),intent(in),dimension(klon,klev):: puen,pven ! not used.
      real(kind=kind_phys),intent(in),dimension(klon,klev):: puu,pvu   ! not used.
      real(kind=kind_phys),intent(in),dimension(klon,klev+1):: pgeoh

!--- output arguments:
      integer,intent(out),dimension(klon):: ktype,kcbot
      integer,intent(out),dimension(klon,klev):: klab

      real(kind=kind_phys),intent(out),dimension(klon):: pmfub
      real(kind=kind_phys),intent(out),dimension(klon,klev):: plrain
      real(kind=kind_phys),intent(out),dimension(klon,klev):: ptu,pqu,plu
      real(kind=kind_phys),intent(out),dimension(klon,klev):: pmfu,pmfus,pmfuq,pmful
      real(kind=kind_phys),intent(out),dimension(klon,klev):: pdmfup

!--- local variables and arrays:
      integer:: jl,klevp1
      real(kind=kind_phys):: zzzmb

!--------------------------------------------------------
!*    1.      calculate entrainment and detrainment rates
! -------------------------------------------------------
         do jl=jst,jen
          if(.not.ldcum(jl) .and. klab(jl,kk+1).eq.0) then
            if(lmfmid .and. pqen(jl,kk) .gt. 0.80*pqsen(jl,kk).and. &
              pgeo(jl,kk)*zrg .gt. 5.0e2  .and.  &
     &        pgeo(jl,kk)*zrg .lt. 1.0e4 )  then
            ptu(jl,kk+1)=(cpd*pten(jl,kk)+pgeo(jl,kk)-pgeoh(jl,kk+1))&
     &                          *rcpd
            pqu(jl,kk+1)=pqen(jl,kk)
            plu(jl,kk+1)=0.
            zzzmb=max(cmfcmin,-pverv(jl,kk)*zrg)
            zzzmb=min(zzzmb,cmfcmax)
            pmfub(jl)=zzzmb
            pmfu(jl,kk+1)=pmfub(jl)
            pmfus(jl,kk+1)=pmfub(jl)*(cpd*ptu(jl,kk+1)+pgeoh(jl,kk+1))
            pmfuq(jl,kk+1)=pmfub(jl)*pqu(jl,kk+1)
            pmful(jl,kk+1)=0.
            pdmfup(jl,kk+1)=0.
            kcbot(jl)=kk
            klab(jl,kk+1)=1
            plrain(jl,kk+1)=0.0
            ktype(jl)=3
          end if
         end if
        end do
      return
      end subroutine cubasmcn
!---------------------------------------------------------
!  level 4 subroutines
!---------------------------------------------------------
      subroutine cuentrn(klon, jst, jen,klev,kk,kcbot,ldcum,ldwork, &
                    pgeoh,pmfu,pdmfen,pdmfde)
      !$acc routine seq
       implicit none

!--- input arguments:
       logical,intent(in):: ldwork
       integer,intent(in):: klon
       integer,intent(in):: jst,jen   ! column range (gpu-port-mmm-ntiedtke)
       logical,intent(in),dimension(klon):: ldcum

       integer,intent(in):: klev,kk
       integer,intent(in),dimension(klon):: kcbot

       real(kind=kind_phys),intent(in),dimension(klon,klev):: pmfu
       real(kind=kind_phys),intent(in),dimension(klon,klev+1):: pgeoh

!--- output arguments:
       real(kind=kind_phys),intent(out),dimension(klon):: pdmfen
       real(kind=kind_phys),intent(out),dimension(klon):: pdmfde

!--- local variables and arrays:
       logical:: llo1
       integer:: jl
       real(kind=kind_phys):: zdz ,zmf

    !
    !* 1. CALCULATE ENTRAINMENT AND DETRAINMENT RATES
    ! -------------------------------------------
    if ( ldwork ) then
      do jl = jst,jen
        pdmfen(jl) = 0.
        pdmfde(jl) = 0.
        ws_ent_zentr(jl) = 0.
      end do
      !
      !*  1.1 SPECIFY ENTRAINMENT RATES
      !   -------------------------
      do jl = jst, jen
        if ( ldcum(jl) ) then
          zdz = (pgeoh(jl,kk)-pgeoh(jl,kk+1))*zrg
          zmf = pmfu(jl,kk+1)*zdz
          llo1 = kk < kcbot(jl)
          if ( llo1 ) then
            pdmfen(jl) = ws_ent_zentr(jl)*zmf
            pdmfde(jl) = 0.75e-4*zmf
          end if
        end if
      end do
    end if
    end subroutine cuentrn
!--------------------------------------------------------
! external functions
!------------------------------------------------------
      real(kind=kind_phys) function foealfa(tt)
      !$acc routine seq
!     foealfa is calculated to distinguish the three cases:
!
!                       foealfa=1            water phase
!                       foealfa=0            ice phase
!                       0 < foealfa < 1      mixed phase
!
!               input : tt = temperature
!
        implicit none
        real(kind=kind_phys),intent(in):: tt
         foealfa = min(1._kind_phys,((max(rtice,min(rtwat,tt))-rtice) &
     &  /(rtwat-rtice))**2)

        return
      end function foealfa

      real(kind=kind_phys) function foelhm(tt)
      !$acc routine seq
        implicit none
        real(kind=kind_phys),intent(in):: tt
        foelhm = foealfa(tt)*alv + (1.-foealfa(tt))*als
      return
      end function foelhm

      real(kind=kind_phys) function foeewm(tt)
      !$acc routine seq
        implicit none
        real(kind=kind_phys),intent(in):: tt
        foeewm  = c2es * &
     &     (foealfa(tt)*exp(c3les*(tt-tmelt)/(tt-c4les))+ &
     &     (1.-foealfa(tt))*exp(c3ies*(tt-tmelt)/(tt-c4ies)))
      return
      end function foeewm

      real(kind=kind_phys) function foedem(tt)
      !$acc routine seq
        implicit none
        real(kind=kind_phys),intent(in):: tt
        foedem  = foealfa(tt)*r5alvcp*(1./(tt-c4les)**2)+ &
     &              (1.-foealfa(tt))*r5alscp*(1./(tt-c4ies)**2)
      return
      end function foedem

      real(kind=kind_phys) function foeldcpm(tt)
      !$acc routine seq
        implicit none
        real(kind=kind_phys),intent(in):: tt
        foeldcpm = foealfa(tt)*ralvdcp+ &
     &        (1.-foealfa(tt))*ralsdcp
      return
      end function  foeldcpm

!=================================================================================================================
 end module cu_ntiedtke
!=================================================================================================================

