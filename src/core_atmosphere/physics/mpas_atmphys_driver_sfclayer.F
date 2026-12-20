! Copyright (c) 2013,  Los Alamos National Security, LLC (LANS)
! and the University Corporation for Atmospheric Research (UCAR).
!
! Unless noted otherwise source code is licensed under the BSD license.
! Additional copyright and license information can be found in the LICENSE file
! distributed with this code, or at http://mpas-dev.github.com/license.html
!
!=================================================================================================================
 module mpas_atmphys_driver_sfclayer
 use mpas_kind_types
 use mpas_pool_routines
 use mpas_timer, only : mpas_timer_start, mpas_timer_stop

 use mpas_atmphys_constants
 use mpas_atmphys_vars

 use module_sf_mynn,only: sfclay_mynn
 use module_sf_sfclay
 use module_sf_sfclayrev,only: sfclayrev
 use sf_mynn,only: sf_mynn_init
 use sf_sfclayrev,only: sf_sfclayrev_init

 implicit none
 private
 public:: init_sfclayer,       &
          allocate_sfclayer,   &
          deallocate_sfclayer, &
          driver_sfclayer

 integer,parameter,private:: isfflx   = 1        !=1 for surface heat and moisture fluxes.
 integer,parameter,private:: isftcflx = 0        !=0,(Charnock and Carlson-Boland).
 integer,parameter,private:: iz0tlnd  = 0        !=0,(Carlson-Boland).
 integer,parameter,private:: scm_force_flux = 0  !SCM surface forcing by surface fluxes.
                                                 !0=no 1=yes (WRF single column model option only).

!MPAS driver for parameterization of the surface layer.
!Laura D. Fowler (send comments to laura@ucar.edu).
!2013-05-01.
!
! subroutines in mpas_atmphys_driver_sfclayer:
! --------------------------------------------
! allocate_sfclayer    : allocate local arrays for parameterization of surface layer.
! deallocate_sfclayer  : deallocate local arrays for parameterization of surface layer.
! init_sfclayer        : initialization of individual surface layer schemes.
! driver_sfclayer      : main driver (called from subroutine physics_driver).
! sfclayer_from_MPAS   : initialize local arrays.
! sfclayer_to_MPAS     : copy local arrays to MPAS arrays.
!
! WRF physics called from driver_sfclayer:
! ----------------------------------------
! * module_sf_sfclay: Monin-Obukhov surface layer scheme.
!
! add-ons and modifications to sourcecode:
! ----------------------------------------
! * removed the pre-processor option "do_hydrostatic_pressure" before call to the subroutine sfclay.
!   Laura D. Fowler (laura@ucar.edu) / 2013-05-29.
! * updated the definition of the horizontal resolution to the actual mean distance between cell centers.
!   Laura D. Fowler (laura@ucar.edu) / 2013-08-23.
! * in call to subroutine sfclay, replaced the variable g (that originally pointed to gravity)
!   with gravity, for simplicity.
!   Laura D. Fowler (laura@ucar.edu) / 2014-03-21.
! * in subroutine sfclayer_from_MPAS, added initialization of ustm, cd, cda, ck, and cka. in
!   subroutine sfclayer_to_MPAS, filled diag_physics%ustm with ustm_p after call to subroutine sfclay.
!   Laura D. Fowler (laura@ucar.edu) / 2014-04-16. 
! * throughout the sourcecode, replaced all "var_struct" defined arrays by local pointers.
!   Laura D. Fowler (laura@ucar.edu) / 2014-04-22.
! * modified sourcecode to use pools.
!   Laura D. Fowler (laura@ucar.edu) / 2014-05-15.
! * added initialization of local logical "allowed_to read" in subroutine init_sfclayer. This logical
!   is actually not used in subroutine sfclayinit.
!   Laura D. Fowler (laura@ucar.edu) / 2014-09-25. 
! * renamed "monin_obukhov" with "sf_monin_obukhov".
!   Laura D. Fowler (laura@ucar.edu) / 2016-03-25.
! * added the implementation of the MYNN surface layer scheme from WRF 3.6.1.
!   Laura D. Fowler (laura@ucar.edu) / 2016-03-30.
! * added the calculation of surface layer variables over seaice cells when config_frac_seaice is set to true.
!   Laura D. Fowler (laura@ucar.edu) / 2016-10-03.
! * changed the definition of dx_p to match that used in other physics parameterizations.
!   parameterizations.
!   Laura D. Fowler (laura@ucar.edu) / 2016-10-18.
! * since we removed the local variable sfclayer_scheme from mpas_atmphys_vars.F, now defines sfclayer_scheme
!   as a pointer to config_sfclayer_scheme.
!   Laura D. Fowler (laura@ucar.edu) / 2017-02-16.
! * in subroutine driver_sfclayer, replaced the call to sfclay with a call to sfclayrev to use the revised
!   version of the MONIN-OBUKHOV surface layer scheme.
!   Laura D. Fowler (laura@ucar.edu) / 2023-05-15.
! * added the option sf_monin_obukhov_rev to run the revised surface layer scheme with the YSU PBL scheme.
!   Laura D. Fowler (laura@ucar.edu) / 2023-05-15.
! * updated the MYNN surface layer scheme to the sourcecode available from WRF version 4.6.
!   Laura D. Fowler (laura@ucar.edu) / 2024-02-14.


 contains


!=================================================================================================================
 subroutine allocate_sfclayer(configs)
!=================================================================================================================

!input arguments:
 type(mpas_pool_type),intent(in):: configs

!local pointers:
 logical,pointer:: config_frac_seaice
 character(len=StrKIND),pointer:: sfclayer_scheme

!-----------------------------------------------------------------------------------------------------------------

 call mpas_pool_get_config(configs,'config_frac_seaice'    ,config_frac_seaice)
 call mpas_pool_get_config(configs,'config_sfclayer_scheme',sfclayer_scheme   )

 if(.not.allocated(dx_p)    ) allocate(dx_p(ims:ime,jms:jme)    )
 if(.not.allocated(br_p)    ) allocate(br_p(ims:ime,jms:jme)    )
 if(.not.allocated(cd_p)    ) allocate(cd_p(ims:ime,jms:jme)    )
 if(.not.allocated(cda_p)   ) allocate(cda_p(ims:ime,jms:jme)   )
 if(.not.allocated(chs_p)   ) allocate(chs_p(ims:ime,jms:jme)   )
 if(.not.allocated(chs2_p)  ) allocate(chs2_p(ims:ime,jms:jme)  )
 if(.not.allocated(ck_p)    ) allocate(ck_p(ims:ime,jms:jme)    )
 if(.not.allocated(cka_p)   ) allocate(cka_p(ims:ime,jms:jme)   )
 if(.not.allocated(cpm_p)   ) allocate(cpm_p(ims:ime,jms:jme)   )
 if(.not.allocated(cqs2_p)  ) allocate(cqs2_p(ims:ime,jms:jme)  )
 if(.not.allocated(gz1oz0_p)) allocate(gz1oz0_p(ims:ime,jms:jme))
 if(.not.allocated(flhc_p)  ) allocate(flhc_p(ims:ime,jms:jme)  )
 if(.not.allocated(flqc_p)  ) allocate(flqc_p(ims:ime,jms:jme)  )
 if(.not.allocated(hfx_p)   ) allocate(hfx_p(ims:ime,jms:jme)   )
 if(.not.allocated(hpbl_p)  ) allocate(hpbl_p(ims:ime,jms:jme)  )
 if(.not.allocated(lh_p)    ) allocate(lh_p(ims:ime,jms:jme)    )
 if(.not.allocated(mavail_p)) allocate(mavail_p(ims:ime,jms:jme))
 if(.not.allocated(mol_p)   ) allocate(mol_p(ims:ime,jms:jme)   )
 if(.not.allocated(psih_p)  ) allocate(psih_p(ims:ime,jms:jme)  )
 if(.not.allocated(psim_p)  ) allocate(psim_p(ims:ime,jms:jme)  )
 if(.not.allocated(q2_p)    ) allocate(q2_p(ims:ime,jms:jme)    )
 if(.not.allocated(qfx_p)   ) allocate(qfx_p(ims:ime,jms:jme)   )
 if(.not.allocated(qgh_p)   ) allocate(qgh_p(ims:ime,jms:jme)   )
 if(.not.allocated(qsfc_p)  ) allocate(qsfc_p(ims:ime,jms:jme)  )
 if(.not.allocated(regime_p)) allocate(regime_p(ims:ime,jms:jme))
 if(.not.allocated(rmol_p)  ) allocate(rmol_p(ims:ime,jms:jme)  )
 if(.not.allocated(t2m_p)   ) allocate(t2m_p(ims:ime,jms:jme)   )
 if(.not.allocated(tsk_p)   ) allocate(tsk_p(ims:ime,jms:jme)   )
 if(.not.allocated(th2m_p)  ) allocate(th2m_p(ims:ime,jms:jme)  )
 if(.not.allocated(u10_p)   ) allocate(u10_p(ims:ime,jms:jme)   )
 if(.not.allocated(ust_p)   ) allocate(ust_p(ims:ime,jms:jme)   )
 if(.not.allocated(ustm_p)  ) allocate(ustm_p(ims:ime,jms:jme)  )
 if(.not.allocated(v10_p)   ) allocate(v10_p(ims:ime,jms:jme)   )
 if(.not.allocated(wspd_p)  ) allocate(wspd_p(ims:ime,jms:jme)  )
 if(.not.allocated(xland_p) ) allocate(xland_p(ims:ime,jms:jme) )
 if(.not.allocated(zol_p)   ) allocate(zol_p(ims:ime,jms:jme)   )
 if(.not.allocated(znt_p)   ) allocate(znt_p(ims:ime,jms:jme)   )

 if(config_frac_seaice) then
    if(.not.allocated(sst_p)      ) allocate(sst_p(ims:ime,jms:jme)      )
    if(.not.allocated(xice_p)     ) allocate(xice_p(ims:ime,jms:jme)     )

    if(.not.allocated(br_sea)     ) allocate(br_sea(ims:ime,jms:jme)     )
    if(.not.allocated(chs_sea)    ) allocate(chs_sea(ims:ime,jms:jme)    )
    if(.not.allocated(chs2_sea)   ) allocate(chs2_sea(ims:ime,jms:jme)   )
    if(.not.allocated(cqs2_sea)   ) allocate(cqs2_sea(ims:ime,jms:jme)   )
    if(.not.allocated(cpm_sea)    ) allocate(cpm_sea(ims:ime,jms:jme)    )
    if(.not.allocated(flhc_sea)   ) allocate(flhc_sea(ims:ime,jms:jme)   )
    if(.not.allocated(flqc_sea)   ) allocate(flqc_sea(ims:ime,jms:jme)   )
    if(.not.allocated(gz1oz0_sea) ) allocate(gz1oz0_sea(ims:ime,jms:jme) )
    if(.not.allocated(hfx_sea)    ) allocate(hfx_sea(ims:ime,jms:jme)    )
    if(.not.allocated(qfx_sea)    ) allocate(qfx_sea(ims:ime,jms:jme)    )
    if(.not.allocated(mavail_sea) ) allocate(mavail_sea(ims:ime,jms:jme) )
    if(.not.allocated(mol_sea)    ) allocate(mol_sea(ims:ime,jms:jme)    )
    if(.not.allocated(lh_sea)     ) allocate(lh_sea(ims:ime,jms:jme)     )
    if(.not.allocated(psih_sea)   ) allocate(psih_sea(ims:ime,jms:jme)   )
    if(.not.allocated(psim_sea)   ) allocate(psim_sea(ims:ime,jms:jme)   )
    if(.not.allocated(qgh_sea)    ) allocate(qgh_sea(ims:ime,jms:jme)    )
    if(.not.allocated(qsfc_sea)   ) allocate(qsfc_sea(ims:ime,jms:jme)   )
    if(.not.allocated(regime_sea) ) allocate(regime_sea(ims:ime,jms:jme) )
    if(.not.allocated(rmol_sea)   ) allocate(rmol_sea(ims:ime,jms:jme)   )
    if(.not.allocated(tsk_sea)    ) allocate(tsk_sea(ims:ime,jms:jme)    )
    if(.not.allocated(ust_sea)    ) allocate(ust_sea(ims:ime,jms:jme)    )
    if(.not.allocated(ustm_sea)   ) allocate(ustm_sea(ims:ime,jms:jme)   )
    if(.not.allocated(wspd_sea)   ) allocate(wspd_sea(ims:ime,jms:jme)   )
    if(.not.allocated(xland_sea)  ) allocate(xland_sea(ims:ime,jms:jme)  )
    if(.not.allocated(zol_sea)    ) allocate(zol_sea(ims:ime,jms:jme)    )
    if(.not.allocated(znt_sea)    ) allocate(znt_sea(ims:ime,jms:jme)    )

    if(.not.allocated(cd_sea)     ) allocate(cd_sea(ims:ime,jms:jme)     )
    if(.not.allocated(cda_sea)    ) allocate(cda_sea(ims:ime,jms:jme)    )
    if(.not.allocated(ck_sea)     ) allocate(ck_sea(ims:ime,jms:jme)     )
    if(.not.allocated(cka_sea)    ) allocate(cka_sea(ims:ime,jms:jme)    )
    if(.not.allocated(t2m_sea)    ) allocate(t2m_sea(ims:ime,jms:jme)    )
    if(.not.allocated(th2m_sea)   ) allocate(th2m_sea(ims:ime,jms:jme)   )
    if(.not.allocated(q2_sea)     ) allocate(q2_sea(ims:ime,jms:jme)     )
    if(.not.allocated(u10_sea)    ) allocate(u10_sea(ims:ime,jms:jme)    )
    if(.not.allocated(v10_sea)    ) allocate(v10_sea(ims:ime,jms:jme)    )

    if(.not.allocated(regime_hold)) allocate(regime_hold(ims:ime,jms:jme))
 endif

 sfclayer_select: select case (trim(sfclayer_scheme))

    case("sf_monin_obukhov","sf_monin_obukhov_rev")
       if(.not.allocated(fh_p)) allocate(fh_p(ims:ime,jms:jme))
       if(.not.allocated(fm_p)) allocate(fm_p(ims:ime,jms:jme))
       if(config_frac_seaice) then
          if(.not.allocated(fh_sea)) allocate(fh_sea(ims:ime,jms:jme))
          if(.not.allocated(fm_sea)) allocate(fm_sea(ims:ime,jms:jme))
       endif

       sfclayer2_select: select case(sfclayer_scheme)

          case("sf_monin_obukhov_rev")
             if(.not.allocated(waterdepth_p)) allocate(waterdepth_p(ims:ime,jms:jme))
             if(.not.allocated(lakedepth_p) ) allocate(lakedepth_p(ims:ime,jms:jme) )
             if(.not.allocated(lakemask_p)  ) allocate(lakemask_p(ims:ime,jms:jme)  )

          case default

       end select sfclayer2_select

    case("sf_mynn")
       if(.not.allocated(snowh_p)) allocate(snowh_p(ims:ime,jms:jme))
       if(.not.allocated(ch_p)   ) allocate(ch_p(ims:ime,jms:jme)   )
       if(.not.allocated(qcg_p)  ) allocate(qcg_p(ims:ime,jms:jme)  )
       if(config_frac_seaice) then
          if(.not.allocated(ch_sea)) allocate(ch_sea(ims:ime,jms:jme))
       endif

    case default

 end select sfclayer_select

 end subroutine allocate_sfclayer

!=================================================================================================================
 subroutine deallocate_sfclayer(configs)
!=================================================================================================================

!input arguments:
 type(mpas_pool_type),intent(in):: configs

!local pointers:
 logical,pointer:: config_frac_seaice
 character(len=StrKIND),pointer:: sfclayer_scheme

!-----------------------------------------------------------------------------------------------------------------

 call mpas_pool_get_config(configs,'config_frac_seaice'    ,config_frac_seaice)
 call mpas_pool_get_config(configs,'config_sfclayer_scheme',sfclayer_scheme   )

 if(allocated(dx_p)    ) deallocate(dx_p    )
 if(allocated(br_p)    ) deallocate(br_p    )
 if(allocated(cd_p)    ) deallocate(cd_p    )
 if(allocated(cda_p)   ) deallocate(cda_p   )
 if(allocated(chs_p)   ) deallocate(chs_p   )
 if(allocated(chs2_p)  ) deallocate(chs2_p  )
 if(allocated(ck_p)    ) deallocate(ck_p    )
 if(allocated(cka_p)   ) deallocate(cka_p   )
 if(allocated(cpm_p)   ) deallocate(cpm_p   )
 if(allocated(cqs2_p)  ) deallocate(cqs2_p  )
 if(allocated(gz1oz0_p)) deallocate(gz1oz0_p)
 if(allocated(flhc_p)  ) deallocate(flhc_p  )
 if(allocated(flqc_p)  ) deallocate(flqc_p  )
 if(allocated(hfx_p)   ) deallocate(hfx_p   )
 if(allocated(hpbl_p)  ) deallocate(hpbl_p  )
 if(allocated(lh_p)    ) deallocate(lh_p    )
 if(allocated(mavail_p)) deallocate(mavail_p)
 if(allocated(mol_p)   ) deallocate(mol_p   )
 if(allocated(psih_p)  ) deallocate(psih_p  )
 if(allocated(psim_p)  ) deallocate(psim_p  )
 if(allocated(q2_p)    ) deallocate(q2_p    )
 if(allocated(qfx_p)   ) deallocate(qfx_p   )
 if(allocated(qgh_p)   ) deallocate(qgh_p   )
 if(allocated(qsfc_p)  ) deallocate(qsfc_p  )
 if(allocated(regime_p)) deallocate(regime_p)
 if(allocated(rmol_p)  ) deallocate(rmol_p  )
 if(allocated(t2m_p)   ) deallocate(t2m_p   )
 if(allocated(tsk_p)   ) deallocate(tsk_p   )
 if(allocated(th2m_p)  ) deallocate(th2m_p  )
 if(allocated(u10_p)   ) deallocate(u10_p   )
 if(allocated(ust_p)   ) deallocate(ust_p   )
 if(allocated(ustm_p)  ) deallocate(ustm_p  )
 if(allocated(v10_p)   ) deallocate(v10_p   )
 if(allocated(wspd_p)  ) deallocate(wspd_p  )
 if(allocated(xland_p) ) deallocate(xland_p )
 if(allocated(zol_p)   ) deallocate(zol_p   )
 if(allocated(znt_p)   ) deallocate(znt_p   )

 if(config_frac_seaice) then
    if(allocated(sst_p)      ) deallocate(sst_p      )
    if(allocated(xice_p)     ) deallocate(xice_p     )

    if(allocated(br_sea)     ) deallocate(br_sea     )
    if(allocated(flhc_p)     ) deallocate(flhc_sea   )
    if(allocated(flqc_p)     ) deallocate(flqc_sea   )
    if(allocated(gz1oz0_sea) ) deallocate(gz1oz0_sea )
    if(allocated(mol_sea)    ) deallocate(mol_sea    )
    if(allocated(psih_sea)   ) deallocate(psih_sea   )
    if(allocated(psim_sea)   ) deallocate(psim_sea   )
    if(allocated(rmol_sea)   ) deallocate(rmol_sea   )
    if(allocated(ust_sea)    ) deallocate(ust_sea    )
    if(allocated(ustm_sea)   ) deallocate(ustm_sea   )
    if(allocated(wspd_sea)   ) deallocate(wspd_sea   )
    if(allocated(zol_sea)    ) deallocate(zol_sea    )
    if(allocated(cd_sea)     ) deallocate(cd_sea     )
    if(allocated(cda_sea)    ) deallocate(cda_sea    )
    if(allocated(ck_sea)     ) deallocate(ck_sea     )
    if(allocated(cka_sea)    ) deallocate(cka_sea    )
    if(allocated(t2m_sea)    ) deallocate(t2m_sea    )
    if(allocated(th2m_sea)   ) deallocate(th2m_sea   )
    if(allocated(q2_sea)     ) deallocate(q2_sea     )
    if(allocated(u10_sea)    ) deallocate(u10_sea    )
    if(allocated(v10_sea)    ) deallocate(v10_sea    )
    if(allocated(regime_hold)) deallocate(regime_hold)

    if(allocated(mavail_sea) ) deallocate(mavail_sea )
    if(allocated(tsk_sea)    ) deallocate(tsk_sea    )
    if(allocated(xland_sea)  ) deallocate(xland_sea  )
    if(allocated(znt_sea)    ) deallocate(znt_sea    )
 endif

 sfclayer_select: select case (trim(sfclayer_scheme))

    case("sf_monin_obukhov","sf_monin_obukhov_rev")
       if(allocated(fh_p)) deallocate(fh_p)
       if(allocated(fm_p)) deallocate(fm_p)
       if(config_frac_seaice) then
          if(allocated(fh_sea)) deallocate(fh_sea)
          if(allocated(fm_sea)) deallocate(fm_sea)
       endif

       sfclayer2_select: select case(sfclayer_scheme)

          case("sf_monin_obukhov_rev")
             if(allocated(waterdepth_p)) deallocate(waterdepth_p)
             if(allocated(lakedepth_p) ) deallocate(lakedepth_p )
             if(allocated(lakemask_p)  ) deallocate(lakemask_p  )

          case default

       end select sfclayer2_select

    case("sf_mynn")
       if(allocated(snowh_p)) deallocate(snowh_p)
       if(allocated(ch_p)   ) deallocate(ch_p   )
       if(allocated(qcg_p)  ) deallocate(qcg_p  )
       if(config_frac_seaice) then
          if(allocated(ch_sea)) deallocate(ch_sea)
       endif

    case default

 end select sfclayer_select

 end subroutine deallocate_sfclayer

!=================================================================================================================
 subroutine sfclayer_from_MPAS(configs,mesh,diag_physics,sfc_input,jts,jte)
!=================================================================================================================

!input arguments:
 type(mpas_pool_type),intent(in):: configs
 type(mpas_pool_type),intent(in):: mesh
 type(mpas_pool_type),intent(in):: sfc_input
 type(mpas_pool_type),intent(inout):: diag_physics

 integer,intent(in):: jts,jte
 integer:: iCell   !index of the MPAS cell stored at column i of block j.

!local variables:
 integer:: i,j,k

!local pointers:
 logical,pointer:: config_frac_seaice
 character(len=StrKIND),pointer:: sfclayer_scheme

 real(kind=RKIND),pointer:: len_disp
 real(kind=RKIND),dimension(:),pointer:: meshDensity
 real(kind=RKIND),dimension(:),pointer:: skintemp,sst,xice,xland
 real(kind=RKIND),dimension(:),pointer:: hpbl,mavail
 real(kind=RKIND),dimension(:),pointer:: br,cpm,chs,chs2,cqs2,flhc,flqc,gz1oz0,hfx,qfx,  &
                                         qgh,qsfc,lh,mol,psim,psih,regime,rmol,ust,ustm, &
                                         wspd,znt,zol

!local pointers specific to monin_obukhov:
 real(kind=RKIND),dimension(:),pointer:: fh,fm

!local pointers specific to mynn:
 real(kind=RKIND),dimension(:),pointer:: ch,qcg,snowh

!-----------------------------------------------------------------------------------------------------------------

!input variables:
 call mpas_pool_get_config(configs,'config_frac_seaice'    ,config_frac_seaice)
 call mpas_pool_get_config(configs,'config_sfclayer_scheme',sfclayer_scheme   )
 call mpas_pool_get_config(configs,'config_len_disp'       ,len_disp          )
 call mpas_pool_get_array(mesh,'meshDensity',meshDensity)

 call mpas_pool_get_array(diag_physics,'hpbl'    ,hpbl    )
 call mpas_pool_get_array(diag_physics,'mavail'  ,mavail  )
 call mpas_pool_get_array(sfc_input   ,'skintemp',skintemp)
 call mpas_pool_get_array(sfc_input   ,'xland'   ,xland   )

!inout variables:
 call mpas_pool_get_array(diag_physics,'br'      ,br      )
 call mpas_pool_get_array(diag_physics,'cpm'     ,cpm     )
 call mpas_pool_get_array(diag_physics,'chs'     ,chs     )
 call mpas_pool_get_array(diag_physics,'chs2'    ,chs2    )
 call mpas_pool_get_array(diag_physics,'cqs2'    ,cqs2    )
 call mpas_pool_get_array(diag_physics,'flhc'    ,flhc    )
 call mpas_pool_get_array(diag_physics,'flqc'    ,flqc    )
 call mpas_pool_get_array(diag_physics,'gz1oz0'  ,gz1oz0  )
 call mpas_pool_get_array(diag_physics,'hfx'     ,hfx     )
 call mpas_pool_get_array(diag_physics,'qfx'     ,qfx     )
 call mpas_pool_get_array(diag_physics,'qgh'     ,qgh     )
 call mpas_pool_get_array(diag_physics,'qsfc'    ,qsfc    )
 call mpas_pool_get_array(diag_physics,'lh'      ,lh      )
 call mpas_pool_get_array(diag_physics,'mol'     ,mol     )
 call mpas_pool_get_array(diag_physics,'psih'    ,psih    )
 call mpas_pool_get_array(diag_physics,'psim'    ,psim    )
 call mpas_pool_get_array(diag_physics,'regime'  ,regime  )
 call mpas_pool_get_array(diag_physics,'rmol'    ,rmol    )
 call mpas_pool_get_array(diag_physics,'ust'     ,ust     )
 call mpas_pool_get_array(diag_physics,'ustm'    ,ustm    )
 call mpas_pool_get_array(diag_physics,'wspd'    ,wspd    )
 call mpas_pool_get_array(diag_physics,'znt'     ,znt     )
 call mpas_pool_get_array(diag_physics,'zol'     ,zol     )

 do j = jts,jte
 do i = its,ite_blk(j)
    iCell = i + (j-1)*ime
    !input variables:
    dx_p(i,j)     = len_disp / meshDensity(iCell)**0.25
    hpbl_p(i,j)   = hpbl(iCell)
    mavail_p(i,j) = mavail(iCell)
    tsk_p(i,j)    = skintemp(iCell)
    xland_p(i,j)  = xland(iCell)

    !inout variables:
    br_p(i,j)     = br(iCell)
    cpm_p(i,j)    = cpm(iCell)
    chs_p(i,j)    = chs(iCell)
    chs2_p(i,j)   = chs2(iCell)
    cqs2_p(i,j)   = cqs2(iCell)
    flhc_p(i,j)   = flhc(iCell)
    flqc_p(i,j)   = flqc(iCell)
    gz1oz0_p(i,j) = gz1oz0(iCell)
    hfx_p(i,j)    = hfx(iCell)
    qfx_p(i,j)    = qfx(iCell)
    qgh_p(i,j)    = qgh(iCell)
    qsfc_p(i,j)   = qsfc(iCell)
    lh_p(i,j)     = lh(iCell)
    mol_p(i,j)    = mol(iCell)
    psim_p(i,j)   = psim(iCell)
    psih_p(i,j)   = psih(iCell)
    regime_p(i,j) = regime(iCell)
    rmol_p(i,j)   = rmol(iCell)
    ust_p(i,j)    = ust(iCell)
    wspd_p(i,j)   = wspd(iCell)
    znt_p(i,j)    = znt(iCell)
    zol_p(i,j)    = zol(iCell)

    !output variables:
    q2_p(i,j)     = 0._RKIND
    t2m_p(i,j)    = 0._RKIND
    th2m_p(i,j)   = 0._RKIND
    u10_p(i,j)    = 0._RKIND
    v10_p(i,j)    = 0._RKIND

    !output variables (optional):
    cd_p(i,j)     = 0._RKIND
    cda_p(i,j)    = 0._RKIND
    ck_p(i,j)     = 0._RKIND
    cka_p(i,j)    = 0._RKIND
    ustm_p(i,j)   = ustm(iCell)
 enddo
 enddo

 if(config_frac_seaice) then
    call mpas_pool_get_array(sfc_input,'sst' ,sst)
    call mpas_pool_get_array(sfc_input,'xice',xice)
    do j = jts,jte
    do i = its,ite_blk(j)
       iCell = i + (j-1)*ime
       sst_p(i,j)      = sst(iCell)
       xice_p(i,j)     = xice(iCell)

       !input variables:
       mavail_sea(i,j) = mavail(iCell)
       tsk_sea(i,j)    = skintemp(iCell)
       xland_sea(i,j)  = xland(iCell)
       !inout variables:
       br_sea(i,j)      = br(iCell)
       cpm_sea(i,j)     = cpm(iCell)
       chs_sea(i,j)     = chs(iCell)
       chs2_sea(i,j)    = chs2(iCell)
       cqs2_sea(i,j)    = cqs2(iCell)
       flhc_sea(i,j)    = flhc(iCell)
       flqc_sea(i,j)    = flqc(iCell)
       gz1oz0_sea(i,j)  = gz1oz0(iCell)
       lh_sea(i,j)      = lh(iCell)
       hfx_sea(i,j)     = hfx(iCell)
       qfx_sea(i,j)     = qfx(iCell)
       mol_sea(i,j)     = mol(iCell)
       psim_sea(i,j)    = psim(iCell)
       psih_sea(i,j)    = psih(iCell)
       qgh_sea(i,j)     = qgh(iCell)
       rmol_sea(i,j)    = rmol(iCell)
       regime_sea(i,j)  = regime(iCell)
       ust_sea(i,j)     = ust(iCell)
       ustm_sea(i,j)    = ustm(iCell)
       wspd_sea(i,j)    = wspd(iCell)
       zol_sea(i,j)     = zol(iCell)
       znt_sea(i,j)     = znt(iCell)
       regime_hold(i,j) = regime(iCell)
       !output variables:
       cd_sea(i,j)      = 0._RKIND
       cda_sea(i,j)     = 0._RKIND
       ck_sea(i,j)      = 0._RKIND
       cka_sea(i,j)     = 0._RKIND
       qsfc_sea(i,j)    = 0._RKIND
       q2_sea(i,j)      = 0._RKIND
       t2m_sea(i,j)     = 0._RKIND
       th2m_sea(i,j)    = 0._RKIND
       u10_sea(i,j)     = 0._RKIND
       v10_sea(i,j)     = 0._RKIND

       !overwrite some local variables for sea-ice cells:
       if(xice_p(i,j).ge.xice_threshold .and. xice_p(i,j).le.1._RKIND) then
          xland_sea(i,j)  = 2._RKIND
          mavail_sea(i,j) = 1._RKIND
          znt_sea(i,j)    = 0.0001_RKIND
          tsk_sea(i,j)    = max(sst_p(i,j),271.4_RKIND)
       else
          xland_sea(i,j)  = xland_p(i,j)
          mavail_sea(i,j) = mavail_p(i,j)
          znt_sea(i,j)    = znt_p(i,j)
          tsk_sea(i,j)    = tsk_p(i,j)
       endif
    enddo
    enddo
 endif

 sfclayer_select: select case (trim(sfclayer_scheme))

    case("sf_monin_obukhov","sf_monin_obukhov_rev")
       call mpas_pool_get_array(diag_physics,'fh',fh)
       call mpas_pool_get_array(diag_physics,'fm',fm)

       do j = jts,jte
       do i = its,ite_blk(j)
          iCell = i + (j-1)*ime
          fh_p(i,j) = fh(iCell)
          fm_p(i,j) = fm(iCell)
          if(config_frac_seaice) then
             fh_sea(i,j) = fh(iCell)
             fm_sea(i,j) = fm(iCell)
          endif
       enddo
       enddo

       sfclayer2_select: select case(sfclayer_scheme)

          case("sf_monin_obukhov_rev")

             do j = jts,jte
             do i = its,ite_blk(j)
                iCell = i + (j-1)*ime
                waterdepth_p(i,j) = 0._RKIND
                lakedepth_p(i,j)  = 0._RKIND
                lakemask_p(i,j)   = 0._RKIND
             enddo
             enddo

          case default

       end select sfclayer2_select

    case("sf_mynn")
       !input variables:
       call mpas_pool_get_array(diag_physics,'qcg'  ,qcg  )
       call mpas_pool_get_array(sfc_input   ,'snowh',snowh)
       !inout variables:
       call mpas_pool_get_array(diag_physics,'ch',ch)

       do j = jts,jte
       do i = its,ite_blk(j)
          iCell = i + (j-1)*ime
          !input variables:
          snowh_p(i,j) = snowh(iCell)
          qcg_p(i,j)   = qcg(iCell)
          !inout variables:
          ch_p(i,j)    = ch(iCell)
          if(config_frac_seaice) then
             ch_sea(i,j) = ch(iCell)
          endif
       enddo
       enddo

    case default

 end select sfclayer_select

 end subroutine sfclayer_from_MPAS

!=================================================================================================================
 subroutine sfclayer_to_MPAS(configs,sfc_input,diag_physics,jts,jte)
!=================================================================================================================

!input arguments:
 type(mpas_pool_type),intent(in):: configs
 type(mpas_pool_type),intent(in):: sfc_input
 integer,intent(in):: jts,jte
 integer:: iCell   !index of the MPAS cell stored at column i of block j.

!inout arguments:
 type(mpas_pool_type),intent(inout):: diag_physics

!local variables:
 integer:: i,j

!local pointers:
 logical,pointer:: config_frac_seaice
 character(len=StrKIND),pointer:: sfclayer_scheme

 real(kind=RKIND),dimension(:),pointer:: br,cpm,chs,chs2,cqs2,flhc,flqc,gz1oz0,hfx,qfx,  &
                                         qgh,qsfc,lh,mol,psim,psih,regime,rmol,ust,wspd, &
                                         znt,zol
 real(kind=RKIND),dimension(:),pointer:: q2,t2m,th2m,u10,v10
 real(kind=RKIND),dimension(:),pointer:: cd,cda,ck,cka,ustm
 real(kind=RKIND),dimension(:),pointer:: xice

!local pointers specific to monin_obukhov:
 real(kind=RKIND),dimension(:),pointer:: fh,fm

!local pointers specific to mynn:
 real(kind=RKIND),dimension(:),pointer:: ch,qcg

!-----------------------------------------------------------------------------------------------------------------

 call mpas_pool_get_config(configs,'config_frac_seaice'    ,config_frac_seaice)
 call mpas_pool_get_config(configs,'config_sfclayer_scheme',sfclayer_scheme   )

!inout variables:
 call mpas_pool_get_array(diag_physics,'br'    ,br    )
 call mpas_pool_get_array(diag_physics,'cpm'   ,cpm   )
 call mpas_pool_get_array(diag_physics,'chs'   ,chs   )
 call mpas_pool_get_array(diag_physics,'chs2'  ,chs2  )
 call mpas_pool_get_array(diag_physics,'cqs2'  ,cqs2  )
 call mpas_pool_get_array(diag_physics,'flhc'  ,flhc  )
 call mpas_pool_get_array(diag_physics,'flqc'  ,flqc  )
 call mpas_pool_get_array(diag_physics,'gz1oz0',gz1oz0)
 call mpas_pool_get_array(diag_physics,'hfx'   ,hfx   )
 call mpas_pool_get_array(diag_physics,'qfx'   ,qfx   )
 call mpas_pool_get_array(diag_physics,'qgh'   ,qgh   )
 call mpas_pool_get_array(diag_physics,'qsfc'  ,qsfc  )
 call mpas_pool_get_array(diag_physics,'lh'    ,lh    )
 call mpas_pool_get_array(diag_physics,'mol'   ,mol   )
 call mpas_pool_get_array(diag_physics,'psih'  ,psih  )
 call mpas_pool_get_array(diag_physics,'psim'  ,psim  )
 call mpas_pool_get_array(diag_physics,'regime',regime)
 call mpas_pool_get_array(diag_physics,'rmol'  ,rmol  )
 call mpas_pool_get_array(diag_physics,'ust'   ,ust   )
 call mpas_pool_get_array(diag_physics,'wspd'  ,wspd  )
 call mpas_pool_get_array(diag_physics,'znt'   ,znt   )
 call mpas_pool_get_array(diag_physics,'zol'   ,zol   )

!output variables:
 call mpas_pool_get_array(diag_physics,'q2'    ,q2    )
 call mpas_pool_get_array(diag_physics,'t2m'   ,t2m   )
 call mpas_pool_get_array(diag_physics,'th2m'  ,th2m  )
 call mpas_pool_get_array(diag_physics,'u10'   ,u10   )
 call mpas_pool_get_array(diag_physics,'v10'   ,v10   )

!output variables (optional):
 call mpas_pool_get_array(diag_physics,'cd'    ,cd    )
 call mpas_pool_get_array(diag_physics,'cda'   ,cda   )
 call mpas_pool_get_array(diag_physics,'ck'    ,ck    )
 call mpas_pool_get_array(diag_physics,'cka'   ,cka   )
 call mpas_pool_get_array(diag_physics,'ustm'  ,ustm  )

!output variables (optional):
 call mpas_pool_get_array(diag_physics,'cd'    ,cd    )
 call mpas_pool_get_array(diag_physics,'cda'   ,cda   )
 call mpas_pool_get_array(diag_physics,'ck'    ,ck    )
 call mpas_pool_get_array(diag_physics,'cka'   ,cka   )

 do j = jts,jte
 do i = its,ite_blk(j)
    iCell = i + (j-1)*ime
    !inout variables:
    br(iCell)     = br_p(i,j)
    cpm(iCell)    = cpm_p(i,j)
    chs(iCell)    = chs_p(i,j)
    chs2(iCell)   = chs2_p(i,j)
    cqs2(iCell)   = cqs2_p(i,j)
    flhc(iCell)   = flhc_p(i,j)
    flqc(iCell)   = flqc_p(i,j)
    gz1oz0(iCell) = gz1oz0_p(i,j)
    hfx(iCell)    = hfx_p(i,j)
    lh(iCell)     = lh_p(i,j)
    mol(iCell)    = mol_p(i,j)
    qfx(iCell)    = qfx_p(i,j)
    qgh(iCell)    = qgh_p(i,j)
    qsfc(iCell)   = qsfc_p(i,j)
    psim(iCell)   = psim_p(i,j)
    psih(iCell)   = psih_p(i,j)
    regime(iCell) = regime_p(i,j)
    rmol(iCell)   = rmol_p(i,j)
    ust(iCell)    = ust_p(i,j)
    wspd(iCell)   = wspd_p(i,j)
    zol(iCell)    = zol_p(i,j)
    znt(iCell)    = znt_p(i,j)
    !output variables:
    q2(iCell)     = q2_p(i,j)
    t2m(iCell)    = t2m_p(i,j)
    th2m(iCell)   = th2m_p(i,j)
    u10(iCell)    = u10_p(i,j)
    v10(iCell)    = v10_p(i,j)
    !output variables (optional):
    cd(iCell)     = cd_p(i,j)
    cda(iCell)    = cda_p(i,j)
    ck(iCell)     = ck_p(i,j)
    cka(iCell)    = cka_p(i,j)
    ustm(iCell)   = ustm_p(i,j)
 enddo
 enddo

 if(config_frac_seaice) then
    call mpas_pool_get_array(sfc_input,'xice',xice)
    do j = jts,jte
    do i = its,ite_blk(j)
       iCell = i + (j-1)*ime
       if(xice(iCell).ge.xice_threshold .and. xice(iCell).le.1._RKIND) then
          br(iCell)     = br_p(i,j)*xice(iCell)     + (1._RKIND-xice(iCell))*br_sea(i,j)
          flhc(iCell)   = flhc_p(i,j)*xice(iCell)   + (1._RKIND-xice(iCell))*flhc_sea(i,j)
          flqc(iCell)   = flqc_p(i,j)*xice(iCell)   + (1._RKIND-xice(iCell))*flqc_sea(i,j)
          gz1oz0(iCell) = gz1oz0_p(i,j)*xice(iCell) + (1._RKIND-xice(iCell))*gz1oz0_sea(i,j)
          mol(iCell)    = mol_p(i,j)*xice(iCell)    + (1._RKIND-xice(iCell))*mol_sea(i,j)
          psih(iCell)   = psih_p(i,j)*xice(iCell)   + (1._RKIND-xice(iCell))*psih_sea(i,j)
          psim(iCell)   = psim_p(i,j)*xice(iCell)   + (1._RKIND-xice(iCell))*psim_sea(i,j)
          rmol(iCell)   = rmol_p(i,j)*xice(iCell)   + (1._RKIND-xice(iCell))*rmol_sea(i,j)
          ust(iCell)    = ust_p(i,j)*xice(iCell)    + (1._RKIND-xice(iCell))*ust_sea(i,j)
          wspd(iCell)   = wspd_p(i,j)*xice(iCell)   + (1._RKIND-xice(iCell))*wspd_sea(i,j)
          zol(iCell)    = zol_p(i,j)*xice(iCell)    + (1._RKIND-xice(iCell))*zol_sea(i,j)
          if(xice(iCell) .ge. 0.5_RKIND) regime(iCell) = regime_hold(i,j)
          !output variables:
          q2(iCell)     = q2_p(i,j)*xice(iCell)   + (1._RKIND-xice(iCell))*q2_sea(i,j)
          t2m(iCell)    = t2m_p(i,j)*xice(iCell)  + (1._RKIND-xice(iCell))*t2m_sea(i,j)
          th2m(iCell)   = th2m_p(i,j)*xice(iCell) + (1._RKIND-xice(iCell))*th2m_sea(i,j)
          u10(iCell)    = u10_p(i,j)*xice(iCell)  + (1._RKIND-xice(iCell))*u10_sea(i,j)
          v10(iCell)    = v10_p(i,j)*xice(iCell)  + (1._RKIND-xice(iCell))*v10_sea(i,j)
          !output variables (optional):
          cd(iCell)     = cd_p(i,j)*xice(iCell)   + (1._RKIND-xice(iCell))*cd_sea(i,j)
          cda(iCell)    = cda_p(i,j)*xice(iCell)  + (1._RKIND-xice(iCell))*cda_sea(i,j)
          ck(iCell)     = ck_p(i,j)*xice(iCell)   + (1._RKIND-xice(iCell))*ck_sea(i,j)
          cka(iCell)    = cka_p(i,j)*xice(iCell)  + (1._RKIND-xice(iCell))*cka_sea(i,j)
          ustm(iCell)   = ustm_p(i,j)*xice(iCell)   + (1._RKIND-xice(iCell))*ustm_sea(i,j)
       endif
    enddo
    enddo
 endif

 sfclayer_select: select case (trim(sfclayer_scheme))

    case("sf_monin_obukhov","sf_monin_obukhov_rev")
       call mpas_pool_get_array(diag_physics,'fh',fh)
       call mpas_pool_get_array(diag_physics,'fm',fm)

       do j = jts,jte
       do i = its,ite_blk(j)
          iCell = i + (j-1)*ime
          fh(iCell) = fh_p(i,j)
          fm(iCell) = fm_p(i,j)
       enddo
       enddo
       if(config_frac_seaice) then
          call mpas_pool_get_array(sfc_input,'xice',xice)
          do j = jts,jte
          do i = its,ite_blk(j)
             iCell = i + (j-1)*ime
             if(xice(iCell).ge.xice_threshold .and. xice(iCell).le.1._RKIND) then
                fh(iCell) = fh_p(i,j)*xice(iCell) + (1._RKIND-xice(iCell))*fh_sea(i,j)
                fm(iCell) = fm_p(i,j)*xice(iCell) + (1._RKIND-xice(iCell))*fm_sea(i,j)
             endif
          enddo
          enddo
       endif

    case("sf_mynn")
       call mpas_pool_get_array(diag_physics,'ch',ch)

       do j = jts,jte
       do i = its,ite_blk(j)
          iCell = i + (j-1)*ime
          ch(iCell) = ch_p(i,j)
       enddo
       enddo
       if(config_frac_seaice) then
          call mpas_pool_get_array(sfc_input,'xice',xice)
          do j = jts,jte
          do i = its,ite_blk(j)
             iCell = i + (j-1)*ime
             if(xice(iCell).ge.xice_threshold .and. xice(iCell).le.1._RKIND) then
                ch(iCell) = ch_p(i,j)*xice(iCell) + (1._RKIND-xice(iCell))*ch_sea(i,j)
             endif
          enddo
          enddo
       endif

    case default

 end select sfclayer_select

 end subroutine sfclayer_to_MPAS

!=================================================================================================================
 subroutine init_sfclayer(configs)
!=================================================================================================================

!input arguments:
 type(mpas_pool_type),intent(in):: configs

!local variables and pointers:
 logical, parameter:: allowed_to_read = .false. !actually not used in subroutine sfclayinit.
 character(len=StrKIND),pointer:: sfclayer_scheme

!CCPP-compliant flags:
 character(len=StrKIND):: errmsg
 integer:: errflg

!-----------------------------------------------------------------------------------------------------------------

!initialization of CCPP-compliant flags:
 errmsg = ' '
 errflg = 0

 call mpas_pool_get_config(configs,'config_sfclayer_scheme',sfclayer_scheme)

 sfclayer_select: select case (trim(sfclayer_scheme))

    case("sf_monin_obukhov")
       call sfclayinit(allowed_to_read)

    case("sf_monin_obukhov_rev")
       call sf_sfclayrev_init(errmsg,errflg)

    case("sf_mynn")
       call sf_mynn_init(errmsg,errflg)

    case default

 end select sfclayer_select

 end subroutine init_sfclayer

!=================================================================================================================
 subroutine driver_sfclayer(itimestep,configs,mesh,diag_physics,sfc_input,jts,jte)
!=================================================================================================================

!input and inout arguments:
 type(mpas_pool_type),intent(in):: mesh
 type(mpas_pool_type),intent(in):: configs
 type(mpas_pool_type),intent(in):: sfc_input

 integer,intent(in):: jts,jte
 integer:: iCell   !index of the MPAS cell stored at column i of block j.
 integer:: jb      !block of the physics grid passed to the parameterization.
 integer,intent(in):: itimestep

!inout arguments:
 type(mpas_pool_type),intent(inout):: diag_physics

!local pointers:
 logical,pointer:: config_do_restart,config_frac_seaice
 character(len=StrKIND),pointer:: sfclayer_scheme
 real(kind=RKIND),dimension(:),pointer:: areaCell

!local variables:
 integer:: initflag
 real(kind=RKIND):: dx

!CCPP-compliant flags:
 character(len=StrKIND):: errmsg
 integer:: errflg

!-----------------------------------------------------------------------------------------------------------------
!call mpas_log_write('')
!call mpas_log_write('--- enter subroutine driver_sfclayer:')

!initialization of CCPP-compliant flags:
 errmsg = ' '
 errflg = 0

 call mpas_pool_get_config(configs,'config_do_restart'     ,config_do_restart )
 call mpas_pool_get_config(configs,'config_frac_seaice'    ,config_frac_seaice)
 call mpas_pool_get_config(configs,'config_sfclayer_scheme',sfclayer_scheme   )

 call mpas_pool_get_array(mesh,'areaCell',areaCell)

!copy all MPAS arrays to rectanguler grid:
 call sfclayer_from_MPAS(configs,mesh,diag_physics,sfc_input,jts,jte)

 dx = sqrt(maxval(areaCell))

 initflag = 1
 if(config_do_restart .or. itimestep > 1) initflag = 0

 sfclayer_select: select case (trim(sfclayer_scheme))

    case("sf_monin_obukhov")
       call mpas_timer_start('sf_monin_obukhov')
       do jb = jts,jte
          call sfclay( &
                      p3d = pres_hyd_p(:,:,jb) , psfc = psfc_p(:,jb)     , t3d = t_p(:,:,jb)        , &
                      u3d = u_p(:,:,jb)        , v3d = v_p(:,:,jb)        , qv3d = qv_p(:,:,jb)       , &
                      dz8w = dz_p(:,:,jb)       , cp       = cp         , g        = gravity    , &
                      rovcp    = rcp        , R        = R_d        , xlv      = xlv        , &
                      chs = chs_p(:,jb)      , chs2 = chs2_p(:,jb)     , cqs2 = cqs2_p(:,jb)     , &
                      cpm = cpm_p(:,jb)      , znt = znt_p(:,jb)      , ust = ust_p(:,jb)      , &
                      pblh = hpbl_p(:,jb)     , mavail = mavail_p(:,jb)   , zol = zol_p(:,jb)      , &
                      mol = mol_p(:,jb)      , regime = regime_p(:,jb)   , psim = psim_p(:,jb)     , &
                      psih = psih_p(:,jb)     , fm = fm_p(:,jb)       , fh = fh_p(:,jb)       , &
                      xland = xland_p(:,jb)    , hfx = hfx_p(:,jb)      , qfx = qfx_p(:,jb)      , &
                      lh = lh_p(:,jb)       , tsk = tsk_p(:,jb)      , flhc = flhc_p(:,jb)     , &
                      flqc = flqc_p(:,jb)     , qgh = qgh_p(:,jb)      , qsfc = qsfc_p(:,jb)     , &
                      rmol = rmol_p(:,jb)     , u10 = u10_p(:,jb)      , v10 = v10_p(:,jb)      , &
                      th2 = th2m_p(:,jb)     , t2 = t2m_p(:,jb)      , q2 = q2_p(:,jb)       , &
                      gz1oz0 = gz1oz0_p(:,jb)   , wspd = wspd_p(:,jb)     , br = br_p(:,jb)       , &
                      isfflx   = isfflx     , dx = dx_p(:,jb)       , svp1     = svp1       , &
                      svp2     = svp2       , svp3     = svp3       , svpt0    = svpt0      , &
                      ep1      = ep_1       , ep2      = ep_2       , karman   = karman     , &
                      eomeg    = eomeg      , stbolt   = stbolt     , P1000mb  = P0         , &
                      ustm = ustm_p(:,jb)     , ck = ck_p(:,jb)       , cka = cka_p(:,jb)      , &
                      cd = cd_p(:,jb)       , cda = cda_p(:,jb)      , isftcflx = isftcflx   , &
                      iz0tlnd  = iz0tlnd    , scm_force_flux = scm_force_flux               , &
                      ids = ids , ide = ide , jds = 1 , jde = 2 , kds = kds , kde = kde , &
                      ims = ims , ime = ime , jms = 1 , jme = 1 , kms = kms , kme = kme , &
                      its = its , ite = ite_blk(jb), jts = 1  , jte = 1  , kts = kts , kte = kte   &
                     )
       enddo

       if(config_frac_seaice) then
          do jb = jts,jte
             call sfclay( &
                         p3d = pres_hyd_p(:,:,jb) , psfc = psfc_p(:,jb)     , t3d = t_p(:,:,jb)        , &
                         u3d = u_p(:,:,jb)        , v3d = v_p(:,:,jb)        , qv3d = qv_p(:,:,jb)       , &
                         dz8w = dz_p(:,:,jb)       , cp       = cp         , g        = gravity    , &
                         rovcp    = rcp        , R        = R_d        , xlv      = xlv        , &
                         chs = chs_sea(:,jb)    , chs2 = chs2_sea(:,jb)   , cqs2 = cqs2_sea(:,jb)   , &
                         cpm = cpm_sea(:,jb)    , znt = znt_sea(:,jb)    , ust = ust_sea(:,jb)    , &
                         pblh = hpbl_p(:,jb)     , mavail = mavail_sea(:,jb) , zol = zol_sea(:,jb)    , &
                         mol = mol_sea(:,jb)    , regime = regime_sea(:,jb) , psim = psim_sea(:,jb)   , &
                         psih = psih_sea(:,jb)   , fm = fm_sea(:,jb)     , fh = fh_sea(:,jb)     , &
                         xland = xland_sea(:,jb)  , hfx = hfx_sea(:,jb)    , qfx = qfx_sea(:,jb)    , &
                         lh = lh_sea(:,jb)     , tsk = tsk_sea(:,jb)    , flhc = flhc_sea(:,jb)   , &
                         flqc = flqc_sea(:,jb)   , qgh = qgh_sea(:,jb)    , qsfc = qsfc_sea(:,jb)   , &
                         rmol = rmol_sea(:,jb)   , u10 = u10_sea(:,jb)    , v10 = v10_sea(:,jb)    , &
                         th2 = th2m_sea(:,jb)   ,  t2 = t2m_sea(:,jb)    , q2 = q2_sea(:,jb)     , &
                         gz1oz0 = gz1oz0_sea(:,jb) , wspd = wspd_sea(:,jb)   , br = br_sea(:,jb)     , &
                         isfflx   = isfflx     , dx = dx_p(:,jb)       , svp1     = svp1       , &
                         svp2     = svp2       , svp3     = svp3       , svpt0    = svpt0      , &
                         ep1      = ep_1       , ep2      = ep_2       , karman   = karman     , &
                         eomeg    = eomeg      , stbolt   = stbolt     , P1000mb  = P0         , &
                         ustm = ustm_sea(:,jb)   , ck = ck_sea(:,jb)     , cka = cka_sea(:,jb)    , &
                         cd = cd_sea(:,jb)     , cda = cda_sea(:,jb)    , isftcflx = isftcflx   , &
                         iz0tlnd  = iz0tlnd    , scm_force_flux = scm_force_flux               , &
                         ids = ids , ide = ide , jds = 1 , jde = 2 , kds = kds , kde = kde , &
                         ims = ims , ime = ime , jms = 1 , jme = 1 , kms = kms , kme = kme , &
                         its = its , ite = ite_blk(jb), jts = 1  , jte = 1  , kts = kts , kte = kte   &
                        )
          enddo
       endif
       call mpas_timer_stop('sf_monin_obukhov')

    case("sf_monin_obukhov_rev")
       call mpas_timer_start('sf_monin_obukhov_rev')
       do jb = jts,jte
          call sfclayrev( &
                  p3d = pres_hyd_p(:,:,jb)     , psfc = psfc_p(:,jb)       , t3d = t_p(:,:,jb)            , &
                  u3d = u_p(:,:,jb)            , v3d = v_p(:,:,jb)          , qv3d = qv_p(:,:,jb)           , &
                  dz8w = dz_p(:,:,jb)           , cp          = cp           , g              = gravity        , &
                  rovcp        = rcp            , R           = R_d          , xlv            = xlv            , &
                  chs = chs_p(:,jb)          , chs2 = chs2_p(:,jb)       , cqs2 = cqs2_p(:,jb)         , &
                  cpm = cpm_p(:,jb)          , znt = znt_p(:,jb)        , ust = ust_p(:,jb)          , &
                  pblh = hpbl_p(:,jb)         , mavail = mavail_p(:,jb)     , zol = zol_p(:,jb)          , &
                  mol = mol_p(:,jb)          , regime = regime_p(:,jb)     , psim = psim_p(:,jb)         , &
                  psih = psih_p(:,jb)         , fm = fm_p(:,jb)         , fh = fh_p(:,jb)           , &
                  xland = xland_p(:,jb)        , hfx = hfx_p(:,jb)        , qfx = qfx_p(:,jb)          , &
                  lh = lh_p(:,jb)           , tsk = tsk_p(:,jb)        , flhc = flhc_p(:,jb)         , &
                  flqc = flqc_p(:,jb)         , qgh = qgh_p(:,jb)        , qsfc = qsfc_p(:,jb)         , &
                  rmol = rmol_p(:,jb)         , u10 = u10_p(:,jb)        , v10 = v10_p(:,jb)          , &
                  th2 = th2m_p(:,jb)         , t2 = t2m_p(:,jb)        , q2 = q2_p(:,jb)           , &
                  gz1oz0 = gz1oz0_p(:,jb)       , wspd = wspd_p(:,jb)       , br = br_p(:,jb)           , &
                  isfflx       = isfflx         , dx = dx_p(:,jb)         , svp1           = svp1           , &
                  svp2         = svp2           , svp3        = svp3         , svpt0          = svpt0          , &
                  ep1          = ep_1           , ep2         = ep_2         , karman         = karman         , &
                  p1000mb      = P0             , lakemask = lakemask_p(:,jb)   , ustm = ustm_p(:,jb)         , &
                  ck = ck_p(:,jb)           , cka = cka_p(:,jb)        , cd = cd_p(:,jb)           , &
                  cda = cda_p(:,jb)          , isftcflx    = isftcflx     , iz0tlnd        = iz0tlnd        , &
                  shalwater_z0 = shalwater_flag , water_depth = waterdepth_p(:,jb) , scm_force_flux = scm_force_flux , &
                  errmsg       = errmsg         , errflg      = errflg                                         , &
                  ids = ids , ide = ide , jds = 1 , jde = 2 , kds = kds , kde = kde                        , &
                  ims = ims , ime = ime , jms = 1 , jme = 1 , kms = kms , kme = kme                        , &
                  its = its , ite = ite_blk(jb), jts = 1  , jte = 1  , kts = kts , kte = kte                          &
                        )
       enddo

       if(config_frac_seaice) then
          do jb = jts,jte
             call sfclayrev( &
                     p3d = pres_hyd_p(:,:,jb)     , psfc = psfc_p(:,jb)       , t3d = t_p(:,:,jb)            , &
                     u3d = u_p(:,:,jb)            , v3d = v_p(:,:,jb)          , qv3d = qv_p(:,:,jb)           , &
                     dz8w = dz_p(:,:,jb)           , cp          = cp           , g              = gravity        , &
                     rovcp        = rcp            , R           = R_d          , xlv            = xlv            , &
                     chs = chs_sea(:,jb)        , chs2 = chs2_sea(:,jb)     , cqs2 = cqs2_sea(:,jb)       , &
                     cpm = cpm_sea(:,jb)        , znt = znt_sea(:,jb)      , ust = ust_sea(:,jb)        , &
                     pblh = hpbl_p(:,jb)         , mavail = mavail_sea(:,jb)   , zol = zol_sea(:,jb)        , &
                     mol = mol_sea(:,jb)        , regime = regime_sea(:,jb)   , psim = psim_sea(:,jb)       , &
                     psih = psih_sea(:,jb)       , fm = fm_sea(:,jb)       , fh = fh_sea(:,jb)         , &
                     xland = xland_sea(:,jb)      , hfx = hfx_sea(:,jb)      , qfx = qfx_sea(:,jb)        , &
                     lh = lh_sea(:,jb)         , tsk = tsk_sea(:,jb)      , flhc = flhc_sea(:,jb)       , &
                     flqc = flqc_sea(:,jb)       , qgh = qgh_sea(:,jb)      , qsfc = qsfc_sea(:,jb)       , &
                     rmol = rmol_sea(:,jb)       , u10 = u10_sea(:,jb)      , v10 = v10_sea(:,jb)        , &
                     th2 = th2m_sea(:,jb)       , t2 = t2m_sea(:,jb)      , q2 = q2_sea(:,jb)         , &
                     gz1oz0 = gz1oz0_sea(:,jb)     , wspd = wspd_sea(:,jb)     , br = br_sea(:,jb)         , &
                     isfflx       = isfflx         , dx = dx_p(:,jb)         , svp1           = svp1           , &
                     svp2         = svp2           , svp3        = svp3         , svpt0          = svpt0          , &
                     ep1          = ep_1           , ep2         = ep_2         , karman         = karman         , &
                     p1000mb      = P0             , lakemask = lakemask_p(:,jb)   , ustm = ustm_sea(:,jb)       , &
                     ck = ck_sea(:,jb)         , cka = cka_sea(:,jb)      , cd = cd_sea(:,jb)         , &
                     cda = cda_sea(:,jb)        , isftcflx    = isftcflx     , iz0tlnd        = iz0tlnd        , &
                     shalwater_z0 = shalwater_flag , water_depth = waterdepth_p(:,jb) , scm_force_flux = scm_force_flux , &
                     errmsg       = errmsg         , errflg      = errflg                                         , &
                     ids = ids , ide = ide , jds = 1 , jde = 2 , kds = kds , kde = kde                        , &
                     ims = ims , ime = ime , jms = 1 , jme = 1 , kms = kms , kme = kme                        , &
                     its = its , ite = ite_blk(jb), jts = 1  , jte = 1  , kts = kts , kte = kte                          &
                           )
          enddo
       endif
       call mpas_timer_stop('sf_monin_obukhov_rev')

    case("sf_mynn")
       call mpas_timer_start('sf_mynn')
       do jb = jts,jte
          call sfclay_mynn( &
                      p3d = pres_hyd_p(:,:,jb) , pi3d = pi_p(:,:,jb)     , psfcpa = psfc_p(:,jb)      , &
                      th3d = th_p(:,:,jb)       , t3d = t_p(:,:,jb)      , u3d = u_p(:,:,jb)         , &
                      v3d = v_p(:,:,jb)        , qv3d = qv_p(:,:,jb)     , qc3d = qc_p(:,:,jb)        , &
                      rho3d = rho_p(:,:,jb)      , dz8w = dz_p(:,:,jb)     , cp       = cp          , &
                      g        = gravity    , rovcp     = rcp      , R        = R_d         , &
                      xlv      = xlv        , chs = chs_p(:,jb)    , chs2 = chs2_p(:,jb)      , &
                      cqs2 = cqs2_p(:,jb)     , cpm = cpm_p(:,jb)    , znt = znt_p(:,jb)       , &
                      ust = ust_p(:,jb)      , pblh = hpbl_p(:,jb)   , mavail = mavail_p(:,jb)    , &
                      zol = zol_p(:,jb)      , mol = mol_p(:,jb)    , regime = regime_p(:,jb)    , &
                      psim = psim_p(:,jb)     , psih = psih_p(:,jb)   , xland = xland_p(:,jb)     , &
                      hfx = hfx_p(:,jb)      , qfx = qfx_p(:,jb)    , lh = lh_p(:,jb)        , &
                      tsk = tsk_p(:,jb)      , flhc = flhc_p(:,jb)   , flqc = flqc_p(:,jb)      , &
                      qgh = qgh_p(:,jb)      , qsfc = qsfc_p(:,jb)   , rmol = rmol_p(:,jb)      , &
                      u10 = u10_p(:,jb)      , v10 = v10_p(:,jb)    , th2 = th2m_p(:,jb)      , &
                      t2 = t2m_p(:,jb)      , q2 = q2_p(:,jb)     , snowh = snowh_p(:,jb)     , &
                      gz1oz0 = gz1oz0_p(:,jb)   , wspd = wspd_p(:,jb)   , br = br_p(:,jb)        , &
                      isfflx   = isfflx     , dx = dx_p(:,jb)     , svp1     = svp1        , &
                      svp2     = svp2       , svp3      = svp3     , svpt0    = svpt0       , &
                      ep1      = ep_1       , ep2       = ep_2     , karman   = karman      , &
                      ustm = ustm_p(:,jb)     , ck = ck_p(:,jb)     , cka = cka_p(:,jb)       , &
                      cd = cd_p(:,jb)       , cda = cda_p(:,jb)    , ch = ch_p(:,jb)        , &
                      qcg = qcg_p(:,jb)      , spp_pbl   = spp_pbl  , isftcflx = isftcflx    , &
                      iz0tlnd  = iz0tlnd    , itimestep = initflag                          , &
                      errmsg   = errmsg     , errflg    = errflg                            , &
                      ids = ids , ide = ide , jds = 1 , jde = 2 , kds = kds , kde = kde , &
                      ims = ims , ime = ime , jms = 1 , jme = 1 , kms = kms , kme = kme , &
                      its = its , ite = ite_blk(jb), jts = 1  , jte = 1  , kts = kts , kte = kte   &
                          )
       enddo

       if(config_frac_seaice) then
          do jb = jts,jte
             call sfclay_mynn( &
                         p3d = pres_hyd_p(:,:,jb) , pi3d = pi_p(:,:,jb)     , psfcpa = psfc_p(:,jb)      , &
                         th3d = th_p(:,:,jb)       , t3d = t_p(:,:,jb)      , u3d = u_p(:,:,jb)         , &
                         v3d = v_p(:,:,jb)        , qv3d = qv_p(:,:,jb)     , qc3d = qc_p(:,:,jb)        , &
                         rho3d = rho_p(:,:,jb)      , dz8w = dz_p(:,:,jb)     , cp       = cp          , &
                         g        = gravity    , rovcp     = rcp      , R        = R_d         , &
                         xlv      = xlv        , chs = chs_sea(:,jb)  , chs2 = chs2_sea(:,jb)    , &
                         cqs2 = cqs2_sea(:,jb)   , cpm = cpm_sea(:,jb)  , znt = znt_sea(:,jb)     , &
                         ust = ust_sea(:,jb)    , pblh = hpbl_p(:,jb)   , mavail = mavail_sea(:,jb)  , &
                         zol = zol_sea(:,jb)    , mol = mol_sea(:,jb)  , regime = regime_sea(:,jb)  , &
                         psim = psim_sea(:,jb)   , psih = psih_sea(:,jb) , xland = xland_sea(:,jb)   , &
                         hfx = hfx_sea(:,jb)    , qfx = qfx_sea(:,jb)  , lh = lh_sea(:,jb)      , &
                         tsk = tsk_sea(:,jb)    , flhc = flhc_sea(:,jb) , flqc = flqc_sea(:,jb)    , &
                         qgh = qgh_sea(:,jb)    , qsfc = qsfc_sea(:,jb) , rmol = rmol_sea(:,jb)    , &
                         u10 = u10_sea(:,jb)    , v10 = v10_sea(:,jb)  , th2 = th2m_sea(:,jb)    , &
                         t2 = t2m_sea(:,jb)    , q2 = q2_sea(:,jb)   , snowh = snowh_p(:,jb)     , &
                         gz1oz0 = gz1oz0_sea(:,jb) , wspd = wspd_sea(:,jb) , br = br_sea(:,jb)      , &
                         isfflx   = isfflx     , dx = dx_p(:,jb)     , svp1     = svp1        , &
                         svp2     = svp2       , svp3      = svp3     , svpt0    = svpt0       , &
                         ep1      = ep_1       , ep2       = ep_2     , karman   = karman      , &
                         ustm = ustm_sea(:,jb)   , ck = ck_sea(:,jb)   , cka = cka_sea(:,jb)     , &
                         cd = cd_sea(:,jb)     , cda = cda_sea(:,jb)  , ch = ch_sea(:,jb)      , &
                         qcg = qcg_p(:,jb)      , spp_pbl   = spp_pbl  , isftcflx = isftcflx    , &
                         iz0tlnd  = iz0tlnd    , itimestep = initflag                          , &
                         errmsg   = errmsg     , errflg    = errflg                            , &
                         ids = ids , ide = ide , jds = 1 , jde = 2 , kds = kds , kde = kde , &
                         ims = ims , ime = ime , jms = 1 , jme = 1 , kms = kms , kme = kme , &
                         its = its , ite = ite_blk(jb), jts = 1  , jte = 1  , kts = kts , kte = kte   &
                             )
          enddo
       endif
       call mpas_timer_stop('sf_mynn')

    case default

 end select sfclayer_select

!copy local arrays to MPAS grid:
 call sfclayer_to_MPAS(configs,sfc_input,diag_physics,jts,jte)

!call mpas_log_write('--- end subroutine driver_sfclayer.')

 end subroutine driver_sfclayer

!=================================================================================================================
 end module mpas_atmphys_driver_sfclayer
!=================================================================================================================
