! Copyright (c) 2024 The University Corporation for Atmospheric Research (UCAR).
!
! Unless noted otherwise source code is licensed under the BSD license.
! Additional copyright and license information can be found in the LICENSE file
! distributed with this code, or at http://mpas-dev.github.com/license.html
!
!=================================================================================================================
 module mpas_atmphys_driver_seaice
 use mpas_kind_types
 use mpas_pool_routines,only: mpas_pool_get_array,mpas_pool_get_config,mpas_pool_type
 use mpas_log

 use mpas_atmphys_constants,only: rcp
 use mpas_atmphys_lsm_shared,only: correct_tsk_over_seaice
 use mpas_atmphys_vars
 use module_sf_noah_seaice_drv
 use module_sf_sfcdiags

 implicit none
 private
 public:: allocate_seaice,   &
          deallocate_seaice, &
          driver_seaice

 logical,parameter:: frpcpn   = .false.

!urban physics: MPAS does not plan to run the urban physics option.
 integer,parameter:: sf_urban_physics = 0 !activate urban canopy model (=0: no urban canopy)


!MPAS driver for parameterization of surface processes over seaice points.
!Laura D. Fowler (laura@ucar.edu) / 2024-03-13.


 contains


!=================================================================================================================
 subroutine allocate_seaice(configs)
!=================================================================================================================

!input arguments:
 type(mpas_pool_type),intent(in):: configs

!local pointers:
 character(len=StrKIND),pointer:: lsm_scheme

!-----------------------------------------------------------------------------------------------------------------

 call mpas_pool_get_config(configs,'config_lsm_scheme',lsm_scheme)

 if(.not.allocated(acsnom_p)    ) allocate(acsnom_p(ims:ime,jms:jme)    )
 if(.not.allocated(acsnow_p)    ) allocate(acsnow_p(ims:ime,jms:jme)    )
 if(.not.allocated(albsi_p)     ) allocate(albsi_p(ims:ime,jms:jme)     )
 if(.not.allocated(br_p)        ) allocate(br_p(ims:ime,jms:jme)        )
 if(.not.allocated(chs_p)       ) allocate(chs_p(ims:ime,jms:jme)       )
 if(.not.allocated(chs2_p)      ) allocate(chs2_p(ims:ime,jms:jme)      )
 if(.not.allocated(cpm_p)       ) allocate(cpm_p(ims:ime,jms:jme)       )
 if(.not.allocated(cqs2_p)      ) allocate(cqs2_p(ims:ime,jms:jme)      )
 if(.not.allocated(qgh_p)       ) allocate(qgh_p(ims:ime,jms:jme)       )
 if(.not.allocated(qsfc_p)      ) allocate(qsfc_p(ims:ime,jms:jme)      )
 if(.not.allocated(glw_p)       ) allocate(glw_p(ims:ime,jms:jme)       )
 if(.not.allocated(grdflx_p)    ) allocate(grdflx_p(ims:ime,jms:jme)    )
 if(.not.allocated(icedepth_p)  ) allocate(icedepth_p(ims:ime,jms:jme)  )
 if(.not.allocated(hfx_p)       ) allocate(hfx_p(ims:ime,jms:jme)       )
 if(.not.allocated(qfx_p)       ) allocate(qfx_p(ims:ime,jms:jme)       )
 if(.not.allocated(lh_p)        ) allocate(lh_p(ims:ime,jms:jme)        )
 if(.not.allocated(rainbl_p)    ) allocate(rainbl_p(ims:ime,jms:jme)    )
 if(.not.allocated(sfc_albedo_p)) allocate(sfc_albedo_p(ims:ime,jms:jme))
 if(.not.allocated(sfc_emiss_p) ) allocate(sfc_emiss_p(ims:ime,jms:jme) )
 if(.not.allocated(sfcrunoff_p) ) allocate(sfcrunoff_p(ims:ime,jms:jme) )
 if(.not.allocated(snoalb_p)    ) allocate(snoalb_p(ims:ime,jms:jme)    )
 if(.not.allocated(snow_p)      ) allocate(snow_p(ims:ime,jms:jme)      )
 if(.not.allocated(snowc_p)     ) allocate(snowc_p(ims:ime,jms:jme)     )
 if(.not.allocated(snowh_p)     ) allocate(snowh_p(ims:ime,jms:jme)     )
 if(.not.allocated(snowsi_p)    ) allocate(snowsi_p(ims:ime,jms:jme)    )
 if(.not.allocated(swdown_p)    ) allocate(swdown_p(ims:ime,jms:jme)    )
 if(.not.allocated(sr_p)        ) allocate(sr_p(ims:ime,jms:jme)        )
 if(.not.allocated(tsk_p)       ) allocate(tsk_p(ims:ime,jms:jme)       )
 if(.not.allocated(xice_p)      ) allocate(xice_p(ims:ime,jms:jme)      )
 if(.not.allocated(z0_p)        ) allocate(z0_p(ims:ime,jms:jme)        )
 if(.not.allocated(znt_p)       ) allocate(znt_p(ims:ime,jms:jme)       )

 if(.not.allocated(tsk_sea)     ) allocate(tsk_sea(ims:ime,jms:jme)     )
 if(.not.allocated(tsk_ice)     ) allocate(tsk_ice(ims:ime,jms:jme)     )
 if(.not.allocated(albsi_p)     ) allocate(albsi_p(ims:ime,jms:jme)     )
 if(.not.allocated(icedepth_p)  ) allocate(icedepth_p(ims:ime,jms:jme)  )
 if(.not.allocated(snowsi_p)    ) allocate(snowsi_p(ims:ime,jms:jme)    )

 if(.not.allocated(tslb_p)) allocate(tslb_p(ims:ime,1:num_soils,jms:jme))

 sf_select: select case(trim(lsm_scheme))
    case("sf_noah")
       if(.not.allocated(noahres_p)) allocate(noahres_p(ims:ime,jms:jme))
       if(.not.allocated(potevp_p) ) allocate(potevp_p(ims:ime,jms:jme) )
       if(.not.allocated(snopcx_p) ) allocate(snopcx_p(ims:ime,jms:jme) )

    case default
 end select sf_select

 end subroutine allocate_seaice

!=================================================================================================================
 subroutine deallocate_seaice(configs)
!=================================================================================================================

!input arguments:
 type(mpas_pool_type),intent(in):: configs

!local pointers:
 character(len=StrKIND),pointer:: lsm_scheme

!-----------------------------------------------------------------------------------------------------------------

 call mpas_pool_get_config(configs,'config_lsm_scheme',lsm_scheme)

 if(allocated(acsnom_p)    ) deallocate(acsnom_p    )
 if(allocated(acsnow_p)    ) deallocate(acsnow_p    )
 if(allocated(albsi_p)     ) deallocate(albsi_p     )
 if(allocated(br_p)        ) deallocate(br_p        )
 if(allocated(chs_p)       ) deallocate(chs_p       )
 if(allocated(chs2_p)      ) deallocate(chs2_p      )
 if(allocated(cpm_p)       ) deallocate(cpm_p       )
 if(allocated(cqs2_p)      ) deallocate(cqs2_p      )
 if(allocated(qgh_p)       ) deallocate(qgh_p       )
 if(allocated(qsfc_p)      ) deallocate(qsfc_p      )
 if(allocated(glw_p)       ) deallocate(glw_p       )
 if(allocated(grdflx_p)    ) deallocate(grdflx_p    )
 if(allocated(icedepth_p)  ) deallocate(icedepth_p  )
 if(allocated(hfx_p)       ) deallocate(hfx_p       )
 if(allocated(qfx_p)       ) deallocate(qfx_p       )
 if(allocated(lh_p)        ) deallocate(lh_p        )
 if(allocated(rainbl_p)    ) deallocate(rainbl_p    )
 if(allocated(sfc_albedo_p)) deallocate(sfc_albedo_p)
 if(allocated(sfc_emiss_p) ) deallocate(sfc_emiss_p )
 if(allocated(sfcrunoff_p) ) deallocate(sfcrunoff_p )
 if(allocated(snoalb_p)    ) deallocate(snoalb_p    )
 if(allocated(snow_p)      ) deallocate(snow_p      )
 if(allocated(snowc_p)     ) deallocate(snowc_p     )
 if(allocated(snowh_p)     ) deallocate(snowh_p     )
 if(allocated(snowsi_p)    ) deallocate(snowsi_p    )
 if(allocated(swdown_p)    ) deallocate(swdown_p    )
 if(allocated(sr_p)        ) deallocate(sr_p        )
 if(allocated(tsk_p)       ) deallocate(tsk_p       )
 if(allocated(xice_p)      ) deallocate(xice_p      )
 if(allocated(z0_p)        ) deallocate(z0_p        )
 if(allocated(znt_p)       ) deallocate(znt_p       )

 if(allocated(chs_sea)     ) deallocate(chs_sea     )
 if(allocated(chs2_sea)    ) deallocate(chs2_sea    )
 if(allocated(cqs2_sea)    ) deallocate(cqs2_sea    )
 if(allocated(cpm_sea)     ) deallocate(cpm_sea     )
 if(allocated(hfx_sea)     ) deallocate(hfx_sea     )
 if(allocated(qfx_sea)     ) deallocate(qfx_sea     )
 if(allocated(qgh_sea)     ) deallocate(qgh_sea     )
 if(allocated(qsfc_sea)    ) deallocate(qsfc_sea    )
 if(allocated(lh_sea)      ) deallocate(lh_sea      )
 if(allocated(tsk_sea)     ) deallocate(tsk_sea     )
 if(allocated(tsk_ice)     ) deallocate(tsk_ice     )
 if(allocated(albsi_p)     ) deallocate(albsi_p     )
 if(allocated(icedepth_p)  ) deallocate(icedepth_p  )
 if(allocated(snowsi_p)    ) deallocate(snowsi_p    )

 if(allocated(tslb_p)) deallocate(tslb_p)

 sf_select: select case(trim(lsm_scheme))
    case("sf_noah")
       if(allocated(noahres_p)) deallocate(noahres_p)
       if(allocated(potevp_p) ) deallocate(potevp_p )
       if(allocated(snopcx_p) ) deallocate(snopcx_p )

    case default
 end select sf_select

 end subroutine deallocate_seaice

!=================================================================================================================
 subroutine seaice_from_MPAS(configs,diag_physics,sfc_input,jts,jte)
!=================================================================================================================

!input and inout arguments:
 type(mpas_pool_type),intent(in):: configs
 type(mpas_pool_type),intent(inout):: diag_physics
 type(mpas_pool_type),intent(inout):: sfc_input
 integer,intent(in):: jts,jte
 integer:: iCell   !index of the MPAS cell stored at column i of block j.

!local pointers:
 character(len=StrKIND),pointer:: convection_scheme, &
                                  lsm_scheme,        &
                                  microp_scheme

 real(kind=RKIND),dimension(:),pointer:: acsnom,acsnow,br,chs,chs2,cpm,cqs2,qgh,qsfc,glw,gsw,grdflx,hfx, &
                                         qfx,lh,noahres,potevp,sfc_albedo,sfc_emiss,sfcrunoff,snopcx,z0, &
                                         znt,raincv,rainncv,sr
 real(kind=RKIND),dimension(:),pointer:: snoalb,snow,snowc,snowh,skintemp,xice
 real(kind=RKIND),dimension(:,:),pointer:: tslb

!local variables and arrays:
 integer:: i,j,n

!-----------------------------------------------------------------------------------------------------------------
!call mpas_log_write('--- enter subroutine seaice_from_MPAS:')

 call mpas_pool_get_config(configs,'config_convection_scheme',convection_scheme)
 call mpas_pool_get_config(configs,'config_lsm_scheme'       ,lsm_scheme       )
 call mpas_pool_get_config(configs,'config_microp_scheme'    ,microp_scheme    )

 call mpas_pool_get_array(diag_physics,'acsnom'    ,acsnom    )
 call mpas_pool_get_array(diag_physics,'acsnow'    ,acsnow    )
 call mpas_pool_get_array(diag_physics,'br'        ,br        )
 call mpas_pool_get_array(diag_physics,'chs'       ,chs       )
 call mpas_pool_get_array(diag_physics,'chs2'      ,chs2      )
 call mpas_pool_get_array(diag_physics,'cpm'       ,cpm       )
 call mpas_pool_get_array(diag_physics,'cqs2'      ,cqs2      )
 call mpas_pool_get_array(diag_physics,'qgh'       ,qgh       )
 call mpas_pool_get_array(diag_physics,'qsfc'      ,qsfc      )
 call mpas_pool_get_array(diag_physics,'glw'       ,glw       )
 call mpas_pool_get_array(diag_physics,'gsw'       ,gsw       )
 call mpas_pool_get_array(diag_physics,'grdflx'    ,grdflx    )
 call mpas_pool_get_array(diag_physics,'hfx'       ,hfx       )
 call mpas_pool_get_array(diag_physics,'qfx'       ,qfx       )
 call mpas_pool_get_array(diag_physics,'lh'        ,lh        )
 call mpas_pool_get_array(diag_physics,'sfc_albedo',sfc_albedo)
 call mpas_pool_get_array(diag_physics,'sfc_emiss' ,sfc_emiss )
 call mpas_pool_get_array(diag_physics,'sfcrunoff' ,sfcrunoff )
 call mpas_pool_get_array(diag_physics,'z0'        ,z0        )
 call mpas_pool_get_array(diag_physics,'znt'       ,znt       )

 call mpas_pool_get_array(sfc_input,'snoalb'  ,snoalb  )
 call mpas_pool_get_array(sfc_input,'snow'    ,snow    )
 call mpas_pool_get_array(sfc_input,'snowc'   ,snowc   )
 call mpas_pool_get_array(sfc_input,'snowh'   ,snowh   )
 call mpas_pool_get_array(sfc_input,'skintemp',skintemp)
 call mpas_pool_get_array(sfc_input,'tslb'    ,tslb    )
 call mpas_pool_get_array(sfc_input,'xice'    ,xice    )

 do j = jts,jte
    do i = its,ite_blk(j)
       iCell = i + (j-1)*ime
       !--- in variables:
       xice_p(i,j)      = xice(iCell)
       glw_p(i,j)       = glw(iCell)
       qgh_p(i,j)       = qgh(iCell)
       snoalb_p(i,j)    = snoalb(iCell)
       br_p(i,j)        = br(iCell)
       chs_p(i,j)       = chs(iCell)
       swdown_p(i,j)    = gsw(iCell)/(1._RKIND-sfc_albedo(iCell))

       !--- inout variables:
       do n = 1,num_soils
          tslb_p(i,n,j) = tslb(n,iCell)
       enddo
       z0_p(i,j)        = z0(iCell)
       snow_p(i,j)      = snow(iCell)
       snowc_p(i,j)     = snowc(iCell)
       snowh_p(i,j)     = snowh(iCell)
       tsk_p(i,j)       = skintemp(iCell)
       cqs2_p(i,j)      = cqs2(iCell)
       acsnom_p(i,j)    = acsnom(iCell)
       acsnow_p(i,j)    = acsnow(iCell)
       sfcrunoff_p(i,j) = sfcrunoff(iCell)
       albsi_p(i,j)     = seaice_albedo_default
       snowsi_p(i,j)    = seaice_snowdepth_min
       icedepth_p(i,j)  = seaice_thickness_default

       !--- output variables:
       hfx_p(i,j)       = hfx(iCell)
       lh_p(i,j)        = lh(iCell)
       qfx_p(i,j)       = qfx(iCell)
       znt_p(i,j)       = znt(iCell)
       grdflx_p(i,j)    = grdflx(iCell)
       qsfc_p(i,j)      = qsfc(iCell)
       chs2_p(i,j)      = chs2(iCell)

       !modify the surface albedo and surface emissivity, and surface temperatures over sea-ice points:
       if(xice(iCell).ge.xice_threshold .and. xice(iCell).le.1._RKIND) then
          sfc_albedo_p(i,j) = (sfc_albedo(iCell) - 0.08_RKIND*(1._RKIND-xice(iCell))) / xice(iCell)
          sfc_emiss_p(i,j)  = (sfc_emiss(iCell) - 0.98_RKIND*(1._RKIND-xice(iCell))) / xice(iCell)
       else
          sfc_emiss_p(i,j)  = sfc_emiss(iCell)
          sfc_albedo_p(i,j) = sfc_albedo(iCell)
       endif
    enddo

    !calculate sea-surface and sea-ice temperatures over sea-ice grid cells:
    call correct_tsk_over_seaice(ims,ime,jms,jme,its,ite_blk(j),j,j,xice_threshold,xice_p, &
                                 tsk_p,tsk_sea,tsk_ice)
    do i = its,ite_blk(j)
       iCell = i + (j-1)*ime
       tsk_p(i,j) = tsk_ice(i,j)
    enddo
 enddo

 do j = jts,jte
    do i = its,ite_blk(j)
       iCell = i + (j-1)*ime
       sr_p(i,j)     = 0._RKIND
       rainbl_p(i,j) = 0._RKIND
    enddo
    if(microp_scheme .ne. 'off') then
       call mpas_pool_get_array(diag_physics,'sr',sr)
       call mpas_pool_get_array(diag_physics,'rainncv',rainncv)
       do i = its,ite_blk(j)
          iCell = i + (j-1)*ime
          sr_p(i,j) = sr(iCell)
          rainbl_p(i,j) = rainbl_p(i,j) + rainncv(iCell)
       enddo
    endif
    if(convection_scheme .ne. 'off') then
       call mpas_pool_get_array(diag_physics,'raincv',raincv)
       do i = its,ite_blk(j)
          iCell = i + (j-1)*ime
          rainbl_p(i,j) = rainbl_p(i,j) + raincv(iCell)
       enddo
    endif
 enddo

 sf_select: select case(trim(lsm_scheme))
    case("sf_noah")
       call mpas_pool_get_array(diag_physics,'noahres',noahres)
       call mpas_pool_get_array(diag_physics,'potevp' ,potevp )
       call mpas_pool_get_array(diag_physics,'snopcx' ,snopcx )

       do j = jts,jte
          do i = its,ite_blk(j)
             iCell = i + (j-1)*ime
             !--- inout and out optional variables:
             noahres_p(i,j) = noahres(iCell)
             potevp_p(i,j)  = potevp(iCell)
             snopcx_p(i,j)  = snopcx(iCell)
          enddo
       enddo

    case default
 end select sf_select

!call mpas_log_write('--- end subroutine seaice_from_MPAS:')

 end subroutine seaice_from_MPAS

!=================================================================================================================
 subroutine seaice_to_MPAS(configs,diag_physics,sfc_input,jts,jte)
!=================================================================================================================

!input and inout arguments:
 type(mpas_pool_type),intent(in):: configs
 type(mpas_pool_type),intent(inout):: diag_physics
 type(mpas_pool_type),intent(inout):: sfc_input
 integer,intent(in):: jts,jte
 integer:: iCell   !index of the MPAS cell stored at column i of block j.

!local pointers:
 character(len=StrKIND),pointer:: lsm_scheme

 real(kind=RKIND),dimension(:),pointer:: acsnom,acsnow,chs,chs2,cpm,cqs2,qgh,qsfc,grdflx,hfx, qfx,lh,noahres, &
                                         potevp,sfc_albedo,sfc_emiss,sfcrunoff,snopcx,z0,znt
 real(kind=RKIND),dimension(:),pointer:: snow,snowc,snowh,skintemp,xice
 real(kind=RKIND),dimension(:,:),pointer:: tslb

!local variables and arrays:
 integer:: i,j,n

!-----------------------------------------------------------------------------------------------------------------
!call mpas_log_write('--- enter subroutine seaice_to_MPAS:')

 call mpas_pool_get_config(configs,'config_lsm_scheme',lsm_scheme)

 call mpas_pool_get_array(diag_physics,'acsnom'    ,acsnom    )
 call mpas_pool_get_array(diag_physics,'acsnow'    ,acsnow    )
 call mpas_pool_get_array(diag_physics,'chs'       ,chs       )
 call mpas_pool_get_array(diag_physics,'chs2'      ,chs2      )
 call mpas_pool_get_array(diag_physics,'cpm'       ,cpm       )
 call mpas_pool_get_array(diag_physics,'cqs2'      ,cqs2      )
 call mpas_pool_get_array(diag_physics,'qgh'       ,qgh       )
 call mpas_pool_get_array(diag_physics,'qsfc'      ,qsfc      )
 call mpas_pool_get_array(diag_physics,'grdflx'    ,grdflx    )
 call mpas_pool_get_array(diag_physics,'hfx'       ,hfx       )
 call mpas_pool_get_array(diag_physics,'qfx'       ,qfx       )
 call mpas_pool_get_array(diag_physics,'lh'        ,lh        )
 call mpas_pool_get_array(diag_physics,'sfc_albedo',sfc_albedo)
 call mpas_pool_get_array(diag_physics,'sfc_emiss' ,sfc_emiss )
 call mpas_pool_get_array(diag_physics,'sfcrunoff' ,sfcrunoff )
 call mpas_pool_get_array(diag_physics,'z0'        ,z0        )
 call mpas_pool_get_array(diag_physics,'znt'       ,znt       )

 call mpas_pool_get_array(sfc_input,'snow'    ,snow    )
 call mpas_pool_get_array(sfc_input,'snowc'   ,snowc   )
 call mpas_pool_get_array(sfc_input,'snowh'   ,snowh   )
 call mpas_pool_get_array(sfc_input,'skintemp',skintemp)
 call mpas_pool_get_array(sfc_input,'tslb'    ,tslb    )
 call mpas_pool_get_array(sfc_input,'xice'    ,xice    )

!--- reconstruct local variables as functions of the seaice fraction:
 do j = jts,jte
    do i = its,ite_blk(j)
       iCell = i + (j-1)*ime
       if(xice_p(i,j).ge.xice_threshold .and. xice_p(i,j).le.1._RKIND) then
          cpm(iCell) = xice_p(i,j)*cpm(iCell) + (1._RKIND-xice_p(i,j))*cpm_sea(i,j)

          chs_p(i,j)  = xice_p(i,j)*chs_p(i,j)  + (1._RKIND-xice_p(i,j))*chs_sea(i,j)
          chs2_p(i,j) = xice_p(i,j)*chs2_p(i,j) + (1._RKIND-xice_p(i,j))*chs2_sea(i,j)
          cqs2_p(i,j) = xice_p(i,j)*cqs2_p(i,j) + (1._RKIND-xice_p(i,j))*cqs2_sea(i,j)
          hfx_p(i,j)  = xice_p(i,j)*hfx_p(i,j)  + (1._RKIND-xice_p(i,j))*hfx_sea(i,j)
          lh_p(i,j)   = xice_p(i,j)*lh_p(i,j)   + (1._RKIND-xice_p(i,j))*lh_sea(i,j)
          qfx_p(i,j)  = xice_p(i,j)*qfx_p(i,j)  + (1._RKIND-xice_p(i,j))*qfx_sea(i,j)
          qgh_p(i,j)  = xice_p(i,j)*qgh_p(i,j)  + (1._RKIND-xice_p(i,j))*qgh_sea(i,j)
          qsfc_p(i,j) = xice_p(i,j)*qsfc_p(i,j) + (1._RKIND-xice_p(i,j))*qsfc_sea(i,j)
          tsk_p(i,j)  = xice_p(i,j)*tsk_p(i,j)  + (1._RKIND-xice_p(i,j))*tsk_sea(i,j)
          sfc_albedo_p(i,j) = xice_p(i,j)*sfc_albedo_p(i,j) + (1._RKIND-xice_p(i,j))*0.08_RKIND
          sfc_emiss_p(i,j)  = xice_p(i,j)*sfc_emiss_p(i,j)  + (1._RKIND-xice_p(i,j))*0.98_RKIND
       endif
    enddo
 enddo

!--- update all variables:
 do j = jts,jte
    do i = its,ite_blk(j)
       iCell = i + (j-1)*ime
       !--- inout variables:
       do n = 1,num_soils
          tslb(n,iCell) = tslb_p(i,n,j)
       enddo
       z0(iCell)        = z0_p(i,j)
       snow(iCell)      = snow_p(i,j)
       snowc(iCell)     = snowc_p(i,j)
       snowh(iCell)     = snowh_p(i,j)
       skintemp(iCell)  = tsk_p(i,j)
       acsnom(iCell)    = acsnom_p(i,j)
       acsnow(iCell)    = acsnow_p(i,j)
       sfcrunoff(iCell) = sfcrunoff_p(i,j)

       !--- output variables:
       znt(iCell)       = znt_p(i,j)
       grdflx(iCell)    = grdflx_p(i,j)

       chs(iCell)  = chs_p(i,j)
       chs2(iCell) = chs2_p(i,j)
       cqs2(iCell) = cqs2_p(i,j)
       qsfc(iCell) = qsfc_p(i,j)
       qgh(iCell)  = qgh_p(i,j)
       hfx(iCell)  = hfx_p(i,j)
       qfx(iCell)  = qfx_p(i,j)
       lh(iCell)   = lh_p(i,j)
       sfc_albedo(iCell) = sfc_albedo_p(i,j)
       sfc_emiss(iCell)  = sfc_emiss_p(i,j)
    enddo
 enddo

 sf_select: select case(trim(lsm_scheme))
    case("sf_noah")
       call mpas_pool_get_array(diag_physics,'noahres',noahres)
       call mpas_pool_get_array(diag_physics,'potevp' ,potevp )
       call mpas_pool_get_array(diag_physics,'snopcx' ,snopcx )

       do j = jts,jte
          do i = its,ite_blk(j)
             iCell = i + (j-1)*ime
             !--- inout and out optional variables:
             noahres(iCell) = noahres_p(i,j)
             potevp(iCell)  = potevp_p(i,j)
             snopcx(iCell)  = snopcx_p(i,j)
          enddo
       enddo

    case default
 end select sf_select

!call mpas_log_write('--- end subroutine seaice_to_MPAS:')

 end subroutine seaice_to_MPAS

!=================================================================================================================
 subroutine driver_seaice(configs,diag_physics,sfc_input,jts,jte)
!=================================================================================================================

!input arguments:
 type(mpas_pool_type),intent(in):: configs
 integer,intent(in):: jts,jte
 integer:: iCell   !index of the MPAS cell stored at column i of block j.
 integer:: jb      !block of the physics grid passed to the parameterization.

!inout arguments:
 type(mpas_pool_type),intent(inout):: diag_physics
 type(mpas_pool_type),intent(inout):: sfc_input

!local pointers:
 character(len=StrKIND),pointer:: lsm_scheme

!-----------------------------------------------------------------------------------------------------------------
!call mpas_log_write(' ')
!call mpas_log_write('--- enter subroutine driver_seaice: xice_threshold = $r',realArgs=(/xice_threshold/))

 call mpas_pool_get_config(configs,'config_lsm_scheme',lsm_scheme)

!copy MPAS arrays to local arrays:
 call seaice_from_MPAS(configs,diag_physics,sfc_input,jts,jte)

 sf_select: select case(trim(lsm_scheme))
    case("sf_noah")
       do jb = jts,jte
          call seaice_noah( &
                   dz8w = dz_p(:,:,jb)         , p8w3d = pres2_hyd_p(:,:,jb) , t3d = t_p(:,:,jb)         , &
                   qv3d = qv_p(:,:,jb)         , xice = xice_p(:,jb)      , snoalb2d = snoalb_p(:,jb)    , &
                   glw = glw_p(:,jb)        , swdown = swdown_p(:,jb)    , rainbl = rainbl_p(:,jb)    , &
                   sr = sr_p(:,jb)         , qgh = qgh_p(:,jb)       , tsk = tsk_p(:,jb)       , &
                   hfx = hfx_p(:,jb)        , qfx = qfx_p(:,jb)      , lh = lh_p(:,jb)        , &
                   grdflx = grdflx_p(:,jb)     , qsfc = qsfc_p(:,jb)      , emiss = sfc_emiss_p(:,jb) , &
                   albedo = sfc_albedo_p(:,jb) , rib = br_p(:,jb)        , cqs2 = cqs2_p(:,jb)      , &
                   chs = chs_p(:,jb)        , chs2 = chs2_p(:,jb)      , z02d = z0_p(:,jb)        , &
                   znt = znt_p(:,jb)        , tslb = tslb_p(:,:,jb)      , snow = snow_p(:,jb)      , &
                   snowc = snowc_p(:,jb)      , snowh2d = snowh_p(:,jb)     , acsnow = acsnow_p(:,jb)    , &
                   acsnom = acsnom_p(:,jb)     , sfcrunoff = sfcrunoff_p(:,jb) , albsi = albsi_p(:,jb)     , &
                   snowsi = snowsi_p(:,jb)     , icedepth = icedepth_p(:,jb)  , dt       = dt_pbl      , &
                   frpcpn = frpcpn       , noahres = noahres_p(:,jb)     , potevp = potevp_p(:,jb)     , &
                   snopcx = snopcx_p(:,jb)                                                     , &
                   seaice_albedo_opt        = seaice_albedo_opt        ,                      &
                   seaice_albedo_default    = seaice_albedo_default    ,                      &
                   seaice_thickness_opt     = seaice_thickness_opt     ,                      &
                   seaice_thickness_default = seaice_thickness_default ,                      &
                   seaice_snowdepth_opt     = seaice_snowdepth_opt     ,                      &
                   seaice_snowdepth_max     = seaice_snowdepth_max     ,                      &
                   seaice_snowdepth_min     = seaice_snowdepth_min     ,                      &
                   xice_threshold           = xice_threshold           ,                      &
                   num_soil_layers          = num_soils                ,                      &
                   sf_urban_physics         = sf_urban_physics         ,                      &
                   ids = ids , ide = ide , jds = 1 , jde = 2 , kds = kds , kde = kde ,    &
                   ims = ims , ime = ime , jms = 1 , jme = 1 , kms = kms , kme = kme ,    &
                   its = its , ite = ite_blk(jb), jts = 1  , jte = 1  , kts = kts , kte = kte      &
                          )
       enddo


    case("sf_noahmp")
       do jb = jts,jte
          call seaice_noah( &
                   dz8w = dz_p(:,:,jb)         , p8w3d = pres2_hyd_p(:,:,jb) , t3d = t_p(:,:,jb)         , &
                   qv3d = qv_p(:,:,jb)         , xice = xice_p(:,jb)      , snoalb2d = snoalb_p(:,jb)    , &
                   glw = glw_p(:,jb)        , swdown = swdown_p(:,jb)    , rainbl = rainbl_p(:,jb)    , &
                   sr = sr_p(:,jb)         , qgh = qgh_p(:,jb)       , tsk = tsk_p(:,jb)       , &
                   hfx = hfx_p(:,jb)        , qfx = qfx_p(:,jb)      , lh = lh_p(:,jb)        , &
                   grdflx = grdflx_p(:,jb)     , qsfc = qsfc_p(:,jb)      , emiss = sfc_emiss_p(:,jb) , &
                   albedo = sfc_albedo_p(:,jb) , rib = br_p(:,jb)        , cqs2 = cqs2_p(:,jb)      , &
                   chs = chs_p(:,jb)        , chs2 = chs2_p(:,jb)      , z02d = z0_p(:,jb)        , &
                   znt = znt_p(:,jb)        , tslb = tslb_p(:,:,jb)      , snow = snow_p(:,jb)      , &
                   snowc = snowc_p(:,jb)      , snowh2d = snowh_p(:,jb)     , acsnow = acsnow_p(:,jb)    , &
                   acsnom = acsnom_p(:,jb)     , sfcrunoff = sfcrunoff_p(:,jb) , albsi = albsi_p(:,jb)     , &
                   snowsi = snowsi_p(:,jb)     , icedepth = icedepth_p(:,jb)  , dt       = dt_pbl      , &
                   frpcpn = frpcpn       ,                                                    &
                   seaice_albedo_opt        = seaice_albedo_opt        ,                      &
                   seaice_albedo_default    = seaice_albedo_default    ,                      &
                   seaice_thickness_opt     = seaice_thickness_opt     ,                      &
                   seaice_thickness_default = seaice_thickness_default ,                      &
                   seaice_snowdepth_opt     = seaice_snowdepth_opt     ,                      &
                   seaice_snowdepth_max     = seaice_snowdepth_max     ,                      &
                   seaice_snowdepth_min     = seaice_snowdepth_min     ,                      &
                   xice_threshold           = xice_threshold           ,                      &
                   num_soil_layers          = num_soils                ,                      &
                   sf_urban_physics         = sf_urban_physics         ,                      &
                   ids = ids , ide = ide , jds = 1 , jde = 2 , kds = kds , kde = kde ,    &
                   ims = ims , ime = ime , jms = 1 , jme = 1 , kms = kms , kme = kme ,    &
                   its = its , ite = ite_blk(jb), jts = 1  , jte = 1  , kts = kts , kte = kte      &
                          )
       enddo

    case default
 end select sf_select

!copy local arrays to MPAS grid:
 call seaice_to_MPAS(configs,diag_physics,sfc_input,jts,jte)

!call mpas_log_write('--- end subroutine driver_seaice:')

 end subroutine driver_seaice

!=================================================================================================================
 end module mpas_atmphys_driver_seaice
!=================================================================================================================
