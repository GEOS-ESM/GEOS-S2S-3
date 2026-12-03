#include "MAPL_Generic.h"

module assim_mod
  use ESMF
  use MAPL_Mod  
  use MAPL_ConstantsMod, only: MAPL_PI

  implicit none

  private
  ! Public interfaces
  public :: assim, laplace, blendsub, assimwts

  type(ESMF_Grid)  :: grid
  type(ESMF_Field) :: field
  character(len=ESMF_MAXSTR), parameter :: Iam = 'Satellite Chla Assim'

  ! Module parameters
  real, parameter :: flagl = mapl_undef, flagm = 0.0
  real, parameter :: wtmon = 0.25, epsilon = 0.0001
  integer         :: status, nsea
  integer         :: i,j
  integer         :: nlimo,nlimc

contains

  subroutine assim(GC,rh,iyr,imo,iday,im,jm,lons,lats,P,satchl,achlmon,  &
                   frice,cchlratio,cnratio,cfratio,wtmod,ifst,mask,depth,rc)

  !  Blends satellite and model chlorophyll data together.  Satellite
  !  represents truth field, although weight functions are definable. 
    
#include "definebio.h"

        type(ESMF_GridComp), intent(in) :: GC     ! Gridded component 
        type(ESMF_RouteHandle), intent(inout) :: rh
        integer, optional, intent(inout) :: rc

        integer iyr,iday,imo,im,jm,km,ifst
        real lons(im,jm),lats(im,jm)
        real P(im,jm,ntyp)
        real satchl(im,jm)
        real chlsat(im,jm)
        real achlmon(im,jm)
        real frice(im,jm),cchlratio(im,jm)
        real cnratio,cfratio
        real wtmod(im,jm)
        real mask(im,jm)
        real depth(im,jm)

        integer n
        real rmins,rmaxs,chlsmonwt,tot,wti
        real deltaC,deltaN,deltaS,deltaF,deltaF2,deltaC2,Fndia,mdeltaC
        real fn,bn,bf,Pn
        real chlmod(im,jm)
        real chls(im,jm)
        real flap(im,jm),flapb(im,jm)
        real cblend(im,jm)
        real tdata(im,jm)
        real rmins2,rmaxs2

        cblend=0.0

        where (achlmon>=flagl)
          achlmon=0.0
        elsewhere (mask==0.0)
          achlmon=flagl
        endwhere

        chlsat = satchl

        where (chlsat>=flagl)
          chlsat=0.0
        elsewhere (mask==0.0)
          chlsat=flagl
        endwhere

        !where(chlsat>10.0) chlsat=0.0
        !where(achlmon>10.0) achlmon=0.0
        !achlmon=min(achlmon,10.0)

  !   Regional weights
          
        if (ifst .eq. 0) then
         ifst = 1
!         write(6,*)'Min, max, Monthly Mean Chl = ', minval(achlmon), maxval(achlmon)
         call assimwts(GC,rh,imo,im,jm,lats,lons,wtmod,achlmon,mask,rc=status); 
         VERIFY_(STATUS)
        endif  !ifst

  !  Satellite data
        rmins = 9999.0
        rmaxs = -9999.0
        nsea = 0
        do j = 1,jm
         do i = 1,im
          if (chlsat(i,j).gt.flagm .and. chlsat(i,j).lt.flagl)then
           rmins = min(rmins,chlsat(i,j))
           rmaxs = max(rmaxs,chlsat(i,j))
           nsea = nsea+1
          endif
         enddo !i
        enddo  !j

  !  Create im,jm oriented model data
        chlmod = 0.0
        do n = nnut+1,npe
         do j = 1,jm
          do i = 1,im
            if (mask(i,j)>0.0) chlmod(i,j) = chlmod(i,j) + P(i,j,n)
          enddo    !i
         enddo     !j
        enddo       !n

  !  Convert to log; only use Assimilation points which are co-located
  !  with model points
        chls = 0.0
        do j = 1,jm
         do i = 1,im
          if (chlmod(i,j).gt.flagm .and. chlmod(i,j).lt.flagl)then
           chlmod(i,j) = min(chlmod(i,j),10.0)
           chlmod(i,j) = log10(chlmod(i,j)) + 3.0
          else
           chlmod(i,j) = 0.0
          endif
          if (chlsat(i,j).gt.flagm .and. chlsat(i,j).lt.flagl   .and. &
              achlmon(i,j).gt.flagm .and. achlmon(i,j).lt.flagl .and. &
              chlmod(i,j).lt.flagl)  then
           chlsmonwt = (1.0-wtmon)*chlsat(i,j) + wtmon*achlmon(i,j)
           chls(i,j) = log10(chlsmonwt) + 3.0
           chls(i,j) = (1.0-wtmod(i,j))*chls(i,j) + wtmod(i,j)*chlmod(i,j)
          endif
         enddo !i
        enddo  !j

  !   ice exclusion
        where (frice .gt. 0.0) chls = 0.0

  !  Laplacian of the satellite data

        call laplace(GC,rh,im,jm,chlmod,flap,rc=status);  VERIFY_(STATUS)

  !  Blended field
        do j = 1,jm
         do i = 1,im
          if (chls(i,j) .gt. flagm)then
           cblend(i,j) = chls(i,j)
          else
           cblend(i,j) = chlmod(i,j)
          endif
         enddo
        enddo

  !  Perform blending
        call blendsub(GC,rh,im,jm,flap,chls,flapb,cblend,mask,rc=status); 
        VERIFY_(STATUS)

  !  Remove log

        do j = 1,jm
         do i = 1,im
          cblend(i,j) = 10.0**(cblend(i,j)-3.0)
         enddo
        enddo

        if (nsea .le. 0)then
         !write(6,'(A,I3,I3,I4)')'No Assimilation Chl Data for Day, Mon, Year ',iday,imo,iyr
         return
        else
         write(6,'(A,I3,I3,I4)')'Chl Assimilated data available Day, Mon, Year ', &
                                 iday,imo,iyr
         write(6,*)'Min, max, Chl Assimilation data = ',rmins,rmaxs
         write(6,*)'no. Chl Assimilation data = ', nsea
        endif

        rmins2 = 9999.0
        rmaxs2 = -9999.0

        nlimo=0
        nlimc=0

  !  Re-initialize
        do j = 1,jm
         do i = 1,im
          if(mask(i,j) == 0.0) cycle
          tot = 0.0
          do n = nnut+1,npe
           tot = tot + P(i,j,n)
          enddo
          tot = max(tot,1.0E-36)
          deltaC = cblend(i,j) - tot
  !         deltaC = deltaC/2.0   !incremental re-init
          if (depth(i,j)>200.0 .and. maxval(P(i,j,nnut+1:npe)) .gt. 3.0) then
           if (deltaC .gt. 0.0) then 
             deltaC = 0.0
             nlimo=nlimo+1
           endif
          elseif (depth(i,j)<=200.0 .and. maxval(P(i,j,nnut+1:npe)) .gt. 5.0) then
           if (deltaC .gt. 0.0) then 
             deltaC = 0.0
             nlimc=nlimc+1
           endif
          endif
!
          fndia = P(i,j,nnut+1)/tot
          if (frice(i,j) .le. 0.0) then   !do not assim over ice
           do n = nnut+1,npe
            if (tot>0.0 .and. P(i,j,n)>0.0) then 
             fn = P(i,j,n)/tot
             P(i,j,n) = P(i,j,n) + fn*deltaC
            endif
           enddo

           rmins2 = min(rmins2,deltaC)
           rmaxs2 = max(rmaxs2,deltaC)

  !    multi-variate adjustments
  !     nitrate
           bn = cchlratio(i,j)/cnratio
           deltaN = deltaC*bn
           Pn  = P(i,j,1) + deltaN
           Pn = max(Pn,0.5*P(i,j,1))
           P(i,j,1) = Pn
  !     silica
           if (P(i,j,5) .lt. 0.01)then
            Pn  = P(i,j,3) - 0.01*P(i,j,3)
            P(i,j,3) = Pn
           else
            deltaS = fndia*deltaC*bn*2.0
            Pn  = P(i,j,3) + deltaS
            Pn = max(Pn,0.5*P(i,j,3))
            P(i,j,3) = Pn
           endif
  !     iron
           bf = cchlratio(i,j)/cfratio
           deltaF = deltaC*bf
           if (deltaF .lt. 0.0)then
            wti = 33.33*P(i,j,4) - 4.9994
            wti = min(wti,1.0)
            wti = max(wti,-1.0)
            Pn  = P(i,j,4) + wti*deltaF
            Pn = max(Pn,0.5*P(i,j,4))
            P(i,j,4) = Pn
           else
            Pn  = P(i,j,4) + deltaF
            Pn = max(Pn,0.5*P(i,j,4))
            P(i,j,4) = Pn
           endif
           deltaF2 = deltaC2*bf
          endif
         enddo
        enddo

        write(6,*)'no. nlimo nlimc = ', nlimo, nlimc
        !write(6,*)'Mm  deltaC ', rmins2,rmaxs2, minval(cblend), maxval(cblend)

        P = max(P,0.0) 

        return
  end subroutine assim

  ! **********************************************************************
  subroutine laplace(GC,rh,igrd,jgrd,data,flap,rc)

  !  Computes Laplacian of input data file.  Outputs Laplacian data
  !  file for use in CRAM (blending).  Does not include delta x and 
  !  delta y terms because they cancel out in CRAM method.

        type(ESMF_GridComp), intent(in) :: GC     
        type(ESMF_RouteHandle),  intent(inout) :: rh
        integer, optional, intent(inout) :: rc
        integer          :: igrd, jgrd
        real, intent(in) :: data(:,:)
        real, intent(inout) :: flap(:,:)

        real, pointer       :: ptr(:,:)
        real term(5)

        call ESMF_GridCompGet( GC, grid=grid, rc=status); VERIFY_(STATUS)
        allocate(ptr(0:igrd+1,0:jgrd+1))
        ptr=0.
        field = ESMF_FieldCreate(grid, ptr, &
                  totalLWidth=[1,1], totalUWidth=[1,1],rc=status); VERIFY_(STATUS)
        call ESMF_FieldGet(field, farrayPtr=ptr,rc=status); VERIFY_(STATUS)
        ptr(1:igrd,1:jgrd)=data
        call ESMF_FieldHalo(field, rh, rc=status); VERIFY_(STATUS)

  !  Compute Laplacian (ignore deltax,y terms in denominator -- will
  !  cancel out in the matrix solution)
  !   Laplacian

        where (ptr>flagl) ptr=flagl

        flap=0.0
        do j = 1,jgrd
         do i = 1,igrd
          term(1) = ptr(i,j-1)
          term(2) = ptr(i-1,j)
          term(3) = -4.0*ptr(i,j)
          term(4) = ptr(i+1,j)
          term(5) = ptr(i,j+1)
          where(term>=flagl) term=0.0
          flap(i,j)=sum(term)
         enddo
        enddo

        call ESMF_FieldHalo(field, rh, rc=status); VERIFY_(STATUS)
        call ESMF_FieldDestroy(field, rc=status); VERIFY_(STATUS)

        deallocate(ptr)

        return
  end subroutine laplace

  ! *********************************************************************
  subroutine blendsub(GC,rh,igrd,jgrd,flap,chls,flapb,cblend,mask,rc)

  !  Subroutine that actually performs the blended analysis.

        type(ESMF_GridComp), intent(in)  :: GC 
        type(ESMF_RouteHandle), intent(inout) :: rh
        integer, optional, intent(inout) :: rc

        integer igrd,jgrd
        real chls(:,:)
        real flap(:,:)
        real flapb(:,:)
        real cblend(:,:)
        real mask(:,:)

        real, pointer  :: ptr(:,:)
        real alpha,alphaR,rmax,rmax1,rmin,R
        real term(5)
        integer, parameter ::  nmaxitr=50000
        integer m,ii

        call ESMF_GridCompGet( GC, grid=grid, rc=status); VERIFY_(STATUS)
        allocate(ptr(0:igrd+1,0:jgrd+1))
        ptr=0.
        field = ESMF_FieldCreate(grid, ptr, &
                  totalLWidth=[1,1], totalUWidth=[1,1],rc=status); VERIFY_(STATUS)
        call ESMF_FieldGet(field, farrayPtr=ptr,rc=status); VERIFY_(STATUS)
        ptr(1:igrd,1:jgrd)=cblend
        call ESMF_FieldHalo(field, rh, rc=status); VERIFY_(STATUS)
        
        where (ptr>flagl) ptr=flagl

  !  Use iteration to converge blended product to pre-specified limit
        alpha = 0.1
        rmax1 = 9999.0
        m = 0
        do ii=1,nmaxitr
!        do while (rmax1 .gt. epsilon .and. nsea .gt. 0)
!         m = m+1
         if (rmax1 .gt. epsilon .and. nsea .gt. 0) then
          m = m+1
          flapb=0.0
          do j = 1,jgrd
           do i = 1,igrd
            term(1) = ptr(i,j-1)
            term(2) = ptr(i-1,j)
            term(3) = -4.0*ptr(i,j)
            term(4) = ptr(i+1,j)
            term(5) = ptr(i,j+1)
            where(term>=flagl) term=0.0
            flapb(i,j)=sum(term)
           enddo
          enddo

          rmax = -9999.0
          rmin = 9999.0
          do j = 1,jgrd
           do i = 1,igrd
            if(mask(i,j) == 0.0) cycle
            if (chls(i,j) .gt. 0.0)then
             cblend(i,j) = chls(i,j)
            else
             R = flapb(i,j) - flap(i,j)
             rmax = max(rmax,R)
             rmin = min(rmin,cblend(i,j))
             alphaR = alpha*R
             if (R.lt.0.0 .and. abs(alphaR).ge.cblend(i,j))then
              cblend(i,j) = cblend(i,j)
             else
              cblend(i,j) = cblend(i,j) + alpha*R
             endif
            endif
           enddo
          enddo
          rmax1 = rmax

          if (mod(m,1000) .eq. 0) then 
           write(6,*)'m, Max/Min R = ',m, rmax,rmin
          endif

          if (rmax1 .gt. epsilon .and. ii==nmaxitr) then
           print*, 'Increase size of blendsub iterations ', m
           stop
          endif

         endif
        
         ptr(1:igrd,1:jgrd)=cblend

         call ESMF_FieldHalo(field, rh, rc=status); VERIFY_(STATUS)

        enddo

        if (nsea .gt. 0)  write(6,*) 'Final no iter., Max/Min R = ',m, rmax,rmin

        call ESMF_FieldHalo(field, rh, rc=status); VERIFY_(STATUS)
        call ESMF_FieldDestroy(field, rc=status); VERIFY_(STATUS)

        deallocate(ptr)

        return
  end subroutine blendsub

! ***********************************************************************
  subroutine assimwts(GC,rh,imo,igrd,jgrd,lats,lons,wtmod,achlmon,mask,rc)

  !  Computes weighting functions for model vs. data for assimilation.
  !  Performed regionally and monthly.

        type(ESMF_GridComp), intent(in)  :: GC
        type(ESMF_RouteHandle), intent(inout) :: rh
        integer, optional, intent(inout) :: rc

        integer imo,igrd,jgrd
        real lons(:,:),lats(:,:)
        real mask(:,:)
        real wtmod(:,:)
        real achlmon(:,:)

        real, pointer  :: ptr(:,:)
        real xlonb,ylatb
        integer ii,jj
        integer ist,ind,jst,jnd
        integer icst(igrd,jgrd)

        wtmod = 0.10

        call ESMF_GridCompGet( GC, grid=grid, rc=status); VERIFY_(STATUS)
        allocate(ptr(0:igrd+1,0:jgrd+1))
        ptr=0.
        field = ESMF_FieldCreate(grid, ptr, &
                  totalLWidth=[1,1], totalUWidth=[1,1],rc=status); VERIFY_(STATUS)
        call ESMF_FieldGet(field, farrayPtr=ptr,rc=status); VERIFY_(STATUS)
        ptr(1:igrd,1:jgrd)=mask
        call ESMF_FieldHalo(field, rh, rc=status); VERIFY_(STATUS)

  !   Coastal border points
        icst = 0
        do j = 1,jgrd
         !jst = max(j-1,1)
         jst = j-1
         !jnd = min(j+1,jm)
         jnd = j+1
         do i = 1,igrd
          if (mask(i,j) .gt. 0.0)then
           !ist = max(i-1,1)
           ist = i-1
           !ind = min(i+1,im)
           ind = i+1
           do jj = jst,jnd
            do ii = ist,ind
             if (ptr(ii,jj) .le. 0.0)then
              icst(i,j) = 1
             endif
            enddo
           enddo
          endif
         enddo
        enddo

        call ESMF_FieldHalo(field, rh, rc=status); VERIFY_(STATUS)
        call ESMF_FieldDestroy(field, rc=status); VERIFY_(STATUS)

        deallocate(ptr)

        do j = 1,jgrd
         do i = 1,igrd
          ylatb=lats(i,j)*180./mapl_pi
          xlonb=lons(i,j)*180./mapl_pi
  !   North and Equatorial Indian are contaminated by dust
          if (ylatb.gt.0.0 .and. ylatb.lt.30.0)then
           if (xlonb.gt.30.0 .and. xlonb.le.100.0)then
            if (icst(i,j) .eq. 1)wtmod(i,j) = 1.00
            if (imo.ge.1 .and. imo.le.5)then
  !write(6,*)'Indian: achlmon = ',i,j,achlmon(i,j),nachl(i,j)
             if (wtmod(i,j) .lt. 0.75)wtmod(i,j) = 0.75
             if (achlmon(i,j) .gt. 1.0)then
              if (wtmod(i,j) .lt. 0.90)wtmod(i,j) = 0.90
             endif
            endif
            if (imo.ge.9 .and. imo.le.12)then
  !write(6,*)'Indian 2: achlmon = ',i,j,achlmon(i,j),nachl(i,j)
             if (wtmod(i,j) .lt. 0.75)wtmod(i,j) = 0.75
             if (achlmon(i,j) .gt. 1.0)then
              if (wtmod(i,j) .lt. 0.90)wtmod(i,j) = 0.90
             endif
            endif
           endif
          endif
  !   Congo River high chl is mostly CDOM
          if (ylatb.gt.-30.0 .and. ylatb.lt.6.0)then
           if (xlonb.ge.-5.0 .and. xlonb.lt.30.0)then
  !if (achlmon(i,j).lt.flag)then
  !write(6,*)'Congo: achlmon = ',i,j,achlmon(i,j)
  !endif
            if (achlmon(i,j) .gt. 0.4)wtmod(i,j) = 0.5
            if (achlmon(i,j) .gt. 1.0)wtmod(i,j) = 0.75
            if (achlmon(i,j) .gt. 3.0)wtmod(i,j) = 0.85
            if (icst(i,j) .eq. 1)wtmod(i,j) = 0.85
           endif
          endif
  !   Offshore Mauritania is contaminated by dust
          if (ylatb.ge.6.0 .and. ylatb.lt.30.0 .and.          &
              xlonb.gt.-30.0 .and. xlonb.lt.0.0)then
           if (achlmon(i,j) .gt. 0.7)then
            if (wtmod(i,j) .lt. 0.5)wtmod(i,j) = 0.50
           endif
           if (achlmon(i,j) .gt. 3.0)then
            if (wtmod(i,j) .lt. 0.75)wtmod(i,j) = 0.75
           endif
           if (achlmon(i,j) .gt. 10.0)then
            if (wtmod(i,j) .lt. 1.0)wtmod(i,j) = 1.00
           endif
          endif
  !!   Also Amazon plume is mostly CDOM
  !        if (ylatb.gt.-5.0 .and. ylatb.lt.15.0 .and.          &
  !            xlonb.gt.-65.0 .and. xlonb.lt.-45.0)then
  !!write(6,*)'Amazon: achlmon = ',i,j,achlmon(i,j),nachl(i,j)
  !         if (achlmon(i,j) .gt. 2.0)wtmod(i,j) = 0.85
  !         if (achlmon(i,j) .gt. 4.0)wtmod(i,j) = 0.95
  !        endif
  !   Sea of Okhotsk
          if (ylatb .gt. 40.0)then
           if (xlonb.ge.140.0 .and. xlonb.lt.160.0)then
            if (imo.ge.4 .and. imo.le.11)then
  !if (achlmon(i,j).lt.1000.0)then
  !write(6,*)'Okhotsk: achlmon = ',i,j,achlmon(i,j),nachl(i,j)
  !endif
             if (achlmon(i,j) .gt. 0.45)wtmod(i,j) = 0.75
  !           if (achlmon(i,j) .gt. 1.0)wtmod(i,j) = 0.5
             if (achlmon(i,j) .gt. 10.0)wtmod(i,j) = 0.95
            endif
            if (icst(i,j) .eq. 1)wtmod(i,j) = 1.0
           endif
          endif
  !  Offshore Costa Rica
          if (imo.ge.4 .and. imo.le.7)then
           if (ylatb.le.12.0 .and. ylatb.gt.8.0)then
            if (xlonb.ge.-97.0 .and. xlonb.lt.-85.0)then
  !write(6,*)'Costa Rica: achlmon = ',i,j,achlmon(i,j),nachl(i,j)
             if (achlmon(i,j) .gt. 3.0)wtmod(i,j) = 0.5
  !           if (icst(i,j) .eq. 1)wtmod(i,j) = 0.75
            endif
           endif
          endif
  !  Peru
          if (ylatb.le.5.0 .and. ylatb.gt.-50.0)then
           if (xlonb.ge.-90.0 .and. xlonb.le.-70.0)then
            if (achlmon(i,j) .gt. 0.45)then
             if (wtmod(i,j) .lt. 0.7)wtmod(i,j) = 0.7
             if (icst(i,j) .eq. 1)wtmod(i,j) = 0.5
            endif
           endif
          endif
  !  Make sure coastal regions are at least the minimum
          if (icst(i,j) .eq. 1)then
           if (wtmod(i,j) .lt. 0.75)wtmod(i,j) = 0.75
          endif
         enddo
        enddo

        return
  end subroutine assimwts

end module assim_mod
