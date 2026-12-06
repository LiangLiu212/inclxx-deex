program fisbar

      implicit none
      integer*4 :: z, a, jmax, j
      real*8 :: sbfis,segs,selmax
      character*1000 :: path

      call get_abla07_tables_path(path)

      call abrainit(path)

      print *, "A, Z, JMax?"
      read(5, *) a, z, jmax

      do j=0,jmax
        call barfit(z,a,j,sbfis,segs,selmax)
        print *, j, sbfis
      enddo

end program fisbar

