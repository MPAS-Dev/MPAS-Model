! Copyright (c) 2016,  Los Alamos National Security, LLC (LANS)
! and the University Corporation for Atmospheric Research (UCAR).
!
! Unless noted otherwise source code is licensed under the BSD license.
! Additional copyright and license information can be found in the
! LICENSE file distributed with this code, or at
! http://mpas-dev.github.com/license.html .
!
module test_core_sorting

   use mpas_derived_types
   use mpas_log

   private

   public :: test_core_test_sorting

   contains

   !***********************************************************************
   !
   !  routine test_core_test_sorting
   !
   !> \brief   Tests performance of sorting routines in framework
   !> \author  Michael Duda
   !> \date    1 September 2016
   !> \details 
   !>  This routine tests the performance of the sorting routines in
   !>  the MPAS framework on various input patterns. Timing information for
   !>  each pattern is written to stderrUnit.
   !
   !-----------------------------------------------------------------------
   subroutine test_core_test_sorting(domain, err)

      use mpas_sort, only : mpas_quicksort
      use mpas_timer, only : mpas_timer_start, mpas_timer_stop

      implicit none

      type (domain_type), intent(inout) :: domain
      integer, intent(out) :: err

      integer :: i, l, r, pivot
      real (kind=RKIND) :: temp
      integer, parameter :: n = 122880
      real (kind=RKIND), dimension(n) :: vals
      integer :: count_start, count_stop, count_rate


      call mpas_log_write('Sorting tests:')
      
      !
      ! Random values
      !
      do i=1,n
          call random_number(vals(i))
      end do
      call system_clock(count=count_start)
      call mpas_timer_start('sorting: random')
      call mpas_quicksort(n, vals)
      call mpas_timer_stop('sorting: random')
      call system_clock(count=count_stop)
      call system_clock(count_rate=count_rate)
      call mpas_log_write('    random input timing         (quicksort): $r', realArgs=(/real(count_stop - count_start) / real(count_rate)/))
      
      !
      ! Values in sorted, ascending order
      !
      do i=1,n
          vals(i) = real(i)
      end do
      call system_clock(count=count_start)
      call mpas_timer_start('sorting: sorted')
      call mpas_quicksort(n, vals)
      call mpas_timer_stop('sorting: sorted')
      call system_clock(count=count_stop)
      call system_clock(count_rate=count_rate)
      call mpas_log_write('    sorted input timing         (quicksort): $r', realArgs=(/real(count_stop - count_start) / real(count_rate)/))
      
      !
      ! Values in sorted, descending order
      !
      do i=1,n
          vals(i) = real(n-i+1)
      end do
      call system_clock(count=count_start)
      call mpas_timer_start('sorting: reverse sorted')
      call mpas_quicksort(n, vals)
      call mpas_timer_stop('sorting: reverse sorted')
      call system_clock(count=count_stop)
      call system_clock(count_rate=count_rate)
      call mpas_log_write('    reverse sorted input timing (quicksort): $r', realArgs=(/real(count_stop - count_start) / real(count_rate)/))
      
      !
      ! Constant values
      !
      vals(:) = 42.0
      call system_clock(count=count_start)
      call mpas_timer_start('sorting: constant')
      call mpas_quicksort(n, vals)
      call mpas_timer_stop('sorting: constant')
      call system_clock(count=count_stop)
      call system_clock(count_rate=count_rate)
      call mpas_log_write('    constant input timing       (quicksort): $r', realArgs=(/real(count_stop - count_start) / real(count_rate)/))

      !
      ! Construct theoretically worst-case input for quicksort based on current
      ! method of chosing pivot element
      !
      do i=1,n
         vals(i) = real(i)
      end do
      r = n
      do l=n-1,1,-1
         ! Swap l and r
         temp = vals(l)
         vals(l) = vals(r)
         vals(r) = temp
      
         pivot = (l+r)/2
      
         ! Swap pivot and r
         temp = vals(pivot)
         vals(pivot) = vals(r)
         vals(r) = temp
      end do
      
      call system_clock(count=count_start)
      call mpas_timer_start('sorting: worst-case')
      call mpas_quicksort(n, vals)
      call mpas_timer_stop('sorting: worst-case')
      call system_clock(count=count_stop)
      call system_clock(count_rate=count_rate)
      call mpas_log_write('    ''worst-case'' input timing   (quicksort): $r', realArgs=(/real(count_stop - count_start) / real(count_rate)/))
      
      call test_core_test_sorting_2dint(err)

   end subroutine test_core_test_sorting


   !***********************************************************************
   !
   !  routine test_core_test_sorting_2dint
   !
   !> \brief   Tests equal-key integer sorting and preservation of associated values
   !
   !-----------------------------------------------------------------------
   subroutine test_core_test_sorting_2dint(err)

      use mpas_sort, only : mpas_quicksort

      implicit none

      integer, intent(out) :: err

      integer, parameter :: n = 8
      integer :: i, m, r, pivot, nseed
      integer, dimension(2,n) :: pairs, expected
      integer, dimension(2) :: temp
      integer, dimension(n) :: keys
      integer, allocatable, dimension(:) :: seed, expected_seed, actual_seed
      real :: rnd
      logical :: failed

      err = 0
      call random_seed(size=nseed)
      allocate(seed(nseed), expected_seed(nseed), actual_seed(nseed))
      call random_seed(get=seed)

      !
      ! For equal keys, only the pivot swaps affect the associated values.
      ! Check the permutation and random-number state, including empty and
      ! single-element arrays.
      !
      do m = 0, n
         pairs(1,:) = 42
         pairs(2,:) = [(i, i=1,n)]
         expected = pairs

         call random_seed(put=seed)
         if (m > 0) then
            do r = m, min(2,m), -1
               call random_number(rnd)
               pivot = 1 + int(rnd * real(r-1))
               temp(:) = expected(:,pivot)
               expected(:,pivot) = expected(:,r)
               expected(:,r) = temp(:)
            end do
         end if
         call random_seed(get=expected_seed)

         call random_seed(put=seed)
         call mpas_quicksort(m, pairs(:,1:m))
         call random_seed(get=actual_seed)

         if (any(pairs /= expected) .or. any(actual_seed /= expected_seed)) then
            err = err + 1
         end if
      end do
      if (err /= 0) call mpas_log_write('    integer pairs, equal keys: FAILURE')

      !
      ! Mixed keys must be sorted without losing or mismatching associated values.
      !
      keys = [3, 1, 3, 2, 1, 2, 3, 1]
      pairs(1,:) = keys
      pairs(2,:) = [(i, i=1,n)]
      call mpas_quicksort(n, pairs)

      failed = any(pairs(1,1:n-1) > pairs(1,2:n))
      do i = 1, n
         if (count(pairs(2,:) == i) /= 1) failed = .true.
      end do
      if (.not. failed) then
         failed = any(pairs(1,:) /= keys(pairs(2,:)))
      end if
      if (failed) then
         err = err + 1
         call mpas_log_write('    integer pairs, mixed keys: FAILURE')
      end if

      call random_seed(put=seed)
      deallocate(seed, expected_seed, actual_seed)

   end subroutine test_core_test_sorting_2dint


end module test_core_sorting
