!> SPK types 9 and 13: the fused evaluators of SPKE09 and SPKE13 (all the
!> components at once) and the windows of prepared queries (pepper_queries'
!> FETCH_WINDOW, SPKR09's choice without its search).
!>
!> - SPKE13 and SPKE09 against HRMINT and LGRINT component by component, on
!>   random records of 2 to 27 states: the same states, to the last bit.
!> - Prepared queries against SPKEZR for type 9 and 13 segments (odd and
!>   even window sizes, more states than a directory holds): at every
!>   state's epoch, just before and after it, at the coverage's ends, at
!>   random epochs and at epochs stepped forward and backward. The same
!>   states, to the last bit.
program test_spk_windows

   use pepper_kinds, only: ip, wp
   use pepper_instance_module, only: pepper_instance, pepper_context, state_query

   implicit none

   character(*), parameter :: spk = 'test_spk_windows.bsp'
   type(pepper_instance), target :: spice
   type(pepper_context), pointer :: ctx
   integer :: failures = 0
   logical :: same = .true.  !! the queries so far gave SPKEZR's states

   ctx => spice%context()
   call test_evaluators()
   call test_query_windows()
   if (failures > 0) then
      print '(i0, a)', failures, ' check(s) failed'
      error stop 1
   end if
   print '(a)', 'test_spk_windows: all checks passed'

contains

   !> Record a check.
   subroutine check(ok, what)
      logical, intent(in) :: ok  !! the check passed
      character(*), intent(in) :: what  !! what was checked
      if (.not. ok) then
         failures = failures + 1
         print '(2a)', 'FAILED: ', what
      end if
   end subroutine check

   !> Delete a file if it exists.
   subroutine delete(file)
      character(*), intent(in) :: file  !! the file name
      integer :: unit, iostat
      open (newunit=unit, file=file, status='old', iostat=iostat)
      if (iostat == 0) close (unit, status='delete')
   end subroutine delete

   !> SPKE13 and SPKE09 against HRMINT and LGRINT, component by component.
   subroutine test_evaluators()
      real(wp) :: record(1 + 7*27), states(6, 27), epochs(27), r(6, 27), st(6), ref(6), x, u
      real(wp) :: yv(2*27), work(2*27, 2), w1(27), f, df
      integer(ip) :: n, i, j, trial
      logical :: same13, same09
      same13 = .true.
      same09 = .true.
      do trial = 1, 400
         n = 2 + mod(trial, 26)
         call random_number(r)
         states(:, 1:n) = 1.0e4_wp*(r(:, 1:n) - 0.5_wp)
         call random_number(epochs)
         epochs(1) = 1000.0_wp*epochs(1)
         do j = 2, n
            epochs(j) = epochs(j - 1) + 10.0_wp + 60.0_wp*epochs(j)
         end do
         call random_number(u)
         x = epochs(1) + u*(epochs(n) - epochs(1))
         if (mod(trial, 7) == 0) x = epochs(1 + mod(trial, n))   ! an epoch of the record
         record(1) = n
         record(2:1 + 6*n) = reshape(states(:, 1:n), [6*n])
         record(2 + 6*n:1 + 7*n) = epochs(1:n)
         ! type 13
         call ctx%spke13(x, record, st)
         do i = 1, 3
            do j = 1, n
               yv(2*j - 1) = states(i, j)
               yv(2*j) = states(i + 3, j)
            end do
            call ctx%hrmint(n, epochs, yv, x, work, f, df)
            ref(i) = f
            ref(i + 3) = df
         end do
         same13 = same13 .and. all(st == ref)
         ! type 9
         call ctx%spke09(x, record, st)
         do i = 1, 6
            yv(1:n) = states(i, 1:n)
            ref(i) = ctx%lgrint(n, epochs, yv, w1, x)
         end do
         same09 = same09 .and. all(st == ref)
         ! the record is not changed (SPKE09 transposed it in place)
         same09 = same09 .and. all(record(2:1 + 6*n) == reshape(states(:, 1:n), [6*n]))
      end do
      call check(.not. ctx%failed(), 'evaluators: no error')
      call check(same13, 'SPKE13: HRMINT''s states, to the last bit')
      call check(same09, 'SPKE09: LGRINT''s states, to the last bit, and its record unchanged')
   end subroutine test_evaluators

   !> Prepared queries of type 9 and 13 segments against SPKEZR.
   subroutine test_query_windows()
      integer(ip), parameter :: n = 250
      integer(ip), parameter :: bodies(4) = [-91_ip, -92_ip, -131_ip, -132_ip]
      real(wp) :: epochs(n), states(6, n), r(1000), t
      integer(ip) :: h, k, b
      call delete(spk)
      do k = 1, n
         epochs(k) = 100.0_wp*(k - 1) + 30.0_wp*sin(0.7_wp*k)
         t = epochs(k)
         states(:, k) = [7000*cos(1e-3*t), 7000*sin(1e-3*t), 100*sin(3e-4*t), &
                         -7*sin(1e-3*t), 7*cos(1e-3*t), 0.03*cos(3e-4*t)]
      end do
      call ctx%spkopn(spk, 'windows', 0_ip, h)
      call ctx%spkw09(h, -91_ip, 399_ip, 'J2000', epochs(1), epochs(n), 'type 9, degree 7', 7_ip, n, states, epochs)
      call ctx%spkw09(h, -92_ip, 399_ip, 'J2000', epochs(1), epochs(n), 'type 9, degree 6', 6_ip, n, states, epochs)
      call ctx%spkw13(h, -131_ip, 399_ip, 'J2000', epochs(1), epochs(n), 'type 13, degree 7', 7_ip, n, states, epochs)
      call ctx%spkw13(h, -132_ip, 399_ip, 'J2000', epochs(1), epochs(n), 'type 13, degree 5', 5_ip, n, states, epochs)
      call ctx%spkcls(h)
      call spice%furnsh(spk)
      call random_number(r)
      same = .true.
      do b = 1, size(bodies)
         ! each state's epoch, just before and after it
         do k = 1, n
            call compare(bodies(b), epochs(k))
            if (k > 1) call compare(bodies(b), epochs(k) - 1.0e-6_wp)
            if (k < n) call compare(bodies(b), epochs(k) + 1.0e-6_wp)
         end do
         ! random epochs, and steps forward and backward
         do k = 1, size(r)
            call compare(bodies(b), epochs(1) + r(k)*(epochs(n) - epochs(1)))
         end do
         do k = 0, 2500
            call compare(bodies(b), epochs(1) + 9.7_wp*k)
         end do
         do k = 2500, 0, -1
            call compare(bodies(b), epochs(1) + 9.7_wp*k + 3.1_wp)
         end do
      end do
      call check(.not. ctx%failed(), 'query windows: no error')
      call check(same, 'query windows: SPKEZR''s states, to the last bit')
      call spice%unload(spk)
      call delete(spk)
   end subroutine test_query_windows

      !> Compare a prepared query with SPKEZR for BODY at ET (one query per
      !> body, kept across the epochs: its windows are reused).
      subroutine compare(body, et)
         integer(ip), intent(in) :: body  !! the body
         real(wp), intent(in) :: et  !! the epoch
         type(state_query), save :: q
         integer(ip), save :: prepared = 0
         real(wp) :: s1(6), s2(6), lt
         character(8) :: name
         write (name, '(i0)') body
         if (prepared /= body) then
            call ctx%prepare_state(q, trim(name), 'EARTH', 'J2000', 'NONE')
            prepared = body
         end if
         call ctx%query_state(q, et, s1, lt)
         call ctx%spkezr(trim(name), et, 'J2000', 'NONE', 'EARTH', s2, lt)
         if (.not. all(s1 == s2) .and. same) print '(a, i0, a, f14.6)', 'query window differs: body ', body, ' at ', et
         same = same .and. all(s1 == s2)
      end subroutine compare

end program test_spk_windows
