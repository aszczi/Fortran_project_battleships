program statki
	implicit none
	integer :: plansza_g(10,10), plansza_k(10,10)
	integer :: widok_k(10,10), widok_g(10,10)
	integer :: rozmiary(10)
	integer :: traf_g, traf_k
	integer :: trafienia_na_k(10), trafienia_na_g(10)
	character(len=20) :: nazwy(10)
	logical :: koniec
	integer :: i

	! 0:puste, 1-10:id_statku
	plansza_g = 0; plansza_k = 0
	! 0:nieznane, 1:pudlo, 2:trafione
	widok_g = 0; widok_k = 0
	trafienia_na_k = 0; trafienia_na_g = 0
	traf_g = 0; traf_k = 0

	rozmiary = (/ 4, 3, 3, 2, 2, 2, 1, 1, 1, 1 /)
	nazwy = (/ "czteromasztowca     ", "1. trzymasztowca    ", "2. trzymasztowca    ", &
	           "1. dwumasztowca     ", "2. dwumasztowca     ", "3. dwumasztowca     ", &
	           "1. jednomasztowca   ", "2. jednomasztowca   ", "3. jednomasztowca   ", &
	           "4. jednomasztowca   " /)

	call inicjuj_losowanie()

	print *, "Wprowadz statki (np. A1-A4 dla poziom/pion, lub J10 dla 1-masztowych)"
	do i = 1, 10
		call ustaw_gracza(i)
	end do

	do i = 1, 10
		call ustaw_komputer(i)
	end do

	koniec = .false.
	do while (.not. koniec)
		call rysuj_plansze()
		
		call ruch_gracza()
		if (traf_k == 20) then
			call rysuj_plansze()
			print *, "Wygrywa gracz!"
			koniec = .true.
			exit
		end if
		
		call ruch_komputera()
		if (traf_g == 20) then
			call rysuj_plansze()
			print *, "Wygrywa komputer!"
			koniec = .true.
			exit
		end if
	end do

contains

	subroutine inicjuj_losowanie()
		integer :: n, clock
		integer, allocatable :: seed(:)
		call random_seed(size=n)
		allocate(seed(n))
		call system_clock(count=clock)
		seed = clock + 37 * (/ (i, i=1,n) /)
		call random_seed(put=seed)
		deallocate(seed)
	end subroutine inicjuj_losowanie

	subroutine ustaw_gracza(id)
		integer, intent(in) :: id
		character(len=20) :: wejscie
		integer :: r1, c1, r2, c2, r_min, r_max, c_min, c_max
		logical :: ok

		ok = .false.
		do while (.not. ok)
			call rysuj_plansze()
			
			print *, "Podaj zakres dla ", trim(nazwy(id)), " (dlugosc: ", rozmiary(id), "):"
			read *, wejscie
			call parsuj_zakres(wejscie, r1, c1, r2, c2, ok)
			if (.not. ok) then
				print *, "Zly format."
				cycle
			end if

			r_min = min(r1, r2); r_max = max(r1, r2)
			c_min = min(c1, c2); c_max = max(c1, c2)

			if (r_min /= r_max .and. c_min /= c_max) then
				print *, "Statek musi byc w linii prostej."
				ok = .false.; cycle
			end if
			if (max(r_max - r_min, c_max - c_min) + 1 /= rozmiary(id)) then
				print *, "Zla dlugosc statku."
				ok = .false.; cycle
			end if
			call sprawdz_kolizje(plansza_g, r_min, r_max, c_min, c_max, ok)
			if (.not. ok) then
				print *, "Kolizja lub za blisko innego statku!"
			end if
		end do

		plansza_g(r_min:r_max, c_min:c_max) = id
	end subroutine ustaw_gracza

	subroutine ustaw_komputer(id)
		integer, intent(in) :: id
		integer :: r, c, kierunek, r2, c2
		real :: los
		logical :: ok

		ok = .false.
		do while (.not. ok)
			call random_number(los)
			r = int(los * 10.0) + 1
			call random_number(los)
			c = int(los * 10.0) + 1
			call random_number(los)
			kierunek = int(los * 2.0)

			if (kierunek == 0) then
				r2 = r + rozmiary(id) - 1
				c2 = c
			else
				r2 = r
				c2 = c + rozmiary(id) - 1
			end if

			if (r2 <= 10 .and. c2 <= 10) then
				call sprawdz_kolizje(plansza_k, r, r2, c, c2, ok)
				if (ok) then
					plansza_k(r:r2, c:c2) = id
				end if
			end if
		end do
	end subroutine ustaw_komputer

	subroutine parsuj_zakres(str, r1, c1, r2, c2, ok)
		character(len=*), intent(in) :: str
		integer, intent(out) :: r1, c1, r2, c2
		logical, intent(out) :: ok
		integer :: myslnik
		character(len=10) :: p1, p2

		ok = .true.
		myslnik = index(str, '-')
		if (myslnik > 0) then
			p1 = str(1:myslnik-1)
			p2 = str(myslnik+1:)
		else
			p1 = str
			p2 = str
		end if

		call parsuj_pole(p1, r1, c1, ok)
		if (.not. ok) return
		call parsuj_pole(p2, r2, c2, ok)
	end subroutine parsuj_zakres

	subroutine parsuj_pole(str, r, c, ok)
		character(len=*), intent(in) :: str
		integer, intent(out) :: r, c
		logical, intent(out) :: ok
		character(len=1) :: litera
		integer :: ios

		ok = .false.
		if (len_trim(str) < 2) return
		litera = str(1:1)
		c = index("ABCDEFGHIJabcdefghij", litera)
		if (c > 10) c = c - 10
		if (c < 1 .or. c > 10) return
		read(str(2:len_trim(str)), *, iostat=ios) r
		if (ios /= 0 .or. r < 1 .or. r > 10) return
		ok = .true.
	end subroutine parsuj_pole

	subroutine sprawdz_kolizje(plansza, r1, r2, c1, c2, ok)
		integer, intent(in) :: plansza(10,10)
		integer, intent(in) :: r1, r2, c1, c2
		logical, intent(out) :: ok
		integer :: rr, cc

		ok = .true.
		do rr = max(1, r1-1), min(10, r2+1)
			do cc = max(1, c1-1), min(10, c2+1)
				if (plansza(rr, cc) /= 0) then
					ok = .false.
					return
				end if
			end do
		end do
	end subroutine sprawdz_kolizje

	subroutine rysuj_plansze()
		integer :: w, k
		character(len=1) :: znak_k, znak_g
		print *, ""
		print *, "  A B C D E F G H I J        A B C D E F G H I J"
		do w = 1, 10
			write(*, '(I2,1X)', advance='no') w
			do k = 1, 10
				if (widok_k(w,k) == 1) then
					znak_k = '.'
				else if (widok_k(w,k) == 2) then
					znak_k = 'x'
				else
					znak_k = ' '
				end if
				write(*, '(A1,1X)', advance='no') znak_k
			end do

			write(*, '(4X,I2,1X)', advance='no') w
			do k = 1, 10
				if (widok_g(w,k) == 1) then
					znak_g = '.'
				else if (widok_g(w,k) == 2) then
					znak_g = 'x'
				else if (plansza_g(w,k) > 0) then
					znak_g = 'O'
				else
					znak_g = ' '
				end if
				write(*, '(A1,1X)', advance='no') znak_g
			end do
			print *, ""
		end do
		print *, "        Komputer                   Gracz"
		print *, "--------------------------------------------------------"
	end subroutine rysuj_plansze

	subroutine ruch_gracza()
		character(len=10) :: wejscie
		integer :: r, c, id
		logical :: ok

		ok = .false.
		do while (.not. ok)
			print *, "Twój strzał (np. A1): "
			read *, wejscie
			call parsuj_pole(wejscie, r, c, ok)
			if (.not. ok) then
				print *, "Zly format."
			else if (widok_k(r, c) /= 0) then
				print *, "Juz tam strzelales!"
				ok = .false.
			end if
		end do

		id = plansza_k(r, c)
		if (id == 0) then
			widok_k(r, c) = 1
			print *, "PUDLO!"
		else
			widok_k(r, c) = 2
			trafienia_na_k(id) = trafienia_na_k(id) + 1
			traf_k = traf_k + 1
			if (trafienia_na_k(id) == rozmiary(id)) then
				print *, "TRAFIONY ZATOPIONY!"
			else
				print *, "TRAFIONY!"
			end if
		end if
	end subroutine ruch_gracza

	subroutine ruch_komputera()
		integer :: r, c, id
		real :: los
		logical :: ok

		ok = .false.
		do while (.not. ok)
			call random_number(los)
			r = int(los * 10.0) + 1
			call random_number(los)
			c = int(los * 10.0) + 1
			if (widok_g(r, c) == 0) ok = .true.
		end do

		print *, "Komputer strzela w: ", char(c+64), r
		id = plansza_g(r, c)
		if (id == 0) then
			widok_g(r, c) = 1
			print *, "KOMPUTER PUDLUJE."
		else
			widok_g(r, c) = 2
			trafienia_na_g(id) = trafienia_na_g(id) + 1
			traf_g = traf_g + 1
			if (trafienia_na_g(id) == rozmiary(id)) then
				print *, "TRAFIONY ZATOPIONY!"
			else
				print *, "TRAFIONY!"
			end if
		end if
		print *, "Nacisnij ENTER aby kontynuowac"
		read *,
	end subroutine ruch_komputera

end program statki