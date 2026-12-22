! =====================================================================
! PROYEK UAS OS2103 PEMROGRAMAN DAN OSEANOGRAFI KOMPUTASI
! KALKULATOR INDEKS EKOLOGI PLANKTON
! (Keanekaragaman, Keseragaman, Dominansi)
!
! Rumus mengikuti Modul 4 (Fitoplankton) dan Modul 5 (Zooplankton)
! Praktikum Oseanografi Biologi:
!   Kelimpahan      : N  = (Ns x Va) / (Vs x Vc) x 1000
!   Keanekaragaman  : H' = - SUM( pi ln pi ),  pi = ni / N
!   Keseragaman     : e  = H' / ln S
!   Dominansi       : C  = SUM( (ni / N)^2 )
!
! Data dimasukkan manual melalui keyboard, hasil ditampilkan di layar
! dan disimpan ke file hasil_indeks.txt
! =====================================================================

PROGRAM INDEKS_PLANKTON
    IMPLICIT NONE

    ! Deklarasi variabel
    INTEGER, PARAMETER :: maksJenis = 100
    CHARACTER*30, DIMENSION(maksJenis) :: nama
    REAL, DIMENSION(maksJenis) :: ni, K, p
    INTEGER :: S, i
    REAL :: Va, Vs, Vc, Ntotal, Ktotal, H, e, C
    REAL :: kelimpahan                       ! deklarasi FUNCTION eksternal
    CHARACTER*50 :: stasiun

    WRITE(*,*) REPEAT("=", 15), " KALKULATOR INDEKS EKOLOGI PLANKTON ", REPEAT("=", 15)

    ! (1) Input data secara manual
    CALL inputData(maksJenis, stasiun, S, nama, ni, Va, Vs, Vc)

    ! (2) Hitung kelimpahan tiap jenis menggunakan FUNCTION kelimpahan()
    Ntotal = 0.0
    Ktotal = 0.0
    DO i = 1, S
        K(i) = kelimpahan(ni(i), Va, Vs, Vc)
        Ntotal = Ntotal + ni(i)
        Ktotal = Ktotal + K(i)
    ENDDO

    ! (3) Hitung indeks H', e, dan C menggunakan SUBROUTINE hitungIndeks()
    CALL hitungIndeks(S, ni, Ntotal, p, H, e, C)

    ! (4) Tampilkan tabel hasil
    WRITE(*,*) " "
    WRITE(*,'(A,A)') " Stasiun : ", TRIM(stasiun)
    WRITE(*,'(A)') "  No  Jenis                         ni    Kelimpahan       pi"
    WRITE(*,'(A)') REPEAT("-", 66)
    DO i = 1, S
        WRITE(*,'(I4,2X,A28,I6,F14.3,F9.4)') i, nama(i), NINT(ni(i)), K(i), p(i)
    ENDDO
    WRITE(*,'(A)') REPEAT("-", 66)
    WRITE(*,'(6X,A,I6,F14.3)') "JUMLAH                      ", NINT(Ntotal), Ktotal

    ! (5) Tampilkan indeks dan kategorinya
    CALL tampilIndeks(S, H, e, C)

    ! (6) Simpan hasil ke file
    CALL simpanHasil('hasil_indeks.txt', stasiun, S, nama, ni, K, p, Ntotal, Ktotal, H, e, C)
    WRITE(*,*) " "
    WRITE(*,*) "Hasil disimpan di file hasil_indeks.txt"
    WRITE(*,*) "Tekan Enter untuk keluar..."
    READ(*,*)

END PROGRAM INDEKS_PLANKTON


! ----------------------- SUBROUTINE DAN FUNCTION -----------------------

! SUBROUTINE: input data cacahan dan volume secara manual dari keyboard
SUBROUTINE inputData(maksJenis, stasiun, S, nama, ni, Va, Vs, Vc)
    IMPLICIT NONE
    INTEGER :: maksJenis, S, i
    CHARACTER*(*) :: stasiun
    CHARACTER*30 :: nama(maksJenis)
    REAL :: ni(maksJenis), Va, Vs, Vc

    WRITE(*,'(A)', ADVANCE='NO') " Nama stasiun                     : "
    READ(*,'(A)') stasiun

    S = 0
    DO WHILE (S .LT. 1 .OR. S .GT. maksJenis)
        WRITE(*,'(A)', ADVANCE='NO') " Jumlah jenis yang ditemukan (S)  : "
        READ(*,*) S
    ENDDO

    DO i = 1, S
        WRITE(*,'(A,I3,A)', ADVANCE='NO') " Nama jenis ke-", i, "                : "
        READ(*,'(A)') nama(i)
        WRITE(*,'(A,I3,A)', ADVANCE='NO') " Jumlah individu jenis ke-", i, "     : "
        READ(*,*) ni(i)
    ENDDO

    WRITE(*,'(A)', ADVANCE='NO') " Va, volume konsentrat (mL)       : "
    READ(*,*) Va
    WRITE(*,'(A)', ADVANCE='NO') " Vs, volume Sedgwick-Rafter (mL) : "
    READ(*,*) Vs
    WRITE(*,'(A)', ADVANCE='NO') " Vc, volume air tersaring (mL)   : "
    READ(*,*) Vc
    RETURN
END SUBROUTINE inputData


! FUNCTION: kelimpahan plankton (APHA) = (Ns x Va) / (Vs x Vc) x 1000
FUNCTION kelimpahan(Ns, Va, Vs, Vc)
    IMPLICIT NONE
    REAL :: kelimpahan, Ns, Va, Vs, Vc
    kelimpahan = (Ns * Va) / (Vs * Vc) * 1000.0
END FUNCTION kelimpahan


! SUBROUTINE: menghitung pi, H', e, dan C
SUBROUTINE hitungIndeks(S, ni, Ntotal, p, H, e, C)
    IMPLICIT NONE
    INTEGER :: S, i
    REAL :: ni(S), p(S), Ntotal, H, e, C

    H = 0.0
    C = 0.0
    DO i = 1, S
        p(i) = ni(i) / Ntotal
        IF (p(i) .GT. 0.0) H = H - p(i) * LOG(p(i))
        C = C + p(i)**2
    ENDDO

    IF (S .GT. 1) THEN
        e = H / LOG(REAL(S))
    ELSE
        e = 0.0                                ! e tidak dapat dihitung jika S = 1
    ENDIF
    RETURN
END SUBROUTINE hitungIndeks


! SUBROUTINE: menampilkan nilai indeks beserta kategorinya
SUBROUTINE tampilIndeks(S, H, e, C)
    IMPLICIT NONE
    INTEGER :: S
    REAL :: H, e, C

    WRITE(*,*) " "
    WRITE(*,'(A,I4)')   " Jumlah jenis (S)                   = ", S

    ! Keanekaragaman H'
    WRITE(*,'(A,F8.4)', ADVANCE='NO') " Keanekaragaman Shannon-Wiener (H') = ", H
    IF (H .LT. 1.0) THEN
        WRITE(*,*) "  (rendah)"
    ELSEIF (H .LE. 3.0) THEN
        WRITE(*,*) "  (sedang)"
    ELSE
        WRITE(*,*) "  (tinggi)"
    ENDIF

    ! Keseragaman e
    IF (S .GT. 1) THEN
        WRITE(*,'(A,F8.4)', ADVANCE='NO') " Keseragaman (e)                    = ", e
        IF (e .LT. 0.5) THEN
            WRITE(*,*) "  (rendah)"
        ELSEIF (e .LE. 0.75) THEN
            WRITE(*,*) "  (sedang)"
        ELSE
            WRITE(*,*) "  (tinggi)"
        ENDIF
    ELSE
        WRITE(*,*) "Keseragaman (e)                    = tidak dapat dihitung (S = 1)"
    ENDIF

    ! Dominansi C
    WRITE(*,'(A,F8.4)', ADVANCE='NO') " Dominansi Simpson (C)              = ", C
    IF (C .LE. 0.5) THEN
        WRITE(*,*) "  (rendah, tidak ada jenis yang mendominasi)"
    ELSE
        WRITE(*,*) "  (tinggi, ada jenis yang mendominasi)"
    ENDIF
    RETURN
END SUBROUTINE tampilIndeks


! SUBROUTINE: menyimpan hasil ke file teks
SUBROUTINE simpanHasil(namaFile, stasiun, S, nama, ni, K, p, Ntotal, Ktotal, H, e, C)
    IMPLICIT NONE
    CHARACTER*(*) :: namaFile, stasiun
    INTEGER :: S, i
    CHARACTER*30 :: nama(S)
    REAL :: ni(S), K(S), p(S), Ntotal, Ktotal, H, e, C

    OPEN(UNIT=20, FILE=namaFile, STATUS='REPLACE')
    WRITE(20,'(A,A)') "Stasiun : ", TRIM(stasiun)
    WRITE(20,'(A)') "  No  Jenis                         ni    Kelimpahan       pi"
    DO i = 1, S
        WRITE(20,'(I4,2X,A28,I6,F14.3,F9.4)') i, nama(i), NINT(ni(i)), K(i), p(i)
    ENDDO
    WRITE(20,'(6X,A,I6,F14.3)') "JUMLAH                      ", NINT(Ntotal), Ktotal
    WRITE(20,'(A,F8.4)') "H' = ", H
    IF (S .GT. 1) THEN
        WRITE(20,'(A,F8.4)') "e  = ", e
    ELSE
        WRITE(20,'(A)') "e  = tidak dapat dihitung (S = 1)"
    ENDIF
    WRITE(20,'(A,F8.4)') "C  = ", C
    CLOSE(20)
    RETURN
END SUBROUTINE simpanHasil