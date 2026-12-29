! test_write_spd.f90
!
! Integration test for read_spd -> modify_spd -> write_spd -> read_spd.
! This is a SOFTWARE test only. Component 1 is selected explicitly as a
! temporary test target; it is NOT a scientifically approved component.
!
! Usage:
!   ./test_write_spd input.spd output_test.spd [station] [component]
!
! Defaults:
!   station   = AIRA
!   component = 1
!
PROGRAM test_write_spd

    USE, INTRINSIC :: iso_fortran_env, ONLY: real64, error_unit, output_unit
    USE spd_reader, ONLY: spd_data, read_spd
    USE spd_modifier, ONLY: apply_spd_correction
    USE spd_writer, ONLY: write_spd

    IMPLICIT NONE

    TYPE(spd_data) :: original, reread
    CHARACTER(LEN=1024) :: input_filename, output_filename
    CHARACTER(LEN=32) :: test_station
    CHARACTER(LEN=32) :: argument
    REAL(real64), ALLOCATABLE :: correction(:,:)
    REAL(real64), ALLOCATABLE :: baseline_delay(:,:,:,:)
    INTEGER :: component_index, station_index, status
    INTEGER :: i
    REAL(real64), PARAMETER :: test_correction = 1.0E-6_real64
    REAL(real64), PARAMETER :: tolerance = 1.0E-10_real64

    input_filename = 'spd_geosfpit_20250101_0000(1).spd'
    output_filename = 'spd_write_test_output.spd'
    test_station = 'AIRA'
    component_index = 1

    IF (COMMAND_ARGUMENT_COUNT() >= 1) THEN
        CALL GET_COMMAND_ARGUMENT(1, input_filename)
    END IF
    IF (COMMAND_ARGUMENT_COUNT() >= 2) THEN
        CALL GET_COMMAND_ARGUMENT(2, output_filename)
    END IF
    IF (COMMAND_ARGUMENT_COUNT() >= 3) THEN
        CALL GET_COMMAND_ARGUMENT(3, test_station)
    END IF
    IF (COMMAND_ARGUMENT_COUNT() >= 4) THEN
        CALL GET_COMMAND_ARGUMENT(4, argument)
        READ(argument, *, IOSTAT=status) component_index
        IF (status /= 0) CALL fail('Component argument must be an integer.')
    END IF

    IF (TRIM(input_filename) == TRIM(output_filename)) THEN
        CALL fail('Input and output filenames must be different.')
    END IF

    WRITE(output_unit,'(A)') 'Reading original SPD file: '//TRIM(input_filename)
    CALL read_spd(TRIM(input_filename), original)

    IF (.NOT. ALLOCATED(original%delay)) CALL fail('Original delay array is not allocated.')
    IF (component_index < 1 .OR. component_index > SIZE(original%delay,1)) &
        CALL fail('Requested component index is outside the SPD component range.')

    station_index = 0
    DO i = 1, SIZE(original%station)
        IF (TRIM(original%station(i)) == TRIM(test_station)) THEN
            station_index = i
            EXIT
        END IF
    END DO
    IF (station_index == 0) CALL fail('Test station was not found: '//TRIM(test_station))

    ALLOCATE(correction(original%nel, original%naz))
    ALLOCATE(baseline_delay, SOURCE=original%delay)
    correction = test_correction

    WRITE(output_unit,'(A,A)') 'Test station: ', TRIM(original%station(station_index))
    WRITE(output_unit,'(A,I0)') 'Temporary software-test component: ', component_index
    WRITE(output_unit,'(A,ES12.4,A)') 'Artificial correction: ', &
                                      test_correction, ' seconds'
    WRITE(output_unit,'(A)') 'Applying correction in memory...'

    CALL apply_spd_correction(original, station_index, component_index, &
                              correction, status)
    IF (status /= 0) CALL fail('apply_spd_correction returned nonzero status.')

    WRITE(output_unit,'(A)') 'Writing separate output file...'
    CALL write_spd(TRIM(input_filename), TRIM(output_filename), original, &
                   component_index, status)
    IF (status /= 0) THEN
        WRITE(argument,'(I0)') status
        CALL fail('write_spd returned status '//TRIM(argument))
    END IF

    WRITE(output_unit,'(A)') 'Reading output file again...'
    CALL read_spd(TRIM(output_filename), reread)

    CALL compare_dimensions_and_metadata(original, reread)
    CALL compare_delay_arrays(baseline_delay, reread, station_index, &
                              component_index, correction, tolerance)
    CALL compare_d_record_order(TRIM(input_filename), TRIM(output_filename))

    WRITE(output_unit,'(A)') 'PASS: output file was readable.'
    WRITE(output_unit,'(A)') 'PASS: only the selected station/component changed.'
    WRITE(output_unit,'(A)') 'PASS: all selected values contain the test correction.'
    WRITE(output_unit,'(A)') 'PASS: D-record count and index ordering are unchanged.'
    WRITE(output_unit,'(A,A)') 'Test output: ', TRIM(output_filename)
    WRITE(output_unit,'(A)') 'Reminder: this test does not identify the scientifically correct component.'

CONTAINS

    SUBROUTINE fail(message)
        CHARACTER(LEN=*), INTENT(IN) :: message
        WRITE(error_unit,'(A)') 'TEST FAILED: '//TRIM(message)
        ERROR STOP 1
    END SUBROUTINE fail


    SUBROUTINE compare_dimensions_and_metadata(before, after)
        TYPE(spd_data), INTENT(IN) :: before, after

        IF (before%nsta /= after%nsta .OR. before%nel /= after%nel .OR. &
            before%naz /= after%naz .OR. before%nfreq /= after%nfreq) &
            CALL fail('SPD dimensions changed after writing.')

        IF (before%year /= after%year .OR. before%month /= after%month .OR. &
            before%day /= after%day) CALL fail('SPD calendar date changed.')

        IF (before%component1 /= after%component1 .OR. &
            before%component2 /= after%component2) &
            CALL fail('SPD component labels changed.')

        IF (ANY(before%station /= after%station)) &
            CALL fail('Station list or station ordering changed.')

        IF (ANY(ABS(before%xyz-after%xyz) > 1.0E-9_real64)) &
            CALL fail('Station coordinates changed.')

        IF (ANY(ABS(before%elevation-after%elevation) > 1.0E-12_real64)) &
            CALL fail('Elevation grid changed.')

        IF (ANY(ABS(before%azimuth-after%azimuth) > 1.0E-12_real64)) &
            CALL fail('Azimuth grid changed.')
    END SUBROUTINE compare_dimensions_and_metadata


    SUBROUTINE compare_delay_arrays(before_delay, after, target_station, &
                                    target_component, delta, allowed_error)
        REAL(real64), INTENT(IN) :: before_delay(:,:,:,:)
        TYPE(spd_data), INTENT(IN) :: after
        INTEGER, INTENT(IN) :: target_station, target_component
        REAL(real64), INTENT(IN) :: delta(:,:), allowed_error

        INTEGER :: c, s
        REAL(real64) :: difference

        DO s = 1, SIZE(original%delay,2)
            DO c = 1, SIZE(original%delay,1)

                IF (s == target_station .AND. c == target_component) THEN
                    IF (ANY(ABS(after%delay(c,s,:,:) - &
                               before_delay(c,s,:,:) - delta) > allowed_error)) &
                        CALL fail('One or more selected delay values do not match the expected correction.')
                ELSE
                    difference = MAXVAL(ABS(after%delay(c,s,:,:) - &
                                             before_delay(c,s,:,:)))
                    IF (difference > allowed_error) &
                        CALL fail('An unselected station/component was modified.')
                END IF

            END DO
        END DO
    END SUBROUTINE compare_delay_arrays


    SUBROUTINE compare_d_record_order(file_a, file_b)
        CHARACTER(LEN=*), INTENT(IN) :: file_a, file_b

        INTEGER :: unit_a, unit_b, ios_a, ios_b, count_a
        CHARACTER(LEN=4096) :: line_a, line_b
        CHARACTER(LEN=32) :: tag_a, tag_b
        INTEGER :: sta_a, ele_a, azi_a, sta_b, ele_b, azi_b
        REAL(real64) :: v1, v2

        OPEN(NEWUNIT=unit_a, FILE=file_a, STATUS='OLD', ACTION='READ', IOSTAT=ios_a)
        IF (ios_a /= 0) CALL fail('Cannot reopen original file for record-order check.')
        OPEN(NEWUNIT=unit_b, FILE=file_b, STATUS='OLD', ACTION='READ', IOSTAT=ios_b)
        IF (ios_b /= 0) CALL fail('Cannot reopen output file for record-order check.')

        count_a = 0
        DO
            CALL next_d_record(unit_a, line_a, ios_a)
            CALL next_d_record(unit_b, line_b, ios_b)

            IF (ios_a < 0 .AND. ios_b < 0) EXIT
            IF (ios_a /= 0 .OR. ios_b /= 0) &
                CALL fail('Original and output have different D-record counts or read errors.')

            READ(line_a,*,IOSTAT=ios_a) tag_a, sta_a, ele_a, azi_a, v1, v2
            IF (ios_a /= 0) CALL fail('Could not parse an original D record.')
            READ(line_b,*,IOSTAT=ios_b) tag_b, sta_b, ele_b, azi_b, v1, v2
            IF (ios_b /= 0) CALL fail('Could not parse an output D record.')

            IF (tag_a /= tag_b .OR. sta_a /= sta_b .OR. &
                ele_a /= ele_b .OR. azi_a /= azi_b) &
                CALL fail('D-record ordering or index fields changed.')

            count_a = count_a + 1
        END DO

        CLOSE(unit_a)
        CLOSE(unit_b)

        IF (count_a == 0) CALL fail('No D records were checked.')
        WRITE(output_unit,'(A,I0)') 'D records checked in original order: ', count_a
    END SUBROUTINE compare_d_record_order


    SUBROUTINE next_d_record(unit, line, ios)
        INTEGER, INTENT(IN) :: unit
        CHARACTER(LEN=*), INTENT(OUT) :: line
        INTEGER, INTENT(OUT) :: ios

        DO
            READ(unit,'(A)',IOSTAT=ios) line
            IF (ios /= 0) RETURN
            IF (LEN_TRIM(line) > 0) THEN
                IF (line(1:1) == 'D') RETURN
            END IF
        END DO
    END SUBROUTINE next_d_record

END PROGRAM test_write_spd
