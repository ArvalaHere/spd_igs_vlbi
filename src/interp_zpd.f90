! linear interpolation of (TROTOT, TGNTOT, TGETOT) to an MJD.
! Within 30 min outside the series the nearest end value is used;
! a gap larger than 2 h between neighbouring epochs is refused.
! ierr: 0 ok, 1 empty, 2 epoch outside series, 3 data gap too large
