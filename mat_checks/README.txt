check_pm1_sleepy.m

I made this script because the concatenated timeseries that I computed and saved for sleepy pm01 did not match the data in the 14 cells of 1102 volumes worth of timeseries data. This script verifies that the 14 cells are accurate and not the concatenated timeseries, so I know how to remake the roi_timeseries_concat field.

rebuild_pm1_sleepy.m

This script corrects pm1's sleepy struct. super simple. just concatenated their cell array of 14 runs' worth of timeseries. that's the only difference.