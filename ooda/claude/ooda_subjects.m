function subjects = ooda_subjects()
% ooda_subjects  The 18 subjects used in the within-subject OODA analyses.
% HARD-CODED, CHANGE WHEN NEEDED. Keep in sync with run_ooda_within_286.m
% (or replace the list there with:  subjects = ooda_subjects();)
subjects = ["INET016"; "INET026"; "INET032"; "INET036"; "INET046"; "INET058"; ...
            "INET061"; "INET065"; "INET071"; "INET072"; "INET077"; "INET080"; ...
            "INET083"; "INET087"; "INET140"; "INET158"; "INET160"];
subjects = [subjects; "PM01"];
end
