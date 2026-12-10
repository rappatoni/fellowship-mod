G7 packet, after the final benchmarks.  Mac Mini, 2026-12-09, the cut-over commit 98a3f7c.

after.zsh, after.py        the runs
two-scripts.jsonl, *.log   eval/tweety/af/_dung_ex3_apx.fspy and eval/tweety/aspic_random_02.fspy run
                           as scripts on the kernel route (the defaults): exit 0, about 1 s each,
                           "Finished script" at the end of each log.  peak_rss_mb is meaningless here:
                           memory is sampled once a second and each child ended before the second
                           sample.  What Fellowship cannot finish on the Mini is the route sweep over
                           them (G6 conditions note), not the scripts.
ten-failures*.log          the ten failing tests of G6 on the defaults and on the Fellowship route, one
                           line each; ten-failures-vv.log in full: each pinned term has the negation
                           wrapper (nc||μ'H1:~C.<H1||x*_F_>) where the produced term has nc||x*_F_
division.log               lib/division.fspy on both routes: the same parse error on line 15 (character
                           22, an application written without brackets) and the same session state;
                           Fellowship's route also prints its echo of each declaration (D-23)
