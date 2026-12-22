\ Unit tests for private words in ROM
\
CR .( CamelForth BootROM unit tests  )

3015 LOAD  \ load tester


DECIMAL FORTH DEFINITIONS

1 27 +THRU

CR .( CamelForth BootROM unit tests complete )
CR .( Errors: ) #ERRORS @ . CR



TESTING S>NUMBER?

T{ S" 1234" S>NUMBER?   -> 1234 0 TRUE }T
T{ S" kkkk" S>NUMBER?   -> FALSE }T

T{ S" 65535" S>NUMBER?  -> 65535 0 TRUE }T
T{ S" $FFFF" S>NUMBER?  -> 65535 0 TRUE }T

T{ S" -$10" S>NUMBER?  ->  -16 65535 TRUE }T
T{ S" $-10" S>NUMBER?  ->  -16 65535 TRUE }T
T{ S" -5"   S>NUMBER?  ->  -5  65535 TRUE }T
T{ S" %101" S>NUMBER?  ->  5   0 TRUE }T
T{ HEX S" #42" S>NUMBER? DECIMAL ->  42   0 TRUE }T

T{ S" 100000."   S>NUMBER?  -> 34464 1 TRUE }T
T{ S" -100000."  S>NUMBER?  -> 31072 65534  TRUE }T

T{ S" "     S>NUMBER?  ->  FALSE }T
T{ S" $"    S>NUMBER?  ->  FALSE }T
T{ S" 12x"  S>NUMBER?  ->  FALSE }T
T{ S" 1.5"  S>NUMBER?  ->  FALSE }T











TESTING -ROT 2NIP >< BOUNDS CELL- UMIN UMAX
T{ 1 2 3 -ROT    -> 3 1 2 }T
T{ 1 2 3 4 2NIP  -> 3 4 }T
T{ $1234 ><      -> $3412 }T
T{ 100 5 BOUNDS  -> 105 100 }T
T{ 100 CELL-     -> 98 }T
T{ 1 65535 UMIN  -> 1 }T
T{ 65535 1 UMIN  -> 1 }T
T{ 1 65535 UMAX  -> 65535 }T
T{ 65535 1 UMAX  -> 65535 }T






TESTING C+!
CREATE cbuf  250 C, 7 C,
T{ 10 cbuf C+!           -> }T
T{ cbuf C@  cbuf 1+ C@   -> 4 7 }T












TESTING ?EXECUTE ?@EXECUTE
: x2  ( n -- n*2 )  2* ;
VARIABLE xtvar   0 xtvar !
T{ 5 0 ?EXECUTE        -> 5 }T
T{ 5 ' x2 ?EXECUTE     -> 10 }T
T{ 5 xtvar ?@EXECUTE   -> 5 }T
T{ ' x2 xtvar !  5 xtvar ?@EXECUTE  -> 10 }T









TESTING ?OF
: qof  ( n -- n' )
   CASE
      DUP 10 <   ?OF 1 ENDOF
      20          OF 2 ENDOF
      DUP 30 >   ?OF 3 ENDOF
      4 SWAP
   ENDCASE ;

T{ 5 qof  20 qof  31 qof  25 qof  -> 1 2 3 4 }T






TESTING DFIELD:

T{ BEGIN-STRUCTURE ds%
    FIELD: ds.f
    DFIELD: ds.d
    CFIELD: ds.c
   END-STRUCTURE -> }T

\ Test the offsets
T{ ds%  0 ds.f  0 ds.d  0 ds.c  -> 7 0 2 6 }T






\ BSAVE BLOAD helpers -- these overwrite blocks 3605 and 3606
3605 CONSTANT bs_blk   1100 CONSTANT bs_len  \ spans two blocks
CREATE bs_src  bs_len ALLOT    CREATE bs_dst  bs_len ALLOT

: bs-fill  ( -- )
   bs_len 0 DO
      I 7 *  I 8 RSHIFT + bs_src I + C!
   LOOP
   bs_dst bs_len ERASE
;

: bs-diffs  ( c-addr -- n )   \ count of bytes unlike bs-src
   0  bs_len 0 DO
      OVER I + C@  bs_src I + C@ <>  IF 1+ THEN
   LOOP  NIP
;
\ Disk access can recycle the buffer this source is read from,
\ so each step must save the input and refetch it afterwards.
: bs-save  ( -- )  bs_blk WIPE  bs_blk 1+ WIPE
   FLUSH  bs_src bs_len bs_blk BSAVE  FLUSH
;

: bs-load  ( -- )
   bs_dst bs_len bs_blk BLOAD  EMPTY-BUFFERS
;

: bs-peek  ( -- c1 c2 )   \ first byte saved in each block
   bs_blk BLOCK C@   bs_blk 1+ BLOCK C@
;



TESTING BSAVE
bs-fill
T{ bs-save  -> }T
T{ bs-peek  -> 0 4 }T

TESTING BLOAD
T{ bs-load  -> }T
T{ bs_dst bs-diffs  -> 0 }T








TESTING DRIVE
2VARIABLE drv_cap         \ capacity the mock drive reports
2VARIABLE drv_lbn         \ last LBN passed to read/write
VARIABLE  drv_adr         \ last buffer address
VARIABLE  drv_rd#  VARIABLE drv_wr#     \ call counters
VARIABLE  drv_ior         \ ior to return

: drv-read   ( lbn-l lbn-h adrs -- ior )
   drv_adr !  drv_lbn 2!  1 drv_rd# +!  drv_ior @ ;

: drv-write  ( lbn-l lbn-h adrs -- ior )
   drv_adr !  drv_lbn 2!  1 drv_wr# +!  drv_ior @ ;

: drv-capacity ( -- ud )
   drv_cap 2@ ;

: drv-reset
   0 drv_rd# !  0 drv_wr# !  0 drv_ior !  0. drv_lbn 2! ;

ALSO SYSTEM

CREATE drv  DRIVE% ALLOT
CREATE dsl  SLICE% ALLOT

' drv-read      drv DRIVE>READ !
' drv-write     drv DRIVE>WRITE !
' drv-capacity  drv DRIVE>CAPACITY !





TESTING /SLICE

100. drv_cap 2!
T{ drv 0 dsl /SLICE      -> }T
T{ dsl SLICE>DRIVE @     -> drv }T
T{ dsl SLICE>OFFSET 2@   -> 0. }T
T{ dsl SLICE>LIMIT @     -> 100 }T

10000. drv_cap 2!
T{ drv 0 dsl /SLICE      -> }T
T{ dsl SLICE>DRIVE @     -> drv }T
T{ dsl SLICE>OFFSET 2@   -> 0. }T
T{ dsl SLICE>LIMIT @     -> BLKS/SLICE }T



TESTING RESLICE

20000. drv_cap 2!
T{ 0 dsl RESLICE  dsl SLICE>LIMIT @   -> 8192 }T
T{ 1 dsl RESLICE  dsl SLICE>OFFSET 2@ -> 8192. }T
T{ 2 dsl RESLICE  dsl SLICE>LIMIT @   -> 3616 }T  \ clamp test
T{ 3 dsl ' RESLICE CATCH NIP NIP      -> -257 }T  \ invalid OOB

16384. drv_cap 2!   \ boundary test
T{ 2 dsl ' RESLICE CATCH NIP NIP      -> -257 }T






TESTING RESLICE (large)
100000. drv_cap 2!
T{ 12 dsl RESLICE  dsl SLICE>OFFSET 2@ -> 98304. }T
T{    dsl SLICE>LIMIT @                -> 1696 }T
T{ 11 dsl RESLICE  dsl SLICE>LIMIT @   -> 8192 }T

TESTING RESLICE (zero)
0. drv_cap 2!
T{ 0 dsl ' RESLICE CATCH NIP NIP  -> -257 }T







TESTING SUBSLICE

20000. drv_cap 2!

: ss-lim  ( -- u )
   dsl SLICE>LIMIT @
;

\ use only for failing cases
: ss-try  ( blk len -- ior )
   dsl ['] SUBSLICE CATCH NIP NIP NIP
;



T{ 0 ss-lim 1+ ss-try -> -257 }T
T{ ss-lim 1 ss-try -> -257 }T
T{ 2 3 dsl SUBSLICE  ss-lim -> 3 }T
T{ 1 3 ss-try -> -257 }T
T{ 0 3 dsl SUBSLICE  ss-lim -> 3 }T   \ exact fit











TESTING SLICE and SELECT

20000.  drv_cap 2!

SLICE VALUE current-slice

T{ current-slice 0= -> FALSE }T

T{ dsl SELECT -> }T
T{ dsl SLICE = -> TRUE }T

T{ current-slice SELECT -> }T




TESTING BLOCK and FLUSH

20000.  drv_cap 2!    1 dsl RESLICE

SLICE TO current-slice
dsl SELECT  drv-reset

T{ 5 BLOCK  drv_adr @ =  drv_rd# @ -> TRUE 1 }T
T{ drv_lbn 2@                      -> 8197. }T   \ offset + blk
T{ 5 BLOCK DROP  drv_rd# @         -> 1 }T       \ cached, no reread
T{ 5 BUFFER DROP UPDATE FLUSH  drv_wr# @ drv_lbn 2@
      -> 1 8197. }T
T{ 7 BUFFER DROP  drv_rd# @        -> 1 }T       \ BUFFER never reads

current-slice SELECT

TESTING BLOCK and FLUSH IOR

dsl SELECT

EMPTY-BUFFERS      -33 drv_ior !
T{ 9  ' BLOCK CATCH NIP      -> -33 }T

0 drv_ior !  9 BUFFER DROP UPDATE  -34 drv_ior !
T{ ' FLUSH CATCH             -> -34 }T

0 drv_ior !  EMPTY-BUFFERS
current-slice SELECT




TESTING BLOCK with SUBSLICE

dsl SELECT

2 3 dsl SUBSLICE  drv-reset
T{ 0 BLOCK DROP  drv_lbn 2@             -> 8194. }T

current-slice SELECT  EMPTY-BUFFERS








TESTING LOAD-REFILL at slice limit
VARIABLE lr_xt   VARIABLE lr_seen   VARIABLE lr_flag
: lr-hook   lr_xt @ EXECUTE ;

\ every read "block" holds the source line "lr-hook"
: lr-read  ( lbn-l lbn-h adrs -- ior )
   NIP NIP  DUP B/BLK BLANK
   S" lr-hook" ROT SWAP MOVE  1 drv_rd# +!  0 ;

: lr-thru ( n1 n2 -- ior )
   ['] THRU CATCH DUP IF NIP NIP THEN ;

: lr-load ( n -- ior )
   ['] LOAD CATCH DUP IF NIP THEN ;


\ create subslice with 4 blocks
' lr-read drv DRIVE>READ !
20000. drv_cap 2!   1 dsl RESLICE   0 4 dsl SUBSLICE
dsl SELECT  EMPTY-BUFFERS

: lr-note   1 BLK @ LSHIFT  lr_seen @ OR  lr_seen ! ;
' lr-note lr_xt !

0 lr_seen !
T{ 1 3 lr-thru  lr_seen @ -> 0 14 }T  \ in range

0 lr_seen !
T{ 1 9 lr-thru  lr_seen @ -> 0 14 }T   \ hits limit



TESTING REFILL in the last block returns FALSE

: lr-last   BLK @ 3 = IF REFILL lr_flag ! THEN ;

' lr-last lr_xt !  1 lr_flag !

T{ 3 lr-load  lr_flag @ -> 0 FALSE }T









TESTING REFILL before the last block still advances

: lr-next
   BLK @ 2 = IF
      REFILL lr_flag !
      BLK @ lr_seen !
   THEN  ;

' lr-next lr_xt !   1 lr_flag !   0 lr_seen !

T{ 2 lr-load  lr_flag @ lr_seen @ -> 0 TRUE 3 }T

' drv-read drv DRIVE>READ !
EMPTY-BUFFERS  current-slice SELECT

PREVIOUS
TESTING SAVE   \ restore-entry should run on RESTORE
: restore-entry ( -- )
   WORDS
   CR ." Successfully RESTOREd the saved environment" CR
;

: save-overrun  ( -- ior )
   bs_blk 1 ['] SAVE CATCH  NIP NIP ;

T{ save-overrun -> -35 }T

' restore-entry   ENTRY !
T{ bs_blk 32 SAVE -> }T

CR .( Test the restoration by typing the following after )
CR .( a reset: ) bs_blk . .( RESTORE )

