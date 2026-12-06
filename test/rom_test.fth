\ Unit tests for private words in ROM
\
CR .( CamelForth BootROM unit tests  )

3015 LOAD  \ load tester


DECIMAL FORTH DEFINITIONS

1 11 +THRU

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
: qof  ( n -- n' )  CASE  DUP 10 < ?OF 1 ENDOF
   20 OF 2 ENDOF   DUP 30 > ?OF 3 ENDOF   4 SWAP ENDCASE ;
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
3605 CONSTANT bs-blk   1100 CONSTANT bs-len  \ spans two blocks
CREATE bs-src  bs-len ALLOT    CREATE bs-dst  bs-len ALLOT

: bs-fill  ( -- )
   bs-len 0 DO
      I 7 *  I 8 RSHIFT + bs-src I + C!
   LOOP
   bs-dst bs-len ERASE ;

: bs-diffs  ( c-addr -- n )   \ count of bytes unlike bs-src
   0  bs-len 0 DO
      OVER I + C@  bs-src I + C@ <>  IF 1+ THEN
   LOOP  NIP ;


\ Disk access can recycle the buffer this source is read from,
\ so each step must save the input and refetch it afterwards.
: bs-save  ( -- )  bs-blk WIPE  bs-blk 1+ WIPE
   FLUSH  bs-src bs-len bs-blk BSAVE  FLUSH
;

: bs-load  ( -- )
   bs-dst bs-len bs-blk BLOAD  EMPTY-BUFFERS
;

: bs-peek  ( -- c1 c2 )   \ first byte saved in each block
   bs-blk BLOCK C@   bs-blk 1+ BLOCK C@
;


TESTING BSAVE
bs-fill
T{ bs-save  -> }T
T{ bs-peek  -> 0 4 }T

TESTING BLOAD
T{ bs-load  -> }T
T{ bs-dst bs-diffs  -> 0 }T







TESTING SAVE

\ this should run on restore
: restore-entry ( -- )
   WORDS
   CR ." Successfully RESTOREd the saved environment" CR
;

' restore-entry   ENTRY !
T{ bs-blk SAVE -> }T

CR .( Test the restoration by typing the following after )
CR .( a reset: ) bs-blk . .( RESTORE )


