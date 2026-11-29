\ ftc-recv.fth - Receive Forth source to BLOCKS
\
\ Usage:  <start-block> <num-blocks> FTH-RECV
\ Receives Forth source over the console and then writes it
\ into BLOCKs. Each line becomes a 64-character block line
\ with 16 lines per block. Longer lines are truncated and
\ reported.
\ Ends on ^Z or after FR-IDLE-MS ms of timeout

ONLY FORTH DEFINITIONS

1 10 +THRU

ONLY FORTH DEFINITIONS


WORDLIST CONSTANT key-recv-prv-wid
key-recv-prv-wid >ORDER   key-recv-prv-wid SET-CURRENT
\ Protocol constants
60000 CONSTANT KR-START-MS   \ timeout for start
3000  CONSTANT KR-IDLE-MS    \ timeout to end

8  CONSTANT TAB-WIDTH
9  CONSTANT CHR.TAB       10 CONSTANT CHR.LF
13 CONSTANT CHR.CR        26 CONSTANT CHR.CTRLZ   \ ^Z ends
3 CONSTANT CHR.CTRLC






\ States
0 VALUE first-blk   0 VALUE last-blk   0 VALUE cur-blk
0 VALUE buf

0 VALUE #lines      0 VALUE #long      0 VALUE first-long
0 VALUE ptr         0 VALUE eol        0 VALUE row
FALSE  VALUE was-cr

\ Wait up to ms milliseconds for a character
: timed-key  ( ms -- c true | false )
   0 ?DO
      KEY? IF  KEY TRUE UNLOOP EXIT  THEN
      1 MS
   LOOP FALSE
;

\ Discard input until the line has been idle for 500ms
: drain  ( -- )  BEGIN 500 timed-key WHILE DROP REPEAT  ;

\ Summary printed at the end
: .range  ( -- )  first-blk .  ." to "  cur-blk .  ;

: report  ( -- )
   CR ." Received " #lines . ." lines"
   cur-blk first-blk < IF ."  - nothing written" CR EXIT THEN
   ."  into blocks " .range CR
   #long ?DUP IF
      . ." lines cut to 64 chars, first is line "
      first-long . CR
   THEN
;

: overflow  ( -- )   \ overflow the blocks fence
   drain FLUSH report
   ." Out of blocks: file truncated." CR ABORT
;

: cancel  ( -- )
   drain EMPTY-BUFFERS CR ." Cancelled. Blocks " .range
   ." may be partly written." CR ABORT
;







: new-blk  ( blk -- )
   DUP TO cur-blk  BUFFER DUP TO buf  1024 BLANK  UPDATE
   0 TO row  buf TO ptr  buf C/L + TO eol
;

: ?advance  ( -- )
   row L/B = IF
      cur-blk 1+ DUP last-blk > IF DROP overflow THEN
      new-blk  [CHAR] . EMIT
   THEN
;





: long-line  ( -- )
   #long 0= IF
      #lines 1+ TO first-long
   THEN  #long 1+ TO #long
;


: put  ( c -- )
   ?advance
   ptr eol < IF  ptr C!
   ELSE  DROP  ptr eol = IF  long-line  THEN  THEN
   ptr 1+ TO ptr
;



: tab  ( -- )
   BEGIN BL put  ptr eol -  TAB-WIDTH 1- AND 0= UNTIL
;

: next-line  ( -- )
   ?advance  row 1+ TO row
   eol TO ptr  eol C/L + TO eol  #lines 1+ TO #lines
;








: handle  ( c -- done? )
   was-cr  FALSE TO was-cr                ( c was-cr )
   OVER BL 127 WITHIN IF  DROP put  ELSE
      OVER CHR.LF = IF
          0= IF next-line THEN  DROP FALSE  EXIT
      THEN   DROP
      DUP CHR.CR = IF
          DROP next-line TRUE TO was-cr FALSE EXIT
      THEN
      DUP CHR.CTRLZ = IF  DROP TRUE EXIT  THEN
      DUP CHR.CTRLC = IF  DROP cancel  THEN
      DUP CHR.TAB = IF  DROP tab  FALSE EXIT  THEN
      DROP
   THEN  FALSE
;

: receive  ( -- )
   KR-START-MS timed-key 0= IF  EXIT  THEN
   BEGIN
     handle IF  EXIT  THEN
     KR-IDLE-MS timed-key
   0= UNTIL
;

: finish  ( -- )
   ptr eol C/L - <> IF
      #lines 1+ TO #lines
   THEN   \ last line had no newline
   FLUSH report
;


FORTH-WORDLIST SET-CURRENT

: FTH-RECV  ( blk #blks -- )
   DUP 1 < IF
      2DROP ." Need at least 1 block." CR drain EXIT
   THEN

   OVER + 1- TO last-blk  DUP TO first-blk  1- TO cur-blk
   L/B TO row  0 TO ptr  C/L TO eol  0 TO #lines  0 TO #long
   TRUE TO was-cr
   CR ." Send text for blocks " first-blk . ." to " last-blk .
   CR ." End with ^Z, or pause. ^C cancels." CR
   receive finish
;

