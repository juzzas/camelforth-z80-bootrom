\ XMODEX receiver (128 byte, checksum)
\
\ Usage:  <start-block> <num-blocks> XM-RECV
\ Then: start XMODEM sending from the remote

ONLY FORTH DEFINITIONS

1 11 +THRU

ONLY FORTH DEFINITIONS






WORDLIST CONSTANT xmodem-recv-prv-wid
xmodem-recv-prv-wid >ORDER   xmodem-recv-prv-wid SET-CURRENT

\ Protocol constants
1  CONSTANT SOH    4  CONSTANT EOT
6  CONSTANT ACK    21 CONSTANT NAK
24 CONSTANT CAN

\ recv-packet results
0 CONSTANT PKT_ERROR   1 CONSTANT PKT_OK
2 CONSTANT PKT_EOT     3 CONSTANT PKT_CANCEL

10 CONSTANT MAX_RETRY
60 CONSTANT MAX_STARTUP   \ NAKs sent while waiting


\ State
CREATE block_buf 128 ALLOT

VARIABLE current_block  \ block currently being filled
VARIABLE sub_index      \ 128byte slot (0-7) within curr. block
VARIABLE packet_counter
VARIABLE retry_count
VARIABLE started        \ true once first packet arrived
VARIABLE expected_blk   \ next XMODEM packet number (0-255)
VARIABLE pkt_blk        \ packet number of the last packet read

VARIABLE last_block     \ last block we may write




\ Wait up to ms milliseconds for a character
: timed-key  ( ms -- c true | false )
   KEY? IF DROP KEY TRUE EXIT THEN
   0 ?DO
      1 MS
      KEY? IF KEY TRUE UNLOOP EXIT THEN
   LOOP FALSE
;

\ Discard input until the line has been idle for 100ms
: drain  ( -- )
   BEGIN 500 timed-key WHILE DROP REPEAT
;



\ 8 bit sum of the 128 data bytes
: checksum  ( addr -- sum )
   0 128 0 DO OVER I + C@ + LOOP NIP 255 AND
;


\ Read 128 data bytes into addr
: read-data  ( addr -- ok? )
   128 0 DO
      500 timed-key 0= IF DROP FALSE UNLOOP EXIT THEN
      OVER I + C!
   LOOP DROP TRUE
;



\ Packet: SOH blk ~blk data[128] checksum
: recv-packet  ( addr -- status )
   500 timed-key 0= IF DROP PKT_ERROR EXIT THEN
   DUP EOT = IF 2DROP PKT_EOT EXIT THEN
   DUP CAN = IF 2DROP PKT_CANCEL EXIT THEN
   SOH <> IF DROP PKT_ERROR EXIT THEN
   500 timed-key 0= IF DROP PKT_ERROR EXIT THEN
   pkt_blk !
   500 timed-key 0= IF DROP PKT_ERROR EXIT THEN
   pkt_blk @ XOR 255 <> IF DROP PKT_ERROR EXIT THEN
   DUP read-data 0= IF DROP PKT_ERROR EXIT THEN
   500 timed-key 0= IF DROP PKT_ERROR EXIT THEN
   OVER checksum <> IF DROP PKT_ERROR EXIT THEN
   DROP PKT_OK
;

\ Copy one packet into current 128 byte slot of current_block
: save-packet  ( addr -- )
   current_block @ BLOCK
   sub_index @ 128 * +
   128 MOVE
   UPDATE
   sub_index @ 1+ DUP 8 =
   IF
      DROP 0 sub_index !
      1 current_block +!
   ELSE sub_index ! THEN
;




\ Transfer control
: cancel-transfer  ( -- )
   CAN EMIT CAN EMIT  ." Transfer cancelled." CR
;

: overflow  ( -- )
   cancel-transfer drain FLUSH
   ." Out of blocks: " packet_counter @ . ." packets saved." CR
   ABORT
;

: reset-receiver  ( start-block #blks -- )
   OVER + 1- last_block !  current_block !
   0 sub_index !    0 packet_counter !  0 retry_count !
   FALSE started !  1 expected_blk !
;
: handle-ok  ( -- )
   pkt_blk @ expected_blk @ = IF
      current_block @ last_block @ > IF overflow THEN
      block_buf save-packet
      ACK EMIT
      1 packet_counter +!
      expected_blk @ 1+ 255 AND expected_blk !
      0 retry_count !
      TRUE started !
   ELSE  \ ACK was lost and sender repeated last packet
      pkt_blk @ 1+ 255 AND expected_blk @ =
      IF ACK EMIT
      ELSE cancel-transfer ABORT THEN
   THEN
;

: handle-error  ( -- )
   retry_count @ 1+ DUP retry_count !
   started @ IF MAX_RETRY ELSE MAX_STARTUP THEN >
   IF cancel-transfer ABORT THEN
   drain NAK EMIT
;


: packets>blocks ( n -- blocks )
   8 +  \ round up
   3 RSHIFT
;




: (xm-recv)   ( start-block #blks -- )
   reset-receiver
   NAK EMIT
   BEGIN
      block_buf recv-packet
      DUP PKT_OK = IF DROP handle-ok FALSE
      ELSE DUP PKT_EOT = IF DROP ACK EMIT TRUE
      ELSE DUP PKT_CANCEL = IF
         DROP ." Sender cancelled." CR ABORT
      ELSE DROP handle-error FALSE
      THEN THEN THEN
   UNTIL
   FLUSH
;

FORTH-WORDLIST SET-CURRENT

: XM-RECV  ( start-block #blks -- )
   DUP 1 < IF
      2DROP ." Need at least 1 block." CR EXIT
   THEN

   CR ." Receiving to blocks " OVER . ." to " 2DUP + 1- . CR

   (xm-recv)

   ." Received " packet_counter @ packets>blocks .
      ." blocks." CR
;
