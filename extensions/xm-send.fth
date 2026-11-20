\ xm-send.fth - Send side of XMODEM (128 byte, checksum)
\
\ Usage:  <start-block> <num-blocks> XM-SEND
\ Sends num-blocks as 128 byte packets from consecutive
\ blocks, starting at start-block (8 packets per block).


ONLY FORTH DEFINITIONS

1 11 +THRU

ONLY FORTH DEFINITIONS




WORDLIST CONSTANT xmodem-send-prv-wid
xmodem-send-prv-wid >ORDER   xmodem-send-prv-wid SET-CURRENT
\
\ Protocol constants
1  CONSTANT SOH
4  CONSTANT EOT
6  CONSTANT ACK
21 CONSTANT NAK
24 CONSTANT CAN

10 CONSTANT MAX_RETRY       \ retries per packet / per EOT





CREATE send_buf 128 ALLOT

VARIABLE send_block    \ block holding the next packet
VARIABLE sub_index     \ 128 byte slot (0-7) within send_block
VARIABLE packet_total  \ number of packets to send
VARIABLE packet_num    \ number of the packet being sent
VARIABLE retry_count
VARIABLE ack_timeout   \ ms to wait for the recv reply
VARIABLE startup_wait  \ secs to wait for the recv first NAK

10000 ack_timeout !
60 startup_wait !




\ Wait up to ms milliseconds for a character
: timed-key  ( ms -- c true | false )
   0 ?DO
      KEY? IF KEY TRUE UNLOOP EXIT THEN
      1 MS
   LOOP FALSE
;

\ Discard input until the line has been idle for 100ms
: drain  ( -- )
   BEGIN 100 timed-key WHILE DROP REPEAT
;




\ 8 bit sum of the 128 data bytes
: checksum  ( addr -- sum )
   0 128 0 DO OVER I + C@ + LOOP NIP 255 AND
;

\ Packet: SOH n ~n data[128] checksum
: emit-packet  ( addr n -- )
   255 AND
   SOH EMIT
   DUP EMIT
   255 XOR EMIT
   DUP 128 TYPE
   checksum EMIT
;


: fetch-packet  ( -- )
   send_block @ BLOCK
   sub_index @ 128 * +
   send_buf 128 MOVE
;

: advance-send  ( -- )
   sub_index @ 1+ DUP 8 =
   IF
      DROP 0 sub_index !
      1 send_block +!
   ELSE  sub_index !  THEN
;



\ Transfer control
: cancel-transfer  ( -- )
   CAN EMIT CAN EMIT
   200 MS drain
   ." Transfer cancelled." CR
;

: wait-start  ( -- ok? )
   startup_wait @ 0 ?DO
      1000 timed-key IF
         DUP NAK = IF  DROP TRUE UNLOOP EXIT  THEN
         CAN = IF  FALSE UNLOOP EXIT  THEN
      THEN
   LOOP FALSE
;

: get-reply  ( -- c )
   ack_timeout @ timed-key 0= IF  NAK  THEN
;

: retry-check  ( -- )
   1 retry_count +!
   retry_count @ MAX_RETRY > IF  cancel-transfer ABORT  THEN
   drain
;







: send-one  ( -- )
   0 retry_count !
   BEGIN
      send_buf packet_num @ emit-packet
      get-reply
      DUP ACK = IF
         DROP TRUE
      ELSE
         CAN = IF
            ." Receiver cancelled." CR ABORT
         ELSE
            retry-check FALSE
      THEN THEN
   UNTIL
;

: send-eot  ( -- ok? )
   MAX_RETRY 0 DO
      EOT EMIT
      get-reply ACK = IF  TRUE UNLOOP EXIT  THEN
   LOOP FALSE
;

: blocks>packets   ( n -- packstes )
   3 LSHIFT
;


FORTH-WORDLIST SET-CURRENT



: XM-SEND   ( start-block num-blocks -- )
   blocks>packets packet_total !
   send_block !
   0 sub_index !
   wait-start 0= ABORT" No NAK from receiver."
   drain                 \ ignore NAKs queued while we waited
   packet_total @ 0 ?DO
      I 1+ packet_num !
      fetch-packet
      send-one
      advance-send
   LOOP
   send-eot 0= IF cancel-transfer ABORT THEN
   ." File sent." CR
;

