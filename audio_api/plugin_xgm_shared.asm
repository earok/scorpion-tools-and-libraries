Z80_RAM         equ $A00000
Z80_HALT_PORT   equ $A11100
Z80_RESET_PORT  equ $A11200

;Driver communication area, same location in XGM and XGM2
Z80_DRV_COMMAND equ Z80_RAM+$100
Z80_DRV_STATUS  equ Z80_RAM+$102
Z80_DRV_PARAMS  equ Z80_RAM+$104

Z80_DRV_STATUS_READY_SFT equ 7

;Shared SGDK Z80 load driver code
;Leaves the Z80 bus held so the plugin can set up Z80 RAM before SGDK_Start_Driver
SGDK_Load_Driver Macro
    ;A0 = Driver address
    ;D0 = Driver size

    ;Wait
    move.w  #$100,(Z80_HALT_PORT)
    move.w  #$100,(Z80_RESET_PORT)

;Improved code from XGM2 conversion
.lwb\@:
    btst #0,Z80_HALT_PORT
    bne.s .lwb\@

;Copy to
    move.l #Z80_RAM,A1
.lc\@:
    move.b (A0)+,(A1)+
    dbra D0,.lc\@

    EndM

;Shared SGDK Z80 driver start, follows SGDK_Load_Driver
;Resets the Z80, releases the bus and waits until the driver reports it's ready
SGDK_Start_Driver Macro
    move.w #$000,Z80_RESET_PORT
    move.w #100,D0
.srw\@:
    dbra D0,.srw\@
    move.w #$000,Z80_HALT_PORT
    move.w #$100,Z80_RESET_PORT

    ; while(!Z80_isDriverReady())
.swr\@:
    Z80_Get_Bus
    move.b Z80_DRV_STATUS,D2
    Z80_Release_Bus
    btst #Z80_DRV_STATUS_READY_SFT,D2
    bne.s .sr\@
    ;     waitMs(1);
    move.w #1000,D0
.srdw\@:
    dbra D0,.srdw\@
    bra.s .swr\@
.sr\@:

    EndM

;Take the Z80 bus with interrupts masked, so a nested vblank can't hand the bus
;back mid-write. D6 = saved SR, must be left alone until Z80_Release_Bus
;Labels use \@ so the macro can be expanded any number of times
Z80_Get_Bus Macro
    move.w SR,D6
    or.w #$0700,SR
    move.w #$100,Z80_HALT_PORT
.gbw\@:
    btst #0,Z80_HALT_PORT
    bne.s .gbw\@
    EndM

;Give the Z80 bus back and restore the interrupt level saved by Z80_Get_Bus
Z80_Release_Bus Macro
    move.w #$000,Z80_HALT_PORT
    move.w D6,SR
    EndM
