; Mega Drive XGM2 sound driver (part of SGDK by Stef). The 68K side is converted
; from SGDK's xgm2.c, with the original C line commented above each conversion.

    include "audio_api_header.asm"
    include "plugin_xgm_shared.asm"

Z80_DRV_VARS    equ Z80_RAM+$110

XGM2_PLAY_ARG_FM_ADDR   equ Z80_DRV_PARAMS+$00
XGM2_PLAY_ARG_PSG_ADDR  equ Z80_DRV_PARAMS+$02
XGM2_PLAY_ARG_LOOP      equ Z80_DRV_PARAMS+$04
XGM2_PCM_ARG_BASE       equ Z80_DRV_PARAMS+$05
XGM2_FM_ARG_VOLUME      equ Z80_DRV_PARAMS+$08
XGM2_TEMPO_ARG_INC_FRAC equ Z80_DRV_PARAMS+$0A
XGM2_TEMPO_ARG_INC      equ Z80_DRV_PARAMS+$0B

XGM2_ACCESS_CMD_MSK         equ 1
XGM2_ACCESS_PCM_ARG_MSK     equ 2
XGM2_ACCESS_READ_TEMPO_MSK  equ 8

XGM2_ACCESS             equ Z80_DRV_VARS+$50
XGM2_IN_DMA             equ Z80_DRV_VARS+$51
XGM2_FM_START           equ Z80_DRV_VARS+$5C
XGM2_PCM_PRIO_EXT_INT   equ Z80_DRV_VARS+$D0+5
XGM2_PCM_PARAM_LEN      equ 8

XGM2_SID_TABLE          equ Z80_RAM+$1C00
XGM2_PCM_ADDR_ARG_BASE  equ XGM2_SID_TABLE+$1F4

XGM2_COM_PLAY_PCM_BASE  equ 1
XGM2_COM_RESUME_PLAY    equ 8
XGM2_COM_START_PLAY     equ 16
XGM2_COM_PAUSE_PLAY     equ 32
XGM2_COM_SET_VOLUME_FM  equ 64

XGM2_STATUS_PLAYING_SFT equ 4

XGM2_PAL_FLAG_SFT         equ 0
XGM2_MULTI_TRACK_FLAG_SFT equ 1

; Work area offsets (relative to megadrive_workarea_pointer)
xgm2_SongPtr    equ 0   ; long: current XGM2 song data pointer
xgm2_PALFlag    equ 4   ; byte: non-zero = PAL
xgm2_State      equ 5   ; byte: 0=stopped, 1=paused, 2=playing

_ScorpionAPI_ConstWorkAreaMemory equ 6
_ScorpionAPI_ConstMaxVolume equ 100
_ScorpionAPI_SFXChannels equ 3

; Install the XGM2 driver
; D0 = PAL flag (non-zero = PAL)
_ScorpionAPI_Install
    movem.l A0-A2,-(SP)
    move.l megadrive_workarea_pointer,A2
    tst.l D0
    sne.b xgm2_PALFlag(A2)
    clr.b xgm2_State(A2)
    clr.l xgm2_SongPtr(A2)

    bsr XGM2_loadDriver

    movem.l (SP)+,A0-A2
    moveq #1,D0
    rts

_ScorpionAPI_Uninstall
    rts

; Play or resume depending on prior state
_ScorpionAPI_Play
    movem.l A0-A2,-(SP)
    move.l megadrive_workarea_pointer,A2
    tst.l xgm2_SongPtr(A2)
    beq @xgm2_play_done ;Sanity check, prevent play if there's no song pointer

    cmp.b #1,xgm2_State(A2)
    beq.s @xgm2_play_resume

    ; void XGM2_play(const u8* song)
    move.b #2,xgm2_State(A2)
    move.l xgm2_SongPtr(A2),A1
    ; XGM2_load(song);
    bsr XGM2_load
    ; XGM2_playTrack(0);
    move.l megadrive_workarea_pointer,A2
    move.l xgm2_SongPtr(A2),A1
    bsr XGM2_playTrack
    bra.s @xgm2_play_done

@xgm2_play_resume:
    move.b #2,xgm2_State(A2)
    bsr XGM2_resume

@xgm2_play_done:
    movem.l (SP)+,A0-A2
    rts

_ScorpionAPI_Pause
    movem.l A0,-(SP)
    move.l megadrive_workarea_pointer,A0
    move.b #1,xgm2_State(A0)
    movem.l (SP)+,A0
    bra XGM2_pause

_ScorpionAPI_Stop
    movem.l A0,-(SP)
    move.l megadrive_workarea_pointer,A0
    clr.b xgm2_State(A0)
    clr.l xgm2_SongPtr(A0)
    movem.l (SP)+,A0
    bra XGM2_stop

; Store song for Play to use
; A0 = Song data (XGM2 format)
_ScorpionAPI_InitSong
    movem.l A1,-(SP)
    move.l megadrive_workarea_pointer,A1
    move.l A0,xgm2_SongPtr(A1)
    clr.b xgm2_State(A1)      ; new song must never be treated as resume of the old one
    movem.l (SP)+,A1
    rts

; Trigger a PCM sound effect
; A0 = SFX structure (see audio_api_header.asm)
; Note: sound_length is pre-divided by 256, same as XGM1
_ScorpionAPI_SFX
    movem.l A0-A2,-(SP)
    move.l sound_pointer(A0),A1
    moveq #0,D1
    move.w sound_length(A0),D1
    lsl.l #8,D1                    ; back to bytes, as XGM2_playPCMEx expects

    moveq #0,D2
    move.b sound_priority(A0),D2
    cmp.b #15,D2
    ble.s @xgm2_sfx_pri
    moveq #15,D2                   ; clamp to XGM2 max priority
@xgm2_sfx_pri:

    move.b sound_channel(A0),D3
    ext.w D3
    cmp.w #2,D3
    ble.s @xgm2_sfx_ch
    moveq #-1,D3                   ; XGM2 only has channels 0-2, anything higher is auto
@xgm2_sfx_ch:

    bsr XGM2_playPCMEx
    movem.l (SP)+,A0-A2
    rts

; Stop a PCM channel
; D0 = channel (0-2)
_ScorpionAPI_SFX_Stop
    cmp.w #2,D0
    bhi.s @xgm2_sfx_stop_done      ; auto (-1) or out of range, nothing to stop
    movem.l A0-A2,-(SP)
    ; XGM2_playPCMEx(NULL, 0, channel, 15, FALSE, FALSE);
    sub.l A1,A1
    moveq #0,D1
    moveq #15,D2
    move.w D0,D3
    bsr XGM2_playPCMEx
    movem.l (SP)+,A0-A2
@xgm2_sfx_stop_done:
    rts

; Set the music FM volume
; D0 = volume (0-100)
_ScorpionAPI_MasterVolume
    movem.l A0,-(SP)
    move.w D0,D2
    bsr XGM2_setFMVolume
    movem.l (SP)+,A0
    rts

_ScorpionAPI_MusicChannels
    rts

_ScorpionAPI_MusicMask
    rts

; XGM2 keeps its own time on the Z80, so unlike XGM1 there's no tick to send.
; Only the DMA protection watchdog remains: protection must never survive a
; frame boundary, or a lost Disable would leave the Z80 waiting forever and
; the music permanently silent.
_ScorpionAPI_VBlank
    Z80_Get_Bus
    move.b #0,XGM2_IN_DMA
    Z80_Release_Bus
    moveq #0,D0
    rts

_ScorpionAPI_EnableDMAProtection
    Z80_Get_Bus
    move.b #1,XGM2_IN_DMA
    Z80_Release_Bus
    rts

_ScorpionAPI_DisableDMAProtection
    Z80_Get_Bus
    move.b #0,XGM2_IN_DMA
    Z80_Release_Bus
    rts


; ============================================================
; Internal XGM2 driver routines
; Registers: D0/D1 are used by getAccess, D6 holds the saved SR
; ============================================================

; NO_INLINE void XGM2_loadDriver(bool waitReady)
XGM2_loadDriver
    ; Z80_loadDriverInternal(drv_xgm2, sizeof(drv_xgm2));
    lea xgm2_z80_driver(pc),A0 ;Location of driver into A0
    move.w #xgm2_z80_driver_end-xgm2_z80_driver-1,D0 ;Size of driver into D0
    SGDK_Load_Driver
    SGDK_Start_Driver

    ; setLoopNumber(0xFF);
    moveq #XGM2_ACCESS_CMD_MSK,D0
    bsr XGM2_getAccess
    move.b #$FF,XGM2_PLAY_ARG_LOOP
    Z80_Release_Bus

    ; setMusicTempo(60);
    moveq #60,D2
    bra XGM2_setMusicTempo


; NO_INLINE void XGM2_load(const u8 *song)
; A1 = song
XGM2_load
    ; if (song[1] & XGM2_PAL_FLAG) setMusicTempo(50);
    ; else setMusicTempo(60);
    moveq #60,D2
    btst #XGM2_PAL_FLAG_SFT,1(A1)
    beq.s @xgm2_load_ntsc
    moveq #50,D2
@xgm2_load_ntsc:
    bsr XGM2_setMusicTempo

    ; u32 sampleOff = (u32) song;
    move.l A1,D4

    ; if (song[1] & XGM2_MULTI_TRACK_FLAG)
    btst #XGM2_MULTI_TRACK_FLAG_SFT,1(A1)
    beq.s @xgm2_load_single
    ; sampleOff += 0x400;
    add.l #$400,D4
    ; maxSample = (500 / 2) - 1;
    move.w #(500/2)-1-1,D5
    bra.s @xgm2_load_table
@xgm2_load_single:
    ; sampleOff += 0x100;
    add.l #$100,D4
    ; maxSample = 124;
    move.w #124-1,D5

@xgm2_load_table:
    ; Written straight to Z80 RAM rather than through ids[] and Z80_upload
    Z80_Get_Bus
    lea 8(A1),A0
    move.l #XGM2_SID_TABLE,A2

    ; for(i = 0; i < maxSample; i++)
@xgm2_load_sample:
    ; addr = song[8 + (i * 2) + 0] << 0;
    moveq #0,D2
    move.b (A0)+,D2
    ; addr |= song[8 + (i * 2) + 1] << 8;
    move.b (A0)+,D3
    lsl.w #8,D3
    or.w D3,D2

    ; if (addr == 0xFFFF) break;
    cmp.w #$FFFF,D2
    beq.s @xgm2_load_table_done

    ; addr = (addr << 8) + sampleOff;
    lsl.l #8,D2
    add.l D4,D2

    ; ids[(i * 2) + 0] = addr >> 8;
    lsr.l #8,D2
    move.b D2,(A2)+
    ; ids[(i * 2) + 1] = addr >> 16;
    lsr.l #8,D2
    move.b D2,(A2)+

    dbra D5,@xgm2_load_sample

@xgm2_load_table_done:
    Z80_Release_Bus
    rts


; NO_INLINE void XGM2_playTrack(const u16 track)
; A1 = song, always track 0
XGM2_playTrack
    ; offset = (u32) &currentXGM[0x100];
    move.l A1,D2
    add.l #$100,D2
    ; sampleLen = currentXGM[2] << 8;
    ; sampleLen +=  currentXGM[3] << 16;
    moveq #0,D3
    move.b 3(A1),D3
    lsl.w #8,D3
    move.b 2(A1),D3
    lsl.l #8,D3
    ; fmLen = currentXGM[4] << 8;
    ; fmLen +=  currentXGM[5] << 16;
    moveq #0,D4
    move.b 5(A1),D4
    lsl.w #8,D4
    move.b 4(A1),D4
    lsl.l #8,D4

    ; fmAddr = 0;
    ; psgAddr = 0;
    moveq #0,D5
    moveq #0,D1

    ; if (currentXGM[1] & XGM2_MULTI_TRACK_FLAG)
    btst #XGM2_MULTI_TRACK_FLAG_SFT,1(A1)
    beq.s @xgm2_track_addr
    ; offset += 0x300;
    add.l #$300,D2
    ; fmAddr = currentXGM[0x200 + (track * 2) + 0] << 8;
    ; fmAddr += currentXGM[0x200 + (track * 2) + 1] << 16;
    move.b $201(A1),D5
    lsl.w #8,D5
    move.b $200(A1),D5
    lsl.l #8,D5
    ; psgAddr = currentXGM[0x300 + (track * 2) + 0] << 8;
    ; psgAddr += currentXGM[0x300 + (track * 2) + 1] << 16;
    move.b $301(A1),D1
    lsl.w #8,D1
    move.b $300(A1),D1
    lsl.l #8,D1

@xgm2_track_addr:
    ; fmAddr += offset + sampleLen;
    add.l D2,D3
    add.l D3,D5
    ; psgAddr += offset + sampleLen + fmLen;
    add.l D3,D4
    add.l D1,D4

    ; const bool busTaken = getAccess(XGM2_ACCESS_CMD_MSK);
    moveq #XGM2_ACCESS_CMD_MSK,D0
    bsr XGM2_getAccess

    ; *pb++ = fmAddr >> 8;
    lsr.l #8,D5
    move.b D5,XGM2_PLAY_ARG_FM_ADDR
    ; *pb++ = fmAddr >> 16;
    lsr.l #8,D5
    move.b D5,XGM2_PLAY_ARG_FM_ADDR+1
    ; *pb++ = psgAddr >> 8;
    lsr.l #8,D4
    move.b D4,XGM2_PLAY_ARG_PSG_ADDR
    ; *pb++ = psgAddr >> 16;
    lsr.l #8,D4
    move.b D4,XGM2_PLAY_ARG_PSG_ADDR+1

    ; *pb = (*pb & ~(XGM2_COM_RESUME_PLAY | XGM2_COM_PAUSE_PLAY)) | XGM2_COM_START_PLAY;
    move.b Z80_DRV_COMMAND,D1
    and.b #~(XGM2_COM_RESUME_PLAY|XGM2_COM_PAUSE_PLAY),D1
    or.b #XGM2_COM_START_PLAY,D1
    move.b D1,Z80_DRV_COMMAND

    ; releaseAccess(busTaken);
    Z80_Release_Bus
    rts


; NO_INLINE void XGM2_stop(void)
XGM2_stop
    ; const bool busTaken = getAccess(XGM2_ACCESS_CMD_MSK);
    moveq #XGM2_ACCESS_CMD_MSK,D0
    bsr XGM2_getAccess

    ; set FM stream address to NULL
    move.b #0,XGM2_PLAY_ARG_FM_ADDR
    move.b #0,XGM2_PLAY_ARG_FM_ADDR+1
    ; set PSG stream address to NULL
    move.b #0,XGM2_PLAY_ARG_PSG_ADDR
    move.b #0,XGM2_PLAY_ARG_PSG_ADDR+1

    ; *pb = (*pb & ~(XGM2_COM_RESUME_PLAY | XGM2_COM_PAUSE_PLAY)) | XGM2_COM_START_PLAY;
    move.b Z80_DRV_COMMAND,D1
    and.b #~(XGM2_COM_RESUME_PLAY|XGM2_COM_PAUSE_PLAY),D1
    or.b #XGM2_COM_START_PLAY,D1
    move.b D1,Z80_DRV_COMMAND

    ; releaseAccess(busTaken);
    Z80_Release_Bus
    rts


; NO_INLINE void XGM2_pause(void)
XGM2_pause
    ; const bool busTaken = getAccess(XGM2_ACCESS_CMD_MSK);
    moveq #XGM2_ACCESS_CMD_MSK,D0
    bsr XGM2_getAccess

    ; if (*pb & XGM2_STATUS_PLAYING)
    btst #XGM2_STATUS_PLAYING_SFT,Z80_DRV_STATUS
    beq.s @xgm2_pause_done
    ; *pb = (*pb & ~(XGM2_COM_RESUME_PLAY | XGM2_COM_START_PLAY)) | XGM2_COM_PAUSE_PLAY;
    move.b Z80_DRV_COMMAND,D1
    and.b #~(XGM2_COM_RESUME_PLAY|XGM2_COM_START_PLAY),D1
    or.b #XGM2_COM_PAUSE_PLAY,D1
    move.b D1,Z80_DRV_COMMAND

@xgm2_pause_done:
    ; releaseAccess(busTaken);
    Z80_Release_Bus
    rts


; NO_INLINE void XGM2_resume(void)
XGM2_resume
    ; const bool busTaken = getAccess(XGM2_ACCESS_CMD_MSK);
    moveq #XGM2_ACCESS_CMD_MSK,D0
    bsr XGM2_getAccess

    ; if (!(*pb & XGM2_STATUS_PLAYING))
    btst #XGM2_STATUS_PLAYING_SFT,Z80_DRV_STATUS
    bne.s @xgm2_resume_done
    ; if (pb[0] | pb[1])
    move.b XGM2_FM_START,D1
    or.b XGM2_FM_START+1,D1
    beq.s @xgm2_resume_done
    ; if (!(*pb & XGM2_COM_START_PLAY))
    move.b Z80_DRV_COMMAND,D1
    btst #4,D1
    bne.s @xgm2_resume_done
    ; *pb = (*pb & ~XGM2_COM_PAUSE_PLAY) | XGM2_COM_RESUME_PLAY;
    and.b #~XGM2_COM_PAUSE_PLAY,D1
    or.b #XGM2_COM_RESUME_PLAY,D1
    move.b D1,Z80_DRV_COMMAND

@xgm2_resume_done:
    ; releaseAccess(busTaken);
    Z80_Release_Bus
    rts


; static s16 getPCMChannel(const u8 priority)
; D2 = priority, returns channel (or -1) in D3
XGM2_getPCMChannel
    Z80_Get_Bus

    ; u8 status = *pb & XGM2_STATUS_PLAYING_PCM_ALL;
    move.b Z80_DRV_STATUS,D3
    ; prios[0] = *pb & 0xF;
    move.b XGM2_PCM_PRIO_EXT_INT+(XGM2_PCM_PARAM_LEN*0),D4
    and.b #$F,D4
    ; prios[1] = *pb & 0xF;
    move.b XGM2_PCM_PRIO_EXT_INT+(XGM2_PCM_PARAM_LEN*1),D5
    and.b #$F,D5
    ; prios[2] = *pb & 0xF;
    move.b XGM2_PCM_PRIO_EXT_INT+(XGM2_PCM_PARAM_LEN*2),D1
    and.b #$F,D1

    ; releaseAccess(busTaken);
    Z80_Release_Bus

    ; if (!(status & XGM2_STATUS_PLAYING_PCM3)) return SOUND_PCM_CH3;
    btst #2,D3
    beq.s @xgm2_ch3
    ; if (!(status & XGM2_STATUS_PLAYING_PCM2)) return SOUND_PCM_CH2;
    btst #1,D3
    beq.s @xgm2_ch2
    ; if (prios[2] <= priority) return SOUND_PCM_CH3;
    cmp.b D2,D1
    bls.s @xgm2_ch3
    ; if (prios[1] <= priority) return SOUND_PCM_CH2;
    cmp.b D2,D5
    bls.s @xgm2_ch2
    ; if (!(status & XGM2_STATUS_PLAYING_PCM1)) return SOUND_PCM_CH1;
    btst #0,D3
    beq.s @xgm2_ch1
    ; if (prios[0] <= priority) return SOUND_PCM_CH1;
    cmp.b D2,D4
    bls.s @xgm2_ch1
    ; return -1;
    moveq #-1,D3
    rts
@xgm2_ch3:
    moveq #2,D3
    rts
@xgm2_ch2:
    moveq #1,D3
    rts
@xgm2_ch1:
    moveq #0,D3
    rts


; NO_INLINE bool XGM2_playPCMEx(const u8 *sample, const u32 len, const SoundPCMChannel channel, const u8 priority, const bool halfRate, const bool loop)
; A1 = sample, D1 = len (bytes), D2 = priority, D3 = channel (-1 = auto)
; halfRate and loop are always FALSE
XGM2_playPCMEx
    move.l D1,D7

    ; const s16 ch = (channel == SOUND_PCM_CH_AUTO)?getPCMChannel(priority):channel;
    tst.w D3
    bpl.s @xgm2_pcm_manual
    bsr XGM2_getPCMChannel
    ; if (ch == -1) return FALSE;
    tst.w D3
    bmi @xgm2_pcm_done

    ; const bool busTaken = getAccess(XGM2_ACCESS_CMD_MSK | XGM2_ACCESS_PCM_ARG_MSK);
    moveq #XGM2_ACCESS_CMD_MSK|XGM2_ACCESS_PCM_ARG_MSK,D0
    bsr XGM2_getAccess
    bra.s @xgm2_pcm_write

@xgm2_pcm_manual:
    ; const bool busTaken = getAccess(XGM2_ACCESS_CMD_MSK | XGM2_ACCESS_PCM_ARG_MSK);
    moveq #XGM2_ACCESS_CMD_MSK|XGM2_ACCESS_PCM_ARG_MSK,D0
    bsr XGM2_getAccess

    ; u8 playing = *pb & (1 << ch);
    move.b Z80_DRV_STATUS,D0
    btst D3,D0
    beq.s @xgm2_pcm_write
    ; u8 prio = *pb & 0xF;
    move.w D3,D1
    lsl.w #3,D1
    move.l #XGM2_PCM_PRIO_EXT_INT,A0
    move.b 0(A0,D1.w),D1
    and.b #$F,D1
    ; if (playing && (prio > priority))
    cmp.b D2,D1
    bls.s @xgm2_pcm_write
    ; releaseAccess(busTaken);
    ; return FALSE;
    Z80_Release_Bus
    rts

@xgm2_pcm_write:
    ; pb = (vu8*) (XGM2_PCM_ADDR_ARG_BASE + (ch * 4));
    move.w D3,D1
    add.w D1,D1
    add.w D1,D1
    move.l #XGM2_PCM_ADDR_ARG_BASE,A0
    add.w D1,A0
    ; *pb++ = ((u32) sample) >> 8;
    move.l A1,D1
    lsr.l #8,D1
    move.b D1,(A0)+
    ; *pb++ = ((u32) sample) >> 16;
    lsr.l #8,D1
    move.b D1,(A0)+
    ; *pb++ = len >> 6;
    lsr.l #6,D7
    move.b D7,(A0)+
    ; *pb   = len >> 14;
    lsr.l #8,D7
    move.b D7,(A0)

    ; *pb = (priority & 0xF) | (halfRate?0x40:0) | (loop?0x80:0) | 0x10;
    move.l #XGM2_PCM_ARG_BASE,A0
    move.b D2,D1
    and.b #$F,D1
    or.b #$10,D1
    move.b D1,0(A0,D3.w)

    ; *pb |= (XGM2_COM_PLAY_PCM_BASE << ch);
    moveq #XGM2_COM_PLAY_PCM_BASE,D1
    lsl.b D3,D1
    or.b D1,Z80_DRV_COMMAND

    ; releaseAccess(busTaken);
    Z80_Release_Bus
    rts

@xgm2_pcm_done:
    rts


; static NO_INLINE void setMusicTempo(const u16 value)
; D2 = tempo
XGM2_setMusicTempo
    ; u16 adjTempo = divu(value << 8, IS_PAL_SYSTEM?50:60);
    and.l #$FFFF,D2
    lsl.l #8,D2
    moveq #60,D3
    move.l megadrive_workarea_pointer,A0
    tst.b xgm2_PALFlag(A0)
    beq.s @xgm2_tempo_ntsc
    moveq #50,D3
@xgm2_tempo_ntsc:
    divu D3,D2

    ; const bool busTaken = getAccess(XGM2_ACCESS_READ_TEMPO_MSK);
    moveq #XGM2_ACCESS_READ_TEMPO_MSK,D0
    bsr XGM2_getAccess

    ; *pb++ = adjTempo & 0xFF;
    move.b D2,XGM2_TEMPO_ARG_INC_FRAC
    ; *pb = adjTempo >> 8;
    lsr.w #8,D2
    move.b D2,XGM2_TEMPO_ARG_INC

    ; releaseAccess(busTaken);
    Z80_Release_Bus
    rts


; static NO_INLINE void setFMVolume(u16 value)
; D2 = volume (0-100)
XGM2_setFMVolume
    ; const bool busTaken = getAccess(XGM2_ACCESS_CMD_MSK);
    moveq #XGM2_ACCESS_CMD_MSK,D0
    bsr XGM2_getAccess

    ; *pb = (value >= 100)?0:fmVolTable[value];
    moveq #0,D1
    cmp.w #100,D2
    bhs.s @xgm2_fmvol_store
    lea fmVolTable(pc),A0
    move.b 0(A0,D2.w),D1
@xgm2_fmvol_store:
    move.b D1,XGM2_FM_ARG_VOLUME

    ; *pb |= XGM2_COM_SET_VOLUME_FM;
    or.b #XGM2_COM_SET_VOLUME_FM,Z80_DRV_COMMAND

    ; releaseAccess(busTaken);
    Z80_Release_Bus
    rts


; static bool getAccess(const u8 flag)
; D0 = flag. Released with Z80_Release_Bus. Scorpion never holds the bus across
; plugin calls, so busTaken is always FALSE and isn't tracked.
XGM2_getAccess
    ; SYS_disableInts();
    ; bool busTaken = Z80_getAndRequestBus(TRUE);
    Z80_Get_Bus

    ; while(access & flag)
    move.b XGM2_ACCESS,D1
    and.b D0,D1
    beq.s @xgm2_access_granted

    ; Z80_releaseBus();
    ; SYS_enableInts();
    Z80_Release_Bus
    ; waitSubTick(5);
    move.w #100,D1
@xgm2_access_wait:
    dbra D1,@xgm2_access_wait
    bra.s XGM2_getAccess

@xgm2_access_granted:
    rts


; FM volume conversion table
fmVolTable:
    dc.b 127,121,115,110,104,99,95,90,86,82
    dc.b 78,74,71,67,64,61,58,55,52,50
    dc.b 48,45,43,41,39,37,35,34,32,30
    dc.b 29,27,26,25,24,22,21,20,19,18
    dc.b 17,17,16,15,14,13,13,12,11,11
    dc.b 10,10,9,9,8,8,7,7,7,6
    dc.b 6,6,5,5,5,4,4,4,4,4
    dc.b 3,3,3,3,3,2,2,2,2,2
    dc.b 2,2,1,1,1,1,1,1,1,1
    dc.b 1,1,0,0,0,0,0,0,0,0
    even

; ============================================================
; Embedded Z80 XGM2 driver binary
; ============================================================
xgm2_z80_driver:
    incbin "./audio_plugins/plugin_xgm2_z80.bin"
xgm2_z80_driver_end:
