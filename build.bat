::Build the universal Scorpion library (Amiga/MD/NeoGeo)
vasmm68k_mot -kick1hunks -Fhunkexe -nosym -o .\blitzlibs\bin\scorpionlib.obj .\blitzlibs\universal\scorpionlib_uni.asm

::Build the Amiga specific functions
vasmm68k_mot -kick1hunks -Fhunkexe -nosym -o .\blitzlibs\bin\scorpionlib_ami.obj .\blitzlibs\amiga\scorpionlib_ami.asm

::Build the NeoGeo specific functions
vasmm68k_mot -kick1hunks -Fhunkexe -nosym -o .\blitzlibs\bin\scorpionlib_neo.obj .\blitzlibs\neogeo\scorpionlib_neo.asm

::Build the Mega Drive specific functions
vasmm68k_mot -kick1hunks -Fhunkexe -nosym -o .\blitzlibs\bin\scorpionlib_md.obj .\blitzlibs\megadrive\scorpionlib_md.asm

::Build the Amiga custom disk boot sector
vasmm68k_mot -Fbin -nosym -o .\amiga_boot_sector\bin\bootsector.bin .\amiga_boot_sector\bootsector.asm

::Build all of the audio plugins (Z80)
sjasm .\audio_api\plugin_xgm_z80.s80 .\audio_api\audio_plugins\plugin_xgm_z80.bin
sjasm .\audio_api\plugin_xgm2_z80.s80 .\audio_api\audio_plugins\plugin_xgm2_z80.bin
call .\audio_api\nullsound\build_nullsound.bat

::Build all of the audio plugins (M68K)
vasmm68k_mot -pic -Fbin -nosym -o .\audio_api\audio_plugins\pt_audio.bin .\audio_api\plugin_ptplayer.asm
vasmm68k_mot -pic -Fbin -nosym -o .\audio_api\audio_plugins\mdsdrv_audio.bin .\audio_api\plugin_mdsdrv.asm
vasmm68k_mot -pic -Fbin -nosym -o .\audio_api\audio_plugins\xgm_audio.bin .\audio_api\plugin_xgm.asm
vasmm68k_mot -pic -Fbin -nosym -o .\audio_api\audio_plugins\xgm2_audio.bin .\audio_api\plugin_xgm2.asm
vasmm68k_mot -pic -Fbin -nosym -o .\audio_api\audio_plugins\pico_audio.bin .\audio_api\plugin_pico.asm
vasmm68k_mot -pic -Fbin -nosym -o .\audio_api\audio_plugins\nullsound_audio.bin .\audio_api\plugin_nullsound.asm

::Build all of the CD audio plugins (M68K)
vasmm68k_mot -pic -Fbin -nosym -I .\cdaudio_api -o .\cdaudio_api\cdaudio_plugins\cd32_cdaudio.bin .\cdaudio_api\plugin_cd32.asm
vasmm68k_mot -pic -Fbin -nosym -I .\cdaudio_api -o .\cdaudio_api\cdaudio_plugins\cdtv_cdaudio.bin .\cdaudio_api\plugin_cdtv.asm
vasmm68k_mot -pic -Fbin -nosym -I .\cdaudio_api -o .\cdaudio_api\cdaudio_plugins\neocd_cdaudio.bin .\cdaudio_api\plugin_neocd.asm
vasmm68k_mot -pic -Fbin -nosym -I .\cdaudio_api -o .\cdaudio_api\cdaudio_plugins\adpcmb_cdaudio.bin .\cdaudio_api\plugin_adpcmb.asm
