#include "config_components.h"

static const FFOutputFormat * const muxer_list[] = {
#if CONFIG_A64_MUXER
    &ff_a64_muxer,
#endif
#if CONFIG_AC3_MUXER
    &ff_ac3_muxer,
#endif
#if CONFIG_AC4_MUXER
    &ff_ac4_muxer,
#endif
#if CONFIG_ADTS_MUXER
    &ff_adts_muxer,
#endif
#if CONFIG_ADX_MUXER
    &ff_adx_muxer,
#endif
#if CONFIG_AEA_MUXER
    &ff_aea_muxer,
#endif
#if CONFIG_AIFF_MUXER
    &ff_aiff_muxer,
#endif
#if CONFIG_ALP_MUXER
    &ff_alp_muxer,
#endif
#if CONFIG_AMR_MUXER
    &ff_amr_muxer,
#endif
#if CONFIG_AMV_MUXER
    &ff_amv_muxer,
#endif
#if CONFIG_APM_MUXER
    &ff_apm_muxer,
#endif
#if CONFIG_APNG_MUXER
    &ff_apng_muxer,
#endif
#if CONFIG_APTX_MUXER
    &ff_aptx_muxer,
#endif
#if CONFIG_APTX_HD_MUXER
    &ff_aptx_hd_muxer,
#endif
#if CONFIG_APV_MUXER
    &ff_apv_muxer,
#endif
#if CONFIG_ARGO_ASF_MUXER
    &ff_argo_asf_muxer,
#endif
#if CONFIG_ARGO_CVG_MUXER
    &ff_argo_cvg_muxer,
#endif
#if CONFIG_ASF_MUXER
    &ff_asf_muxer,
#endif
#if CONFIG_ASS_MUXER
    &ff_ass_muxer,
#endif
#if CONFIG_AST_MUXER
    &ff_ast_muxer,
#endif
#if CONFIG_ASF_STREAM_MUXER
    &ff_asf_stream_muxer,
#endif
#if CONFIG_ASTC_MUXER
    &ff_astc_muxer,
#endif
#if CONFIG_AU_MUXER
    &ff_au_muxer,
#endif
#if CONFIG_AVI_MUXER
    &ff_avi_muxer,
#endif
#if CONFIG_AVIF_MUXER
    &ff_avif_muxer,
#endif
#if CONFIG_AVM2_MUXER
    &ff_avm2_muxer,
#endif
#if CONFIG_AVS2_MUXER
    &ff_avs2_muxer,
#endif
#if CONFIG_AVS3_MUXER
    &ff_avs3_muxer,
#endif
#if CONFIG_BIT_MUXER
    &ff_bit_muxer,
#endif
#if CONFIG_CAF_MUXER
    &ff_caf_muxer,
#endif
#if CONFIG_CAVSVIDEO_MUXER
    &ff_cavsvideo_muxer,
#endif
#if CONFIG_CODEC2_MUXER
    &ff_codec2_muxer,
#endif
#if CONFIG_CODEC2RAW_MUXER
    &ff_codec2raw_muxer,
#endif
#if CONFIG_CRC_MUXER
    &ff_crc_muxer,
#endif
#if CONFIG_DASH_MUXER
    &ff_dash_muxer,
#endif
#if CONFIG_DATA_MUXER
    &ff_data_muxer,
#endif
#if CONFIG_DAUD_MUXER
    &ff_daud_muxer,
#endif
#if CONFIG_DFPWM_MUXER
    &ff_dfpwm_muxer,
#endif
#if CONFIG_DIRAC_MUXER
    &ff_dirac_muxer,
#endif
#if CONFIG_DNXHD_MUXER
    &ff_dnxhd_muxer,
#endif
#if CONFIG_DTS_MUXER
    &ff_dts_muxer,
#endif
#if CONFIG_DV_MUXER
    &ff_dv_muxer,
#endif
#if CONFIG_EAC3_MUXER
    &ff_eac3_muxer,
#endif
#if CONFIG_EVC_MUXER
    &ff_evc_muxer,
#endif
#if CONFIG_F4V_MUXER
    &ff_f4v_muxer,
#endif
#if CONFIG_FFMETADATA_MUXER
    &ff_ffmetadata_muxer,
#endif
#if CONFIG_FIFO_MUXER
    &ff_fifo_muxer,
#endif
#if CONFIG_FILMSTRIP_MUXER
    &ff_filmstrip_muxer,
#endif
#if CONFIG_FITS_MUXER
    &ff_fits_muxer,
#endif
#if CONFIG_FLAC_MUXER
    &ff_flac_muxer,
#endif
#if CONFIG_FLV_MUXER
    &ff_flv_muxer,
#endif
#if CONFIG_FRAMECRC_MUXER
    &ff_framecrc_muxer,
#endif
#if CONFIG_FRAMEHASH_MUXER
    &ff_framehash_muxer,
#endif
#if CONFIG_FRAMEMD5_MUXER
    &ff_framemd5_muxer,
#endif
#if CONFIG_G722_MUXER
    &ff_g722_muxer,
#endif
#if CONFIG_G723_1_MUXER
    &ff_g723_1_muxer,
#endif
#if CONFIG_G726_MUXER
    &ff_g726_muxer,
#endif
#if CONFIG_G726LE_MUXER
    &ff_g726le_muxer,
#endif
#if CONFIG_GIF_MUXER
    &ff_gif_muxer,
#endif
#if CONFIG_GSM_MUXER
    &ff_gsm_muxer,
#endif
#if CONFIG_GXF_MUXER
    &ff_gxf_muxer,
#endif
#if CONFIG_H261_MUXER
    &ff_h261_muxer,
#endif
#if CONFIG_H263_MUXER
    &ff_h263_muxer,
#endif
#if CONFIG_H264_MUXER
    &ff_h264_muxer,
#endif
#if CONFIG_HASH_MUXER
    &ff_hash_muxer,
#endif
#if CONFIG_HDS_MUXER
    &ff_hds_muxer,
#endif
#if CONFIG_HEVC_MUXER
    &ff_hevc_muxer,
#endif
#if CONFIG_HLS_MUXER
    &ff_hls_muxer,
#endif
#if CONFIG_IAMF_MUXER
    &ff_iamf_muxer,
#endif
#if CONFIG_ICO_MUXER
    &ff_ico_muxer,
#endif
#if CONFIG_ILBC_MUXER
    &ff_ilbc_muxer,
#endif
#if CONFIG_IMAGE2_MUXER
    &ff_image2_muxer,
#endif
#if CONFIG_IMAGE2PIPE_MUXER
    &ff_image2pipe_muxer,
#endif
#if CONFIG_IPOD_MUXER
    &ff_ipod_muxer,
#endif
#if CONFIG_IRCAM_MUXER
    &ff_ircam_muxer,
#endif
#if CONFIG_ISMV_MUXER
    &ff_ismv_muxer,
#endif
#if CONFIG_ITERM2_MUXER
    &ff_iterm2_muxer,
#endif
#if CONFIG_IVF_MUXER
    &ff_ivf_muxer,
#endif
#if CONFIG_JACOSUB_MUXER
    &ff_jacosub_muxer,
#endif
#if CONFIG_JPEG_MPF_MUXER
    &ff_jpeg_mpf_muxer,
#endif
#if CONFIG_KTX_MUXER
    &ff_ktx_muxer,
#endif
#if CONFIG_KVAG_MUXER
    &ff_kvag_muxer,
#endif
#if CONFIG_LATM_MUXER
    &ff_latm_muxer,
#endif
#if CONFIG_LC3_MUXER
    &ff_lc3_muxer,
#endif
#if CONFIG_LRC_MUXER
    &ff_lrc_muxer,
#endif
#if CONFIG_M4V_MUXER
    &ff_m4v_muxer,
#endif
#if CONFIG_MCC_MUXER
    &ff_mcc_muxer,
#endif
#if CONFIG_MD5_MUXER
    &ff_md5_muxer,
#endif
#if CONFIG_MATROSKA_MUXER
    &ff_matroska_muxer,
#endif
#if CONFIG_MATROSKA_AUDIO_MUXER
    &ff_matroska_audio_muxer,
#endif
#if CONFIG_MICRODVD_MUXER
    &ff_microdvd_muxer,
#endif
#if CONFIG_MJPEG_MUXER
    &ff_mjpeg_muxer,
#endif
#if CONFIG_MLP_MUXER
    &ff_mlp_muxer,
#endif
#if CONFIG_MMF_MUXER
    &ff_mmf_muxer,
#endif
#if CONFIG_MOV_MUXER
    &ff_mov_muxer,
#endif
#if CONFIG_MP2_MUXER
    &ff_mp2_muxer,
#endif
#if CONFIG_MP3_MUXER
    &ff_mp3_muxer,
#endif
#if CONFIG_MP4_MUXER
    &ff_mp4_muxer,
#endif
#if CONFIG_MPEG1SYSTEM_MUXER
    &ff_mpeg1system_muxer,
#endif
#if CONFIG_MPEG1VCD_MUXER
    &ff_mpeg1vcd_muxer,
#endif
#if CONFIG_MPEG1VIDEO_MUXER
    &ff_mpeg1video_muxer,
#endif
#if CONFIG_MPEG2DVD_MUXER
    &ff_mpeg2dvd_muxer,
#endif
#if CONFIG_MPEG2SVCD_MUXER
    &ff_mpeg2svcd_muxer,
#endif
#if CONFIG_MPEG2VIDEO_MUXER
    &ff_mpeg2video_muxer,
#endif
#if CONFIG_MPEG2VOB_MUXER
    &ff_mpeg2vob_muxer,
#endif
#if CONFIG_MPEGTS_MUXER
    &ff_mpegts_muxer,
#endif
#if CONFIG_MPJPEG_MUXER
    &ff_mpjpeg_muxer,
#endif
#if CONFIG_MXF_MUXER
    &ff_mxf_muxer,
#endif
#if CONFIG_MXF_D10_MUXER
    &ff_mxf_d10_muxer,
#endif
#if CONFIG_MXF_OPATOM_MUXER
    &ff_mxf_opatom_muxer,
#endif
#if CONFIG_NULL_MUXER
    &ff_null_muxer,
#endif
#if CONFIG_NUT_MUXER
    &ff_nut_muxer,
#endif
#if CONFIG_OBU_MUXER
    &ff_obu_muxer,
#endif
#if CONFIG_OGA_MUXER
    &ff_oga_muxer,
#endif
#if CONFIG_OGG_MUXER
    &ff_ogg_muxer,
#endif
#if CONFIG_OGV_MUXER
    &ff_ogv_muxer,
#endif
#if CONFIG_OMA_MUXER
    &ff_oma_muxer,
#endif
#if CONFIG_OPUS_MUXER
    &ff_opus_muxer,
#endif
#if CONFIG_PCM_ALAW_MUXER
    &ff_pcm_alaw_muxer,
#endif
#if CONFIG_PCM_MULAW_MUXER
    &ff_pcm_mulaw_muxer,
#endif
#if CONFIG_PCM_VIDC_MUXER
    &ff_pcm_vidc_muxer,
#endif
#if CONFIG_PCM_F64BE_MUXER
    &ff_pcm_f64be_muxer,
#endif
#if CONFIG_PCM_F64LE_MUXER
    &ff_pcm_f64le_muxer,
#endif
#if CONFIG_PCM_F32BE_MUXER
    &ff_pcm_f32be_muxer,
#endif
#if CONFIG_PCM_F32LE_MUXER
    &ff_pcm_f32le_muxer,
#endif
#if CONFIG_PCM_S32BE_MUXER
    &ff_pcm_s32be_muxer,
#endif
#if CONFIG_PCM_S32LE_MUXER
    &ff_pcm_s32le_muxer,
#endif
#if CONFIG_PCM_S24BE_MUXER
    &ff_pcm_s24be_muxer,
#endif
#if CONFIG_PCM_S24LE_MUXER
    &ff_pcm_s24le_muxer,
#endif
#if CONFIG_PCM_S16BE_MUXER
    &ff_pcm_s16be_muxer,
#endif
#if CONFIG_PCM_S16LE_MUXER
    &ff_pcm_s16le_muxer,
#endif
#if CONFIG_PCM_S8_MUXER
    &ff_pcm_s8_muxer,
#endif
#if CONFIG_PCM_U32BE_MUXER
    &ff_pcm_u32be_muxer,
#endif
#if CONFIG_PCM_U32LE_MUXER
    &ff_pcm_u32le_muxer,
#endif
#if CONFIG_PCM_U24BE_MUXER
    &ff_pcm_u24be_muxer,
#endif
#if CONFIG_PCM_U24LE_MUXER
    &ff_pcm_u24le_muxer,
#endif
#if CONFIG_PCM_U16BE_MUXER
    &ff_pcm_u16be_muxer,
#endif
#if CONFIG_PCM_U16LE_MUXER
    &ff_pcm_u16le_muxer,
#endif
#if CONFIG_PCM_U8_MUXER
    &ff_pcm_u8_muxer,
#endif
#if CONFIG_PDV_MUXER
    &ff_pdv_muxer,
#endif
#if CONFIG_PSP_MUXER
    &ff_psp_muxer,
#endif
#if CONFIG_RAWVIDEO_MUXER
    &ff_rawvideo_muxer,
#endif
#if CONFIG_RCWT_MUXER
    &ff_rcwt_muxer,
#endif
#if CONFIG_RM_MUXER
    &ff_rm_muxer,
#endif
#if CONFIG_ROQ_MUXER
    &ff_roq_muxer,
#endif
#if CONFIG_RSO_MUXER
    &ff_rso_muxer,
#endif
#if CONFIG_RTP_MUXER
    &ff_rtp_muxer,
#endif
#if CONFIG_RTP_MPEGTS_MUXER
    &ff_rtp_mpegts_muxer,
#endif
#if CONFIG_RTSP_MUXER
    &ff_rtsp_muxer,
#endif
#if CONFIG_SAP_MUXER
    &ff_sap_muxer,
#endif
#if CONFIG_SBC_MUXER
    &ff_sbc_muxer,
#endif
#if CONFIG_SCC_MUXER
    &ff_scc_muxer,
#endif
#if CONFIG_SEGAFILM_MUXER
    &ff_segafilm_muxer,
#endif
#if CONFIG_SEGMENT_MUXER
    &ff_segment_muxer,
#endif
#if CONFIG_STREAM_SEGMENT_MUXER
    &ff_stream_segment_muxer,
#endif
#if CONFIG_SMJPEG_MUXER
    &ff_smjpeg_muxer,
#endif
#if CONFIG_SMOOTHSTREAMING_MUXER
    &ff_smoothstreaming_muxer,
#endif
#if CONFIG_SOX_MUXER
    &ff_sox_muxer,
#endif
#if CONFIG_SPX_MUXER
    &ff_spx_muxer,
#endif
#if CONFIG_SPDIF_MUXER
    &ff_spdif_muxer,
#endif
#if CONFIG_SRT_MUXER
    &ff_srt_muxer,
#endif
#if CONFIG_STREAMHASH_MUXER
    &ff_streamhash_muxer,
#endif
#if CONFIG_SUP_MUXER
    &ff_sup_muxer,
#endif
#if CONFIG_SWF_MUXER
    &ff_swf_muxer,
#endif
#if CONFIG_TEE_MUXER
    &ff_tee_muxer,
#endif
#if CONFIG_TG2_MUXER
    &ff_tg2_muxer,
#endif
#if CONFIG_TGP_MUXER
    &ff_tgp_muxer,
#endif
#if CONFIG_MKVTIMESTAMP_V2_MUXER
    &ff_mkvtimestamp_v2_muxer,
#endif
#if CONFIG_TRUEHD_MUXER
    &ff_truehd_muxer,
#endif
#if CONFIG_TTA_MUXER
    &ff_tta_muxer,
#endif
#if CONFIG_TTML_MUXER
    &ff_ttml_muxer,
#endif
#if CONFIG_UNCODEDFRAMECRC_MUXER
    &ff_uncodedframecrc_muxer,
#endif
#if CONFIG_VC1_MUXER
    &ff_vc1_muxer,
#endif
#if CONFIG_VC1T_MUXER
    &ff_vc1t_muxer,
#endif
#if CONFIG_VOC_MUXER
    &ff_voc_muxer,
#endif
#if CONFIG_VVC_MUXER
    &ff_vvc_muxer,
#endif
#if CONFIG_W64_MUXER
    &ff_w64_muxer,
#endif
#if CONFIG_WAV_MUXER
    &ff_wav_muxer,
#endif
#if CONFIG_WEBM_MUXER
    &ff_webm_muxer,
#endif
#if CONFIG_WEBM_DASH_MANIFEST_MUXER
    &ff_webm_dash_manifest_muxer,
#endif
#if CONFIG_WEBM_CHUNK_MUXER
    &ff_webm_chunk_muxer,
#endif
#if CONFIG_WEBP_MUXER
    &ff_webp_muxer,
#endif
#if CONFIG_WEBVTT_MUXER
    &ff_webvtt_muxer,
#endif
#if CONFIG_WSAUD_MUXER
    &ff_wsaud_muxer,
#endif
#if CONFIG_WTV_MUXER
    &ff_wtv_muxer,
#endif
#if CONFIG_WV_MUXER
    &ff_wv_muxer,
#endif
#if CONFIG_YUV4MPEGPIPE_MUXER
    &ff_yuv4mpegpipe_muxer,
#endif
    NULL };
