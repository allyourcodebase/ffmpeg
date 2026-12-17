#include "config_components.h"

static const FFInputFormat * const demuxer_list[] = {
#if CONFIG_AA_DEMUXER
    &ff_aa_demuxer,
#endif
#if CONFIG_AAC_DEMUXER
    &ff_aac_demuxer,
#endif
#if CONFIG_AAX_DEMUXER
    &ff_aax_demuxer,
#endif
#if CONFIG_AC3_DEMUXER
    &ff_ac3_demuxer,
#endif
#if CONFIG_AC4_DEMUXER
    &ff_ac4_demuxer,
#endif
#if CONFIG_ACE_DEMUXER
    &ff_ace_demuxer,
#endif
#if CONFIG_ACM_DEMUXER
    &ff_acm_demuxer,
#endif
#if CONFIG_ACT_DEMUXER
    &ff_act_demuxer,
#endif
#if CONFIG_ADF_DEMUXER
    &ff_adf_demuxer,
#endif
#if CONFIG_ADP_DEMUXER
    &ff_adp_demuxer,
#endif
#if CONFIG_ADS_DEMUXER
    &ff_ads_demuxer,
#endif
#if CONFIG_ADX_DEMUXER
    &ff_adx_demuxer,
#endif
#if CONFIG_AEA_DEMUXER
    &ff_aea_demuxer,
#endif
#if CONFIG_AFC_DEMUXER
    &ff_afc_demuxer,
#endif
#if CONFIG_AIFF_DEMUXER
    &ff_aiff_demuxer,
#endif
#if CONFIG_AIX_DEMUXER
    &ff_aix_demuxer,
#endif
#if CONFIG_ALP_DEMUXER
    &ff_alp_demuxer,
#endif
#if CONFIG_AMR_DEMUXER
    &ff_amr_demuxer,
#endif
#if CONFIG_AMRNB_DEMUXER
    &ff_amrnb_demuxer,
#endif
#if CONFIG_AMRWB_DEMUXER
    &ff_amrwb_demuxer,
#endif
#if CONFIG_ANM_DEMUXER
    &ff_anm_demuxer,
#endif
#if CONFIG_APAC_DEMUXER
    &ff_apac_demuxer,
#endif
#if CONFIG_APC_DEMUXER
    &ff_apc_demuxer,
#endif
#if CONFIG_APE_DEMUXER
    &ff_ape_demuxer,
#endif
#if CONFIG_APM_DEMUXER
    &ff_apm_demuxer,
#endif
#if CONFIG_APNG_DEMUXER
    &ff_apng_demuxer,
#endif
#if CONFIG_APTX_DEMUXER
    &ff_aptx_demuxer,
#endif
#if CONFIG_APTX_HD_DEMUXER
    &ff_aptx_hd_demuxer,
#endif
#if CONFIG_APV_DEMUXER
    &ff_apv_demuxer,
#endif
#if CONFIG_AQTITLE_DEMUXER
    &ff_aqtitle_demuxer,
#endif
#if CONFIG_ARGO_ASF_DEMUXER
    &ff_argo_asf_demuxer,
#endif
#if CONFIG_ARGO_BRP_DEMUXER
    &ff_argo_brp_demuxer,
#endif
#if CONFIG_ARGO_CVG_DEMUXER
    &ff_argo_cvg_demuxer,
#endif
#if CONFIG_ASF_DEMUXER
    &ff_asf_demuxer,
#endif
#if CONFIG_ASS_DEMUXER
    &ff_ass_demuxer,
#endif
#if CONFIG_AST_DEMUXER
    &ff_ast_demuxer,
#endif
#if CONFIG_ASTC_DEMUXER
    &ff_astc_demuxer,
#endif
#if CONFIG_AU_DEMUXER
    &ff_au_demuxer,
#endif
#if CONFIG_AV1_DEMUXER
    &ff_av1_demuxer,
#endif
#if CONFIG_AVI_DEMUXER
    &ff_avi_demuxer,
#endif
#if CONFIG_AVR_DEMUXER
    &ff_avr_demuxer,
#endif
#if CONFIG_AVS_DEMUXER
    &ff_avs_demuxer,
#endif
#if CONFIG_AVS2_DEMUXER
    &ff_avs2_demuxer,
#endif
#if CONFIG_AVS3_DEMUXER
    &ff_avs3_demuxer,
#endif
#if CONFIG_BETHSOFTVID_DEMUXER
    &ff_bethsoftvid_demuxer,
#endif
#if CONFIG_BFI_DEMUXER
    &ff_bfi_demuxer,
#endif
#if CONFIG_BINTEXT_DEMUXER
    &ff_bintext_demuxer,
#endif
#if CONFIG_BINK_DEMUXER
    &ff_bink_demuxer,
#endif
#if CONFIG_BINKA_DEMUXER
    &ff_binka_demuxer,
#endif
#if CONFIG_BIT_DEMUXER
    &ff_bit_demuxer,
#endif
#if CONFIG_BITPACKED_DEMUXER
    &ff_bitpacked_demuxer,
#endif
#if CONFIG_BMV_DEMUXER
    &ff_bmv_demuxer,
#endif
#if CONFIG_BFSTM_DEMUXER
    &ff_bfstm_demuxer,
#endif
#if CONFIG_BRSTM_DEMUXER
    &ff_brstm_demuxer,
#endif
#if CONFIG_BOA_DEMUXER
    &ff_boa_demuxer,
#endif
#if CONFIG_BONK_DEMUXER
    &ff_bonk_demuxer,
#endif
#if CONFIG_C93_DEMUXER
    &ff_c93_demuxer,
#endif
#if CONFIG_CAF_DEMUXER
    &ff_caf_demuxer,
#endif
#if CONFIG_CAVSVIDEO_DEMUXER
    &ff_cavsvideo_demuxer,
#endif
#if CONFIG_CDG_DEMUXER
    &ff_cdg_demuxer,
#endif
#if CONFIG_CDXL_DEMUXER
    &ff_cdxl_demuxer,
#endif
#if CONFIG_CINE_DEMUXER
    &ff_cine_demuxer,
#endif
#if CONFIG_CODEC2_DEMUXER
    &ff_codec2_demuxer,
#endif
#if CONFIG_CODEC2RAW_DEMUXER
    &ff_codec2raw_demuxer,
#endif
#if CONFIG_CONCAT_DEMUXER
    &ff_concat_demuxer,
#endif
#if CONFIG_DATA_DEMUXER
    &ff_data_demuxer,
#endif
#if CONFIG_DAUD_DEMUXER
    &ff_daud_demuxer,
#endif
#if CONFIG_DCSTR_DEMUXER
    &ff_dcstr_demuxer,
#endif
#if CONFIG_DERF_DEMUXER
    &ff_derf_demuxer,
#endif
#if CONFIG_DFA_DEMUXER
    &ff_dfa_demuxer,
#endif
#if CONFIG_DFPWM_DEMUXER
    &ff_dfpwm_demuxer,
#endif
#if CONFIG_DHAV_DEMUXER
    &ff_dhav_demuxer,
#endif
#if CONFIG_DIRAC_DEMUXER
    &ff_dirac_demuxer,
#endif
#if CONFIG_DNXHD_DEMUXER
    &ff_dnxhd_demuxer,
#endif
#if CONFIG_DSF_DEMUXER
    &ff_dsf_demuxer,
#endif
#if CONFIG_DSICIN_DEMUXER
    &ff_dsicin_demuxer,
#endif
#if CONFIG_DSS_DEMUXER
    &ff_dss_demuxer,
#endif
#if CONFIG_DTS_DEMUXER
    &ff_dts_demuxer,
#endif
#if CONFIG_DTSHD_DEMUXER
    &ff_dtshd_demuxer,
#endif
#if CONFIG_DV_DEMUXER
    &ff_dv_demuxer,
#endif
#if CONFIG_DVBSUB_DEMUXER
    &ff_dvbsub_demuxer,
#endif
#if CONFIG_DVBTXT_DEMUXER
    &ff_dvbtxt_demuxer,
#endif
#if CONFIG_DXA_DEMUXER
    &ff_dxa_demuxer,
#endif
#if CONFIG_EA_DEMUXER
    &ff_ea_demuxer,
#endif
#if CONFIG_EA_CDATA_DEMUXER
    &ff_ea_cdata_demuxer,
#endif
#if CONFIG_EAC3_DEMUXER
    &ff_eac3_demuxer,
#endif
#if CONFIG_EPAF_DEMUXER
    &ff_epaf_demuxer,
#endif
#if CONFIG_EVC_DEMUXER
    &ff_evc_demuxer,
#endif
#if CONFIG_FFMETADATA_DEMUXER
    &ff_ffmetadata_demuxer,
#endif
#if CONFIG_FILMSTRIP_DEMUXER
    &ff_filmstrip_demuxer,
#endif
#if CONFIG_FITS_DEMUXER
    &ff_fits_demuxer,
#endif
#if CONFIG_FLAC_DEMUXER
    &ff_flac_demuxer,
#endif
#if CONFIG_FLIC_DEMUXER
    &ff_flic_demuxer,
#endif
#if CONFIG_FLV_DEMUXER
    &ff_flv_demuxer,
#endif
#if CONFIG_LIVE_FLV_DEMUXER
    &ff_live_flv_demuxer,
#endif
#if CONFIG_FOURXM_DEMUXER
    &ff_fourxm_demuxer,
#endif
#if CONFIG_FRM_DEMUXER
    &ff_frm_demuxer,
#endif
#if CONFIG_FSB_DEMUXER
    &ff_fsb_demuxer,
#endif
#if CONFIG_FWSE_DEMUXER
    &ff_fwse_demuxer,
#endif
#if CONFIG_G722_DEMUXER
    &ff_g722_demuxer,
#endif
#if CONFIG_G723_1_DEMUXER
    &ff_g723_1_demuxer,
#endif
#if CONFIG_G726_DEMUXER
    &ff_g726_demuxer,
#endif
#if CONFIG_G726LE_DEMUXER
    &ff_g726le_demuxer,
#endif
#if CONFIG_G728_DEMUXER
    &ff_g728_demuxer,
#endif
#if CONFIG_G729_DEMUXER
    &ff_g729_demuxer,
#endif
#if CONFIG_GDV_DEMUXER
    &ff_gdv_demuxer,
#endif
#if CONFIG_GENH_DEMUXER
    &ff_genh_demuxer,
#endif
#if CONFIG_GIF_DEMUXER
    &ff_gif_demuxer,
#endif
#if CONFIG_GSM_DEMUXER
    &ff_gsm_demuxer,
#endif
#if CONFIG_GXF_DEMUXER
    &ff_gxf_demuxer,
#endif
#if CONFIG_H261_DEMUXER
    &ff_h261_demuxer,
#endif
#if CONFIG_H263_DEMUXER
    &ff_h263_demuxer,
#endif
#if CONFIG_H264_DEMUXER
    &ff_h264_demuxer,
#endif
#if CONFIG_HCA_DEMUXER
    &ff_hca_demuxer,
#endif
#if CONFIG_HCOM_DEMUXER
    &ff_hcom_demuxer,
#endif
#if CONFIG_HEVC_DEMUXER
    &ff_hevc_demuxer,
#endif
#if CONFIG_HLS_DEMUXER
    &ff_hls_demuxer,
#endif
#if CONFIG_HNM_DEMUXER
    &ff_hnm_demuxer,
#endif
#if CONFIG_HXVS_DEMUXER
    &ff_hxvs_demuxer,
#endif
#if CONFIG_IAMF_DEMUXER
    &ff_iamf_demuxer,
#endif
#if CONFIG_ICO_DEMUXER
    &ff_ico_demuxer,
#endif
#if CONFIG_IDCIN_DEMUXER
    &ff_idcin_demuxer,
#endif
#if CONFIG_IDF_DEMUXER
    &ff_idf_demuxer,
#endif
#if CONFIG_IFF_DEMUXER
    &ff_iff_demuxer,
#endif
#if CONFIG_IFV_DEMUXER
    &ff_ifv_demuxer,
#endif
#if CONFIG_ILBC_DEMUXER
    &ff_ilbc_demuxer,
#endif
#if CONFIG_IMAGE2_DEMUXER
    &ff_image2_demuxer,
#endif
#if CONFIG_IMAGE2PIPE_DEMUXER
    &ff_image2pipe_demuxer,
#endif
#if CONFIG_IMAGE2_ALIAS_PIX_DEMUXER
    &ff_image2_alias_pix_demuxer,
#endif
#if CONFIG_IMAGE2_BRENDER_PIX_DEMUXER
    &ff_image2_brender_pix_demuxer,
#endif
#if CONFIG_INGENIENT_DEMUXER
    &ff_ingenient_demuxer,
#endif
#if CONFIG_IPMOVIE_DEMUXER
    &ff_ipmovie_demuxer,
#endif
#if CONFIG_IPU_DEMUXER
    &ff_ipu_demuxer,
#endif
#if CONFIG_IRCAM_DEMUXER
    &ff_ircam_demuxer,
#endif
#if CONFIG_ISS_DEMUXER
    &ff_iss_demuxer,
#endif
#if CONFIG_IV8_DEMUXER
    &ff_iv8_demuxer,
#endif
#if CONFIG_IVF_DEMUXER
    &ff_ivf_demuxer,
#endif
#if CONFIG_IVR_DEMUXER
    &ff_ivr_demuxer,
#endif
#if CONFIG_JACOSUB_DEMUXER
    &ff_jacosub_demuxer,
#endif
#if CONFIG_JV_DEMUXER
    &ff_jv_demuxer,
#endif
#if CONFIG_JPEG_MPF_DEMUXER
    &ff_jpeg_mpf_demuxer,
#endif
#if CONFIG_JPEGXL_ANIM_DEMUXER
    &ff_jpegxl_anim_demuxer,
#endif
#if CONFIG_KTX_DEMUXER
    &ff_ktx_demuxer,
#endif
#if CONFIG_KUX_DEMUXER
    &ff_kux_demuxer,
#endif
#if CONFIG_KVAG_DEMUXER
    &ff_kvag_demuxer,
#endif
#if CONFIG_LAF_DEMUXER
    &ff_laf_demuxer,
#endif
#if CONFIG_LC3_DEMUXER
    &ff_lc3_demuxer,
#endif
#if CONFIG_LMLM4_DEMUXER
    &ff_lmlm4_demuxer,
#endif
#if CONFIG_LOAS_DEMUXER
    &ff_loas_demuxer,
#endif
#if CONFIG_LUODAT_DEMUXER
    &ff_luodat_demuxer,
#endif
#if CONFIG_LRC_DEMUXER
    &ff_lrc_demuxer,
#endif
#if CONFIG_LVF_DEMUXER
    &ff_lvf_demuxer,
#endif
#if CONFIG_LXF_DEMUXER
    &ff_lxf_demuxer,
#endif
#if CONFIG_M4V_DEMUXER
    &ff_m4v_demuxer,
#endif
#if CONFIG_MCA_DEMUXER
    &ff_mca_demuxer,
#endif
#if CONFIG_MCC_DEMUXER
    &ff_mcc_demuxer,
#endif
#if CONFIG_MATROSKA_DEMUXER
    &ff_matroska_demuxer,
#endif
#if CONFIG_MGSTS_DEMUXER
    &ff_mgsts_demuxer,
#endif
#if CONFIG_MICRODVD_DEMUXER
    &ff_microdvd_demuxer,
#endif
#if CONFIG_MJPEG_DEMUXER
    &ff_mjpeg_demuxer,
#endif
#if CONFIG_MJPEG_2000_DEMUXER
    &ff_mjpeg_2000_demuxer,
#endif
#if CONFIG_MLP_DEMUXER
    &ff_mlp_demuxer,
#endif
#if CONFIG_MLV_DEMUXER
    &ff_mlv_demuxer,
#endif
#if CONFIG_MM_DEMUXER
    &ff_mm_demuxer,
#endif
#if CONFIG_MMF_DEMUXER
    &ff_mmf_demuxer,
#endif
#if CONFIG_MODS_DEMUXER
    &ff_mods_demuxer,
#endif
#if CONFIG_MOFLEX_DEMUXER
    &ff_moflex_demuxer,
#endif
#if CONFIG_MOV_DEMUXER
    &ff_mov_demuxer,
#endif
#if CONFIG_MP3_DEMUXER
    &ff_mp3_demuxer,
#endif
#if CONFIG_MPC_DEMUXER
    &ff_mpc_demuxer,
#endif
#if CONFIG_MPC8_DEMUXER
    &ff_mpc8_demuxer,
#endif
#if CONFIG_MPEGPS_DEMUXER
    &ff_mpegps_demuxer,
#endif
#if CONFIG_MPEGTS_DEMUXER
    &ff_mpegts_demuxer,
#endif
#if CONFIG_MPEGTSRAW_DEMUXER
    &ff_mpegtsraw_demuxer,
#endif
#if CONFIG_MPEGVIDEO_DEMUXER
    &ff_mpegvideo_demuxer,
#endif
#if CONFIG_MPJPEG_DEMUXER
    &ff_mpjpeg_demuxer,
#endif
#if CONFIG_MPL2_DEMUXER
    &ff_mpl2_demuxer,
#endif
#if CONFIG_MPSUB_DEMUXER
    &ff_mpsub_demuxer,
#endif
#if CONFIG_MSF_DEMUXER
    &ff_msf_demuxer,
#endif
#if CONFIG_MSNWC_TCP_DEMUXER
    &ff_msnwc_tcp_demuxer,
#endif
#if CONFIG_MSP_DEMUXER
    &ff_msp_demuxer,
#endif
#if CONFIG_MTAF_DEMUXER
    &ff_mtaf_demuxer,
#endif
#if CONFIG_MTV_DEMUXER
    &ff_mtv_demuxer,
#endif
#if CONFIG_MUSX_DEMUXER
    &ff_musx_demuxer,
#endif
#if CONFIG_MV_DEMUXER
    &ff_mv_demuxer,
#endif
#if CONFIG_MVI_DEMUXER
    &ff_mvi_demuxer,
#endif
#if CONFIG_MVR_DEMUXER
    &ff_mvr_demuxer,
#endif
#if CONFIG_MXF_DEMUXER
    &ff_mxf_demuxer,
#endif
#if CONFIG_MXG_DEMUXER
    &ff_mxg_demuxer,
#endif
#if CONFIG_NC_DEMUXER
    &ff_nc_demuxer,
#endif
#if CONFIG_NISTSPHERE_DEMUXER
    &ff_nistsphere_demuxer,
#endif
#if CONFIG_NSP_DEMUXER
    &ff_nsp_demuxer,
#endif
#if CONFIG_NSV_DEMUXER
    &ff_nsv_demuxer,
#endif
#if CONFIG_NUT_DEMUXER
    &ff_nut_demuxer,
#endif
#if CONFIG_NUV_DEMUXER
    &ff_nuv_demuxer,
#endif
#if CONFIG_OBU_DEMUXER
    &ff_obu_demuxer,
#endif
#if CONFIG_OGG_DEMUXER
    &ff_ogg_demuxer,
#endif
#if CONFIG_OMA_DEMUXER
    &ff_oma_demuxer,
#endif
#if CONFIG_OSQ_DEMUXER
    &ff_osq_demuxer,
#endif
#if CONFIG_PAF_DEMUXER
    &ff_paf_demuxer,
#endif
#if CONFIG_PCM_ALAW_DEMUXER
    &ff_pcm_alaw_demuxer,
#endif
#if CONFIG_PCM_MULAW_DEMUXER
    &ff_pcm_mulaw_demuxer,
#endif
#if CONFIG_PCM_VIDC_DEMUXER
    &ff_pcm_vidc_demuxer,
#endif
#if CONFIG_PCM_F64BE_DEMUXER
    &ff_pcm_f64be_demuxer,
#endif
#if CONFIG_PCM_F64LE_DEMUXER
    &ff_pcm_f64le_demuxer,
#endif
#if CONFIG_PCM_F32BE_DEMUXER
    &ff_pcm_f32be_demuxer,
#endif
#if CONFIG_PCM_F32LE_DEMUXER
    &ff_pcm_f32le_demuxer,
#endif
#if CONFIG_PCM_S32BE_DEMUXER
    &ff_pcm_s32be_demuxer,
#endif
#if CONFIG_PCM_S32LE_DEMUXER
    &ff_pcm_s32le_demuxer,
#endif
#if CONFIG_PCM_S24BE_DEMUXER
    &ff_pcm_s24be_demuxer,
#endif
#if CONFIG_PCM_S24LE_DEMUXER
    &ff_pcm_s24le_demuxer,
#endif
#if CONFIG_PCM_S16BE_DEMUXER
    &ff_pcm_s16be_demuxer,
#endif
#if CONFIG_PCM_S16LE_DEMUXER
    &ff_pcm_s16le_demuxer,
#endif
#if CONFIG_PCM_S8_DEMUXER
    &ff_pcm_s8_demuxer,
#endif
#if CONFIG_PCM_U32BE_DEMUXER
    &ff_pcm_u32be_demuxer,
#endif
#if CONFIG_PCM_U32LE_DEMUXER
    &ff_pcm_u32le_demuxer,
#endif
#if CONFIG_PCM_U24BE_DEMUXER
    &ff_pcm_u24be_demuxer,
#endif
#if CONFIG_PCM_U24LE_DEMUXER
    &ff_pcm_u24le_demuxer,
#endif
#if CONFIG_PCM_U16BE_DEMUXER
    &ff_pcm_u16be_demuxer,
#endif
#if CONFIG_PCM_U16LE_DEMUXER
    &ff_pcm_u16le_demuxer,
#endif
#if CONFIG_PCM_U8_DEMUXER
    &ff_pcm_u8_demuxer,
#endif
#if CONFIG_PDV_DEMUXER
    &ff_pdv_demuxer,
#endif
#if CONFIG_PJS_DEMUXER
    &ff_pjs_demuxer,
#endif
#if CONFIG_PMP_DEMUXER
    &ff_pmp_demuxer,
#endif
#if CONFIG_PP_BNK_DEMUXER
    &ff_pp_bnk_demuxer,
#endif
#if CONFIG_PVA_DEMUXER
    &ff_pva_demuxer,
#endif
#if CONFIG_PVF_DEMUXER
    &ff_pvf_demuxer,
#endif
#if CONFIG_QCP_DEMUXER
    &ff_qcp_demuxer,
#endif
#if CONFIG_QOA_DEMUXER
    &ff_qoa_demuxer,
#endif
#if CONFIG_R3D_DEMUXER
    &ff_r3d_demuxer,
#endif
#if CONFIG_RAWVIDEO_DEMUXER
    &ff_rawvideo_demuxer,
#endif
#if CONFIG_RCWT_DEMUXER
    &ff_rcwt_demuxer,
#endif
#if CONFIG_REALTEXT_DEMUXER
    &ff_realtext_demuxer,
#endif
#if CONFIG_REDSPARK_DEMUXER
    &ff_redspark_demuxer,
#endif
#if CONFIG_RKA_DEMUXER
    &ff_rka_demuxer,
#endif
#if CONFIG_RL2_DEMUXER
    &ff_rl2_demuxer,
#endif
#if CONFIG_RM_DEMUXER
    &ff_rm_demuxer,
#endif
#if CONFIG_ROQ_DEMUXER
    &ff_roq_demuxer,
#endif
#if CONFIG_RPL_DEMUXER
    &ff_rpl_demuxer,
#endif
#if CONFIG_RSD_DEMUXER
    &ff_rsd_demuxer,
#endif
#if CONFIG_RSO_DEMUXER
    &ff_rso_demuxer,
#endif
#if CONFIG_RTP_DEMUXER
    &ff_rtp_demuxer,
#endif
#if CONFIG_RTSP_DEMUXER
    &ff_rtsp_demuxer,
#endif
#if CONFIG_S337M_DEMUXER
    &ff_s337m_demuxer,
#endif
#if CONFIG_SAMI_DEMUXER
    &ff_sami_demuxer,
#endif
#if CONFIG_SAP_DEMUXER
    &ff_sap_demuxer,
#endif
#if CONFIG_SBC_DEMUXER
    &ff_sbc_demuxer,
#endif
#if CONFIG_SBG_DEMUXER
    &ff_sbg_demuxer,
#endif
#if CONFIG_SCC_DEMUXER
    &ff_scc_demuxer,
#endif
#if CONFIG_SCD_DEMUXER
    &ff_scd_demuxer,
#endif
#if CONFIG_SDNS_DEMUXER
    &ff_sdns_demuxer,
#endif
#if CONFIG_SDP_DEMUXER
    &ff_sdp_demuxer,
#endif
#if CONFIG_SDR2_DEMUXER
    &ff_sdr2_demuxer,
#endif
#if CONFIG_SDS_DEMUXER
    &ff_sds_demuxer,
#endif
#if CONFIG_SDX_DEMUXER
    &ff_sdx_demuxer,
#endif
#if CONFIG_SEGAFILM_DEMUXER
    &ff_segafilm_demuxer,
#endif
#if CONFIG_SER_DEMUXER
    &ff_ser_demuxer,
#endif
#if CONFIG_SGA_DEMUXER
    &ff_sga_demuxer,
#endif
#if CONFIG_SHORTEN_DEMUXER
    &ff_shorten_demuxer,
#endif
#if CONFIG_SIFF_DEMUXER
    &ff_siff_demuxer,
#endif
#if CONFIG_SIMBIOSIS_IMX_DEMUXER
    &ff_simbiosis_imx_demuxer,
#endif
#if CONFIG_SLN_DEMUXER
    &ff_sln_demuxer,
#endif
#if CONFIG_SMACKER_DEMUXER
    &ff_smacker_demuxer,
#endif
#if CONFIG_SMJPEG_DEMUXER
    &ff_smjpeg_demuxer,
#endif
#if CONFIG_SMUSH_DEMUXER
    &ff_smush_demuxer,
#endif
#if CONFIG_SOL_DEMUXER
    &ff_sol_demuxer,
#endif
#if CONFIG_SOX_DEMUXER
    &ff_sox_demuxer,
#endif
#if CONFIG_SPDIF_DEMUXER
    &ff_spdif_demuxer,
#endif
#if CONFIG_SRT_DEMUXER
    &ff_srt_demuxer,
#endif
#if CONFIG_STR_DEMUXER
    &ff_str_demuxer,
#endif
#if CONFIG_STL_DEMUXER
    &ff_stl_demuxer,
#endif
#if CONFIG_SUBVIEWER1_DEMUXER
    &ff_subviewer1_demuxer,
#endif
#if CONFIG_SUBVIEWER_DEMUXER
    &ff_subviewer_demuxer,
#endif
#if CONFIG_SUP_DEMUXER
    &ff_sup_demuxer,
#endif
#if CONFIG_SVAG_DEMUXER
    &ff_svag_demuxer,
#endif
#if CONFIG_SVS_DEMUXER
    &ff_svs_demuxer,
#endif
#if CONFIG_SWF_DEMUXER
    &ff_swf_demuxer,
#endif
#if CONFIG_TAK_DEMUXER
    &ff_tak_demuxer,
#endif
#if CONFIG_TEDCAPTIONS_DEMUXER
    &ff_tedcaptions_demuxer,
#endif
#if CONFIG_THP_DEMUXER
    &ff_thp_demuxer,
#endif
#if CONFIG_THREEDOSTR_DEMUXER
    &ff_threedostr_demuxer,
#endif
#if CONFIG_TIERTEXSEQ_DEMUXER
    &ff_tiertexseq_demuxer,
#endif
#if CONFIG_TMV_DEMUXER
    &ff_tmv_demuxer,
#endif
#if CONFIG_TRUEHD_DEMUXER
    &ff_truehd_demuxer,
#endif
#if CONFIG_TTA_DEMUXER
    &ff_tta_demuxer,
#endif
#if CONFIG_TXD_DEMUXER
    &ff_txd_demuxer,
#endif
#if CONFIG_TTY_DEMUXER
    &ff_tty_demuxer,
#endif
#if CONFIG_TY_DEMUXER
    &ff_ty_demuxer,
#endif
#if CONFIG_USM_DEMUXER
    &ff_usm_demuxer,
#endif
#if CONFIG_V210_DEMUXER
    &ff_v210_demuxer,
#endif
#if CONFIG_V210X_DEMUXER
    &ff_v210x_demuxer,
#endif
#if CONFIG_VAG_DEMUXER
    &ff_vag_demuxer,
#endif
#if CONFIG_VC1_DEMUXER
    &ff_vc1_demuxer,
#endif
#if CONFIG_VC1T_DEMUXER
    &ff_vc1t_demuxer,
#endif
#if CONFIG_VIVIDAS_DEMUXER
    &ff_vividas_demuxer,
#endif
#if CONFIG_VIVO_DEMUXER
    &ff_vivo_demuxer,
#endif
#if CONFIG_VMD_DEMUXER
    &ff_vmd_demuxer,
#endif
#if CONFIG_VOBSUB_DEMUXER
    &ff_vobsub_demuxer,
#endif
#if CONFIG_VOC_DEMUXER
    &ff_voc_demuxer,
#endif
#if CONFIG_VPK_DEMUXER
    &ff_vpk_demuxer,
#endif
#if CONFIG_VPLAYER_DEMUXER
    &ff_vplayer_demuxer,
#endif
#if CONFIG_VQF_DEMUXER
    &ff_vqf_demuxer,
#endif
#if CONFIG_VVC_DEMUXER
    &ff_vvc_demuxer,
#endif
#if CONFIG_W64_DEMUXER
    &ff_w64_demuxer,
#endif
#if CONFIG_WADY_DEMUXER
    &ff_wady_demuxer,
#endif
#if CONFIG_WAVARC_DEMUXER
    &ff_wavarc_demuxer,
#endif
#if CONFIG_WAV_DEMUXER
    &ff_wav_demuxer,
#endif
#if CONFIG_WC3_DEMUXER
    &ff_wc3_demuxer,
#endif
#if CONFIG_WEBM_DASH_MANIFEST_DEMUXER
    &ff_webm_dash_manifest_demuxer,
#endif
#if CONFIG_WEBP_ANIM_DEMUXER
    &ff_webp_anim_demuxer,
#endif
#if CONFIG_WEBVTT_DEMUXER
    &ff_webvtt_demuxer,
#endif
#if CONFIG_WSAUD_DEMUXER
    &ff_wsaud_demuxer,
#endif
#if CONFIG_WSD_DEMUXER
    &ff_wsd_demuxer,
#endif
#if CONFIG_WSVQA_DEMUXER
    &ff_wsvqa_demuxer,
#endif
#if CONFIG_WTV_DEMUXER
    &ff_wtv_demuxer,
#endif
#if CONFIG_WVE_DEMUXER
    &ff_wve_demuxer,
#endif
#if CONFIG_WV_DEMUXER
    &ff_wv_demuxer,
#endif
#if CONFIG_XA_DEMUXER
    &ff_xa_demuxer,
#endif
#if CONFIG_XBIN_DEMUXER
    &ff_xbin_demuxer,
#endif
#if CONFIG_XMD_DEMUXER
    &ff_xmd_demuxer,
#endif
#if CONFIG_XMV_DEMUXER
    &ff_xmv_demuxer,
#endif
#if CONFIG_XVAG_DEMUXER
    &ff_xvag_demuxer,
#endif
#if CONFIG_XWMA_DEMUXER
    &ff_xwma_demuxer,
#endif
#if CONFIG_YOP_DEMUXER
    &ff_yop_demuxer,
#endif
#if CONFIG_YUV4MPEGPIPE_DEMUXER
    &ff_yuv4mpegpipe_demuxer,
#endif
#if CONFIG_IMAGE_BMP_PIPE_DEMUXER
    &ff_image_bmp_pipe_demuxer,
#endif
#if CONFIG_IMAGE_CRI_PIPE_DEMUXER
    &ff_image_cri_pipe_demuxer,
#endif
#if CONFIG_IMAGE_DDS_PIPE_DEMUXER
    &ff_image_dds_pipe_demuxer,
#endif
#if CONFIG_IMAGE_DPX_PIPE_DEMUXER
    &ff_image_dpx_pipe_demuxer,
#endif
#if CONFIG_IMAGE_EXR_PIPE_DEMUXER
    &ff_image_exr_pipe_demuxer,
#endif
#if CONFIG_IMAGE_GEM_PIPE_DEMUXER
    &ff_image_gem_pipe_demuxer,
#endif
#if CONFIG_IMAGE_GIF_PIPE_DEMUXER
    &ff_image_gif_pipe_demuxer,
#endif
#if CONFIG_IMAGE_HDR_PIPE_DEMUXER
    &ff_image_hdr_pipe_demuxer,
#endif
#if CONFIG_IMAGE_J2K_PIPE_DEMUXER
    &ff_image_j2k_pipe_demuxer,
#endif
#if CONFIG_IMAGE_JPEG_PIPE_DEMUXER
    &ff_image_jpeg_pipe_demuxer,
#endif
#if CONFIG_IMAGE_JPEGLS_PIPE_DEMUXER
    &ff_image_jpegls_pipe_demuxer,
#endif
#if CONFIG_IMAGE_JPEGXL_PIPE_DEMUXER
    &ff_image_jpegxl_pipe_demuxer,
#endif
#if CONFIG_IMAGE_JPEGXS_PIPE_DEMUXER
    &ff_image_jpegxs_pipe_demuxer,
#endif
#if CONFIG_IMAGE_PAM_PIPE_DEMUXER
    &ff_image_pam_pipe_demuxer,
#endif
#if CONFIG_IMAGE_PBM_PIPE_DEMUXER
    &ff_image_pbm_pipe_demuxer,
#endif
#if CONFIG_IMAGE_PCX_PIPE_DEMUXER
    &ff_image_pcx_pipe_demuxer,
#endif
#if CONFIG_IMAGE_PFM_PIPE_DEMUXER
    &ff_image_pfm_pipe_demuxer,
#endif
#if CONFIG_IMAGE_PGMYUV_PIPE_DEMUXER
    &ff_image_pgmyuv_pipe_demuxer,
#endif
#if CONFIG_IMAGE_PGM_PIPE_DEMUXER
    &ff_image_pgm_pipe_demuxer,
#endif
#if CONFIG_IMAGE_PGX_PIPE_DEMUXER
    &ff_image_pgx_pipe_demuxer,
#endif
#if CONFIG_IMAGE_PHM_PIPE_DEMUXER
    &ff_image_phm_pipe_demuxer,
#endif
#if CONFIG_IMAGE_PHOTOCD_PIPE_DEMUXER
    &ff_image_photocd_pipe_demuxer,
#endif
#if CONFIG_IMAGE_PICTOR_PIPE_DEMUXER
    &ff_image_pictor_pipe_demuxer,
#endif
#if CONFIG_IMAGE_PNG_PIPE_DEMUXER
    &ff_image_png_pipe_demuxer,
#endif
#if CONFIG_IMAGE_PPM_PIPE_DEMUXER
    &ff_image_ppm_pipe_demuxer,
#endif
#if CONFIG_IMAGE_PSD_PIPE_DEMUXER
    &ff_image_psd_pipe_demuxer,
#endif
#if CONFIG_IMAGE_QDRAW_PIPE_DEMUXER
    &ff_image_qdraw_pipe_demuxer,
#endif
#if CONFIG_IMAGE_QOI_PIPE_DEMUXER
    &ff_image_qoi_pipe_demuxer,
#endif
#if CONFIG_IMAGE_RW2_PIPE_DEMUXER
    &ff_image_rw2_pipe_demuxer,
#endif
#if CONFIG_IMAGE_SGI_PIPE_DEMUXER
    &ff_image_sgi_pipe_demuxer,
#endif
#if CONFIG_IMAGE_SVG_PIPE_DEMUXER
    &ff_image_svg_pipe_demuxer,
#endif
#if CONFIG_IMAGE_SUNRAST_PIPE_DEMUXER
    &ff_image_sunrast_pipe_demuxer,
#endif
#if CONFIG_IMAGE_TIFF_PIPE_DEMUXER
    &ff_image_tiff_pipe_demuxer,
#endif
#if CONFIG_IMAGE_VBN_PIPE_DEMUXER
    &ff_image_vbn_pipe_demuxer,
#endif
#if CONFIG_IMAGE_WEBP_PIPE_DEMUXER
    &ff_image_webp_pipe_demuxer,
#endif
#if CONFIG_IMAGE_XBM_PIPE_DEMUXER
    &ff_image_xbm_pipe_demuxer,
#endif
#if CONFIG_IMAGE_XPM_PIPE_DEMUXER
    &ff_image_xpm_pipe_demuxer,
#endif
#if CONFIG_IMAGE_XWD_PIPE_DEMUXER
    &ff_image_xwd_pipe_demuxer,
#endif
    NULL };
