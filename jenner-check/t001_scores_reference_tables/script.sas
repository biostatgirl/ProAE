/* Statements below are taken unchanged from SAS/Scoring/PROCTCAE_scores.sas (lines 170-488, 572-660, 976-1004): the PRO-CTCAE item reference table,
   the composite-grade lookup, the text-to-score informats and the composite item mapping. */
	 data ____proctcae_vars;
		 length fmt_name $9 name $16 short_label $50;
		 fmt_name='sev_5_fmt' ;name='PROCTCAE_1A_SCL' ;short_label='Dry Mouth Severity' ; output;
		 fmt_name='sev_5_fmt' ;name='PROCTCAE_2A_SCL' ;short_label='Difficulty Swallowing Severity' ; output;
		 fmt_name='sev_5_fmt' ;name='PROCTCAE_3A_SCL' ;short_label='Mouth or Throat Sores Severity' ; output;
		 fmt_name='int_5_fmt' ;name='PROCTCAE_3B_SCL' ;short_label='Mouth or Throat Sores Interference' ; output;
		 fmt_name='sev_5_fmt' ;name='PROCTCAE_4A_SCL' ;short_label='Skin Cracking at Corners of Mouth Severity' ; output;
		 fmt_name='yn_2_fmt' ;name='PROCTCAE_5A_IND' ;short_label='Voice Changes Presence' ; output;
		 fmt_name='sev_5_fmt' ;name='PROCTCAE_6A_SCL' ;short_label='Hoarse Voice Severity' ; output;
		 fmt_name='sev_5_fmt' ;name='PROCTCAE_7A_SCL' ;short_label='Problems Tasting Severity' ; output;
		 fmt_name='sev_5_fmt' ;name='PROCTCAE_8A_SCL' ;short_label='Decreased Appetite Severity' ; output;
		 fmt_name='int_5_fmt' ;name='PROCTCAE_8B_SCL' ;short_label='Decreased Appetite Interference' ; output;
		 fmt_name='frq_5_fmt' ;name='PROCTCAE_9A_SCL' ;short_label='Nausea Frequency' ; output;
		 fmt_name='sev_5_fmt' ;name='PROCTCAE_9B_SCL' ;short_label='Nausea Severity' ; output;
		 fmt_name='frq_5_fmt' ;name='PROCTCAE_10A_SCL' ;short_label='Vomiting Frequency' ; output;
		 fmt_name='sev_5_fmt' ;name='PROCTCAE_10B_SCL' ;short_label='Vomiting Severity' ; output;
		 fmt_name='frq_5_fmt' ;name='PROCTCAE_11A_SCL' ;short_label='Heartburn Frequency' ; output;
		 fmt_name='sev_5_fmt' ;name='PROCTCAE_11B_SCL' ;short_label='Heartburn Severity' ; output;
		 fmt_name='yn_2_fmt' ;name='PROCTCAE_12A_IND' ;short_label='Increased Flatulence Presence' ; output;
		 fmt_name='frq_5_fmt' ;name='PROCTCAE_13A_SCL' ;short_label='Bloating of Abdomen Frequency' ; output;
		 fmt_name='sev_5_fmt' ;name='PROCTCAE_13B_SCL' ;short_label='Bloating of Abdomen Severity' ; output;
		 fmt_name='frq_5_fmt' ;name='PROCTCAE_14A_SCL' ;short_label='Hiccups Frequency' ; output;
		 fmt_name='sev_5_fmt' ;name='PROCTCAE_14B_SCL' ;short_label='Hiccups Severity' ; output;
		 fmt_name='sev_5_fmt' ;name='PROCTCAE_15A_SCL' ;short_label='Constipation Severity' ; output;
		 fmt_name='frq_5_fmt' ;name='PROCTCAE_16A_SCL' ;short_label='Diarrhea Frequency' ; output;
		 fmt_name='frq_5_fmt' ;name='PROCTCAE_17A_SCL' ;short_label='Pain in Abdomen Frequency' ; output;
		 fmt_name='sev_5_fmt' ;name='PROCTCAE_17B_SCL' ;short_label='Pain in Abdomen Severity' ; output;
		 fmt_name='int_5_fmt' ;name='PROCTCAE_17C_SCL' ;short_label='Pain in Abdomen Interference' ; output;
		 fmt_name='frq_5_fmt' ;name='PROCTCAE_18A_SCL' ;short_label='Loss of Bowel Control Frequency' ; output;
		 fmt_name='int_5_fmt' ;name='PROCTCAE_18B_SCL' ;short_label='Loss of Bowel Control Interference' ; output;
		 fmt_name='sev_5_fmt' ;name='PROCTCAE_19A_SCL' ;short_label='Shortness of Breath Severity' ; output;
		 fmt_name='int_5_fmt' ;name='PROCTCAE_19B_SCL' ;short_label='Shortness of Breath Interference' ; output;
		 fmt_name='sev_5_fmt' ;name='PROCTCAE_20A_SCL' ;short_label='Cough Severity' ; output;
		 fmt_name='int_5_fmt' ;name='PROCTCAE_20B_SCL' ;short_label='Cough Interference' ; output;
		 fmt_name='sev_5_fmt' ;name='PROCTCAE_21A_SCL' ;short_label='Wheezing Severity' ; output;
		 fmt_name='frq_5_fmt' ;name='PROCTCAE_22A_SCL' ;short_label='Arm or Leg Swelling Frequency' ; output;
		 fmt_name='sev_5_fmt' ;name='PROCTCAE_22B_SCL' ;short_label='Arm or Leg Swelling Severity' ; output;
		 fmt_name='int_5_fmt' ;name='PROCTCAE_22C_SCL' ;short_label='Arm or Leg Swelling Interference' ; output;
		 fmt_name='frq_5_fmt' ;name='PROCTCAE_23A_SCL' ;short_label='Pounding/Racing Heartbeat Frequency' ; output;
		 fmt_name='sev_5_fmt' ;name='PROCTCAE_23B_SCL' ;short_label='Pounding/Racing Heartbeat Severity' ; output;
		 fmt_name='yn_2_fmt' ;name='PROCTCAE_24A_IND' ;short_label='Rash Presence' ; output;
		 fmt_name='sev_5_fmt' ;name='PROCTCAE_25A_SCL' ;short_label='Dry Skin Severity' ; output;
		 fmt_name='sev_5_fmt' ;name='PROCTCAE_26A_SCL' ;short_label='Acne/Pimples Severity' ; output;
		 fmt_name='int_5_fmt' ;name='PROCTCAE_27A_SCL' ;short_label='Hair Loss Amount' ; output;
		 fmt_name='sev_5_fmt' ;name='PROCTCAE_28A_SCL' ;short_label='Itchy Skin Severity' ; output;
		 fmt_name='yn_2_fmt' ;name='PROCTCAE_29A_IND' ;short_label='Hives Presence' ; output;
		 fmt_name='sev_5_fmt' ;name='PROCTCAE_30A_SCL' ;short_label='Hand-Foot Syndrome Severity' ; output;
		 fmt_name='yn_2_fmt' ;name='PROCTCAE_31A_IND' ;short_label='Nail Loss Presence' ; output;
		 fmt_name='yn_2_fmt' ;name='PROCTCAE_32A_IND' ;short_label='Nail Ridges/Bumps Presence' ; output;
		 fmt_name='yn_2_fmt' ;name='PROCTCAE_33A_IND' ;short_label='Nail Color Change Presence' ; output;
		 fmt_name='yn_2_fmt' ;name='PROCTCAE_34A_IND' ;short_label='Sunlight Skin Sensitivity Presence' ; output;
		 fmt_name='yn_2_fmt' ;name='PROCTCAE_35A_IND' ;short_label='Bed Sores Presence' ; output;
		 fmt_name='sev_6_fmt' ;name='PROCTCAE_36A_SCL' ;short_label='Radiation Burns Severity' ; output;
		 fmt_name='yn_2_fmt' ;name='PROCTCAE_37A_IND' ;short_label='Darkening of Skin Presence' ; output;
		 fmt_name='yn_2_fmt' ;name='PROCTCAE_38A_IND' ;short_label='Stretch Marks Presence' ; output;
		 fmt_name='sev_5_fmt' ;name='PROCTCAE_39A_SCL' ;short_label='Numbness/Tingling in Hands/Feet Severity' ; output;
		 fmt_name='int_5_fmt' ;name='PROCTCAE_39B_SCL' ;short_label='Numbness/Tingling in Hands/Feet Interference' ; output;
		 fmt_name='sev_5_fmt' ;name='PROCTCAE_40A_SCL' ;short_label='Dizziness Severity' ; output;
		 fmt_name='int_5_fmt' ;name='PROCTCAE_40B_SCL' ;short_label='Dizziness Interference' ; output;
		 fmt_name='sev_5_fmt' ;name='PROCTCAE_41A_SCL' ;short_label='Blurry Vision Severity' ; output;
		 fmt_name='int_5_fmt' ;name='PROCTCAE_41B_SCL' ;short_label='Blurry Vision Intererence' ; output;
		 fmt_name='yn_2_fmt' ;name='PROCTCAE_42A_IND' ;short_label='Flashing Lights in Eyes Presence' ; output;
		 fmt_name='yn_2_fmt' ;name='PROCTCAE_43A_IND' ;short_label='Eye Floaters Presence' ; output;
		 fmt_name='sev_5_fmt' ;name='PROCTCAE_44A_SCL' ;short_label='Watery Eyes Severity' ; output;
		 fmt_name='int_5_fmt' ;name='PROCTCAE_44B_SCL' ;short_label='Watery Eyes Interference' ; output;
		 fmt_name='sev_5_fmt' ;name='PROCTCAE_45A_SCL' ;short_label='Ringing in Ears Severity' ; output;
		 fmt_name='sev_5_fmt' ;name='PROCTCAE_46A_SCL' ;short_label='Concentration Problems Severity' ; output;
		 fmt_name='int_5_fmt' ;name='PROCTCAE_46B_SCL' ;short_label='Concentration Problems Interference' ; output;
		 fmt_name='sev_5_fmt' ;name='PROCTCAE_47A_SCL' ;short_label='Memory Problems Severity' ; output;
		 fmt_name='int_5_fmt' ;name='PROCTCAE_47B_SCL' ;short_label='Memory Problems Interference' ; output;
		 fmt_name='frq_5_fmt' ;name='PROCTCAE_48A_SCL' ;short_label='Pain Frequency' ; output;
		 fmt_name='sev_5_fmt' ;name='PROCTCAE_48B_SCL' ;short_label='Pain Severity' ; output;
		 fmt_name='int_5_fmt' ;name='PROCTCAE_48C_SCL' ;short_label='Pain Interference' ; output;
		 fmt_name='frq_5_fmt' ;name='PROCTCAE_49A_SCL' ;short_label='Headache Frequency' ; output;
		 fmt_name='sev_5_fmt' ;name='PROCTCAE_49B_SCL' ;short_label='Headache Severity' ; output;
		 fmt_name='int_5_fmt' ;name='PROCTCAE_49C_SCL' ;short_label='Headache Interference' ; output;
		 fmt_name='frq_5_fmt' ;name='PROCTCAE_50A_SCL' ;short_label='Aching Muscles Frequency' ; output;
		 fmt_name='sev_5_fmt' ;name='PROCTCAE_50B_SCL' ;short_label='Aching Muscles Severity' ; output;
		 fmt_name='int_5_fmt' ;name='PROCTCAE_50C_SCL' ;short_label='Aching Muscles Interference' ; output;
		 fmt_name='frq_5_fmt' ;name='PROCTCAE_51A_SCL' ;short_label='Aching Joints Frequency' ; output;
		 fmt_name='sev_5_fmt' ;name='PROCTCAE_51B_SCL' ;short_label='Aching Joints Severity' ; output;
		 fmt_name='int_5_fmt' ;name='PROCTCAE_51C_SCL' ;short_label='Aching Joints Interference' ; output;
		 fmt_name='sev_5_fmt' ;name='PROCTCAE_52A_SCL' ;short_label='Insomnia Severity' ; output;
		 fmt_name='int_5_fmt' ;name='PROCTCAE_52B_SCL' ;short_label='Insomnia Interference' ; output;
		 fmt_name='sev_5_fmt' ;name='PROCTCAE_53A_SCL' ;short_label='Fatigue Severity' ; output;
		 fmt_name='int_5_fmt' ;name='PROCTCAE_53B_SCL' ;short_label='Fatigue Interference' ; output;
		 fmt_name='frq_5_fmt' ;name='PROCTCAE_54A_SCL' ;short_label='Anxiety Frequency' ; output;
		 fmt_name='sev_5_fmt' ;name='PROCTCAE_54B_SCL' ;short_label='Anxiety Severity' ; output;
		 fmt_name='int_5_fmt' ;name='PROCTCAE_54C_SCL' ;short_label='Anxiety Interference' ; output;
		 fmt_name='frq_5_fmt' ;name='PROCTCAE_55A_SCL' ;short_label='Nothing Could Cheer You Up Frequency' ; output;
		 fmt_name='sev_5_fmt' ;name='PROCTCAE_55B_SCL' ;short_label='Nothing Could Cheer You Up Severity' ; output;
		 fmt_name='int_5_fmt' ;name='PROCTCAE_55C_SCL' ;short_label='Nothing Could Cheer You Up Interference' ; output;
		 fmt_name='frq_5_fmt' ;name='PROCTCAE_56A_SCL' ;short_label='Sad/Unhappy Feelings Frequency' ; output;
		 fmt_name='sev_5_fmt' ;name='PROCTCAE_56B_SCL' ;short_label='Sad/Unhappy Feelings Severity' ; output;
		 fmt_name='int_5_fmt' ;name='PROCTCAE_56C_SCL' ;short_label='Sad/Unhappy Feelings Interference' ; output;
		 fmt_name='yn_3_fmt' ;name='PROCTCAE_57A_IND' ;short_label='Irregular Periods Presence' ; output;
		 fmt_name='yn_3_fmt' ;name='PROCTCAE_58A_IND' ;short_label='Missed Periods Presence' ; output;
		 fmt_name='int_5_fmt' ;name='PROCTCAE_59A_SCL' ;short_label='Unusual Vaginal Discharge Interference' ; output;
		 fmt_name='sev_5_fmt' ;name='PROCTCAE_60A_SCL' ;short_label='Vaginal Dryness Severity' ; output;
		 fmt_name='sev_5_fmt' ;name='PROCTCAE_61A_SCL' ;short_label='Pain/Burning with Urination Severity' ; output;
		 fmt_name='frq_5_fmt' ;name='PROCTCAE_62A_SCL' ;short_label='Urinary Urgency Frequency' ; output;
		 fmt_name='int_5_fmt' ;name='PROCTCAE_62B_SCL' ;short_label='Urinary Urgency Interference' ; output;
		 fmt_name='frq_5_fmt' ;name='PROCTCAE_63A_SCL' ;short_label='Frequent Urination Frequency' ; output;
		 fmt_name='int_5_fmt' ;name='PROCTCAE_63B_SCL' ;short_label='Frequent Urination Interference' ; output;
		 fmt_name='yn_2_fmt' ;name='PROCTCAE_64A_IND' ;short_label='Urine Color Change Presence' ; output;
		 fmt_name='frq_5_fmt' ;name='PROCTCAE_65A_SCL' ;short_label='Loss of Urine Control Frequency' ; output;
		 fmt_name='int_5_fmt' ;name='PROCTCAE_65B_SCL' ;short_label='Loss of Urine Control Interference' ; output;
		 fmt_name='sev_7_fmt' ;name='PROCTCAE_66A_SCL' ;short_label='Erection Difficulty Severity' ; output;
		 fmt_name='frq_7_fmt' ;name='PROCTCAE_67A_SCL' ;short_label='Ejaculation Problems Frequency' ; output;
		 fmt_name='sev_7_fmt' ;name='PROCTCAE_68A_SCL' ;short_label='Decreased Sexual Interest Severity' ; output;
		 fmt_name='yn_4_fmt' ;name='PROCTCAE_69A_IND' ;short_label='Delayed Orgasm Presence' ; output;
		 fmt_name='yn_4_fmt' ;name='PROCTCAE_70A_IND' ;short_label='Unable to Orgasm Presence' ; output;
		 fmt_name='sev_7_fmt' ;name='PROCTCAE_71A_SCL' ;short_label='Pain During Vaginal Sex Severity' ; output;
		 fmt_name='sev_5_fmt' ;name='PROCTCAE_72A_SCL' ;short_label='Breast Enlargement/Tenderness Severity' ; output;
		 fmt_name='yn_2_fmt' ;name='PROCTCAE_73A_IND' ;short_label='Bruising Presence' ; output;
		 fmt_name='frq_5_fmt' ;name='PROCTCAE_74A_SCL' ;short_label='Chills Frequency' ; output;
		 fmt_name='sev_5_fmt' ;name='PROCTCAE_74B_SCL' ;short_label='Chills Severity' ; output;
		 fmt_name='frq_5_fmt' ;name='PROCTCAE_75A_SCL' ;short_label='Excessive Sweating Frequency' ; output;
		 fmt_name='sev_5_fmt' ;name='PROCTCAE_75B_SCL' ;short_label='Excessive Sweating Severity' ; output;
		 fmt_name='yn_2_fmt' ;name='PROCTCAE_76A_IND' ;short_label='Sweating Decrease Presence' ; output;
		 fmt_name='frq_5_fmt' ;name='PROCTCAE_77A_SCL' ;short_label='Hot Flashes Frequency' ; output;
		 fmt_name='sev_5_fmt' ;name='PROCTCAE_77B_SCL' ;short_label='Hot Flashes Severity' ; output;
		 fmt_name='frq_5_fmt' ;name='PROCTCAE_78A_SCL' ;short_label='Nosebleeds Frequency' ; output;
		 fmt_name='sev_5_fmt' ;name='PROCTCAE_78B_SCL' ;short_label='Nosebleeds Severity' ; output;
		 fmt_name='yn_3_fmt' ;name='PROCTCAE_79A_IND' ;short_label='Injection Site Reaction Presence' ; output;
		 fmt_name='sev_5_fmt' ;name='PROCTCAE_80A_SCL' ;short_label='Body Odor Severity' ; output;
	 run;
	 data ____comp_tab;
		 length comp $1 frq $1 int $1 sev $1;
		 comp='0' ;frq='0' ;int='0' ;sev='0' ; output;
		 comp='0' ;frq='1' ;int='0' ;sev='0' ; output;
		 comp='1' ;frq='1' ;int='1' ;sev='0' ; output;
		 comp='1' ;frq='1' ;int='2' ;sev='0' ; output;
		 comp='2' ;frq='1' ;int='3' ;sev='0' ; output;
		 comp='2' ;frq='1' ;int='4' ;sev='0' ; output;
		 comp='1' ;frq='1' ;int='0' ;sev='1' ; output;
		 comp='1' ;frq='1' ;int='1' ;sev='1' ; output;
		 comp='1' ;frq='1' ;int='2' ;sev='1' ; output;
		 comp='2' ;frq='1' ;int='3' ;sev='1' ; output;
		 comp='2' ;frq='1' ;int='4' ;sev='1' ; output;
		 comp='1' ;frq='1' ;int='0' ;sev='2' ; output;
		 comp='2' ;frq='1' ;int='1' ;sev='2' ; output;
		 comp='2' ;frq='1' ;int='2' ;sev='2' ; output;
		 comp='2' ;frq='1' ;int='3' ;sev='2' ; output;
		 comp='3' ;frq='1' ;int='4' ;sev='2' ; output;
		 comp='2' ;frq='1' ;int='0' ;sev='3' ; output;
		 comp='2' ;frq='1' ;int='1' ;sev='3' ; output;
		 comp='2' ;frq='1' ;int='2' ;sev='3' ; output;
		 comp='3' ;frq='1' ;int='3' ;sev='3' ; output;
		 comp='3' ;frq='1' ;int='4' ;sev='3' ; output;
		 comp='2' ;frq='1' ;int='0' ;sev='4' ; output;
		 comp='2' ;frq='1' ;int='1' ;sev='4' ; output;
		 comp='3' ;frq='1' ;int='2' ;sev='4' ; output;
		 comp='3' ;frq='1' ;int='3' ;sev='4' ; output;
		 comp='3' ;frq='1' ;int='4' ;sev='4' ; output;
		 comp='0' ;frq='2' ;int='0' ;sev='0' ; output;
		 comp='1' ;frq='2' ;int='1' ;sev='0' ; output;
		 comp='1' ;frq='2' ;int='2' ;sev='0' ; output;
		 comp='2' ;frq='2' ;int='3' ;sev='0' ; output;
		 comp='2' ;frq='2' ;int='4' ;sev='0' ; output;
		 comp='1' ;frq='2' ;int='0' ;sev='1' ; output;
		 comp='1' ;frq='2' ;int='1' ;sev='1' ; output;
		 comp='1' ;frq='2' ;int='2' ;sev='1' ; output;
		 comp='2' ;frq='2' ;int='3' ;sev='1' ; output;
		 comp='2' ;frq='2' ;int='4' ;sev='1' ; output;
		 comp='2' ;frq='2' ;int='0' ;sev='2' ; output;
		 comp='2' ;frq='2' ;int='1' ;sev='2' ; output;
		 comp='2' ;frq='2' ;int='2' ;sev='2' ; output;
		 comp='3' ;frq='2' ;int='3' ;sev='2' ; output;
		 comp='3' ;frq='2' ;int='4' ;sev='2' ; output;
		 comp='2' ;frq='2' ;int='0' ;sev='3' ; output;
		 comp='2' ;frq='2' ;int='1' ;sev='3' ; output;
		 comp='2' ;frq='2' ;int='2' ;sev='3' ; output;
		 comp='3' ;frq='2' ;int='3' ;sev='3' ; output;
		 comp='3' ;frq='2' ;int='4' ;sev='3' ; output;
		 comp='2' ;frq='2' ;int='0' ;sev='4' ; output;
		 comp='2' ;frq='2' ;int='1' ;sev='4' ; output;
		 comp='3' ;frq='2' ;int='2' ;sev='4' ; output;
		 comp='3' ;frq='2' ;int='3' ;sev='4' ; output;
		 comp='3' ;frq='2' ;int='4' ;sev='4' ; output;
		 comp='1' ;frq='3' ;int='0' ;sev='0' ; output;
		 comp='1' ;frq='3' ;int='1' ;sev='0' ; output;
		 comp='1' ;frq='3' ;int='2' ;sev='0' ; output;
		 comp='2' ;frq='3' ;int='3' ;sev='0' ; output;
		 comp='2' ;frq='3' ;int='4' ;sev='0' ; output;
		 comp='1' ;frq='3' ;int='0' ;sev='1' ; output;
		 comp='1' ;frq='3' ;int='1' ;sev='1' ; output;
		 comp='1' ;frq='3' ;int='2' ;sev='1' ; output;
		 comp='2' ;frq='3' ;int='3' ;sev='1' ; output;
		 comp='2' ;frq='3' ;int='4' ;sev='1' ; output;
		 comp='2' ;frq='3' ;int='0' ;sev='2' ; output;
		 comp='2' ;frq='3' ;int='1' ;sev='2' ; output;
		 comp='2' ;frq='3' ;int='2' ;sev='2' ; output;
		 comp='3' ;frq='3' ;int='3' ;sev='2' ; output;
		 comp='3' ;frq='3' ;int='4' ;sev='2' ; output;
		 comp='2' ;frq='3' ;int='0' ;sev='3' ; output;
		 comp='2' ;frq='3' ;int='1' ;sev='3' ; output;
		 comp='3' ;frq='3' ;int='2' ;sev='3' ; output;
		 comp='3' ;frq='3' ;int='3' ;sev='3' ; output;
		 comp='3' ;frq='3' ;int='4' ;sev='3' ; output;
		 comp='2' ;frq='3' ;int='0' ;sev='4' ; output;
		 comp='2' ;frq='3' ;int='1' ;sev='4' ; output;
		 comp='3' ;frq='3' ;int='2' ;sev='4' ; output;
		 comp='3' ;frq='3' ;int='3' ;sev='4' ; output;
		 comp='3' ;frq='3' ;int='4' ;sev='4' ; output;
		 comp='1' ;frq='4' ;int='0' ;sev='0' ; output;
		 comp='1' ;frq='4' ;int='1' ;sev='0' ; output;
		 comp='1' ;frq='4' ;int='2' ;sev='0' ; output;
		 comp='2' ;frq='4' ;int='3' ;sev='0' ; output;
		 comp='2' ;frq='4' ;int='4' ;sev='0' ; output;
		 comp='1' ;frq='4' ;int='0' ;sev='1' ; output;
		 comp='1' ;frq='4' ;int='1' ;sev='1' ; output;
		 comp='2' ;frq='4' ;int='2' ;sev='1' ; output;
		 comp='2' ;frq='4' ;int='3' ;sev='1' ; output;
		 comp='3' ;frq='4' ;int='4' ;sev='1' ; output;
		 comp='2' ;frq='4' ;int='0' ;sev='2' ; output;
		 comp='2' ;frq='4' ;int='1' ;sev='2' ; output;
		 comp='2' ;frq='4' ;int='2' ;sev='2' ; output;
		 comp='3' ;frq='4' ;int='3' ;sev='2' ; output;
		 comp='3' ;frq='4' ;int='4' ;sev='2' ; output;
		 comp='2' ;frq='4' ;int='0' ;sev='3' ; output;
		 comp='2' ;frq='4' ;int='1' ;sev='3' ; output;
		 comp='3' ;frq='4' ;int='2' ;sev='3' ; output;
		 comp='3' ;frq='4' ;int='3' ;sev='3' ; output;
		 comp='3' ;frq='4' ;int='4' ;sev='3' ; output;
		 comp='2' ;frq='4' ;int='0' ;sev='4' ; output;
		 comp='2' ;frq='4' ;int='1' ;sev='4' ; output;
		 comp='3' ;frq='4' ;int='2' ;sev='4' ; output;
		 comp='3' ;frq='4' ;int='3' ;sev='4' ; output;
		 comp='3' ;frq='4' ;int='4' ;sev='4' ; output;
		 comp='0' ;frq='0' ;int='' ;sev='0' ; output;
		 comp='1' ;frq='1' ;int='' ;sev='0' ; output;
		 comp='1' ;frq='1' ;int='' ;sev='1' ; output;
		 comp='1' ;frq='1' ;int='' ;sev='2' ; output;
		 comp='2' ;frq='1' ;int='' ;sev='3' ; output;
		 comp='2' ;frq='1' ;int='' ;sev='4' ; output;
		 comp='1' ;frq='2' ;int='' ;sev='0' ; output;
		 comp='1' ;frq='2' ;int='' ;sev='1' ; output;
		 comp='2' ;frq='2' ;int='' ;sev='2' ; output;
		 comp='2' ;frq='2' ;int='' ;sev='3' ; output;
		 comp='2' ;frq='2' ;int='' ;sev='4' ; output;
		 comp='1' ;frq='3' ;int='' ;sev='0' ; output;
		 comp='1' ;frq='3' ;int='' ;sev='1' ; output;
		 comp='2' ;frq='3' ;int='' ;sev='2' ; output;
		 comp='3' ;frq='3' ;int='' ;sev='3' ; output;
		 comp='3' ;frq='3' ;int='' ;sev='4' ; output;
		 comp='1' ;frq='4' ;int='' ;sev='0' ; output;
		 comp='1' ;frq='4' ;int='' ;sev='1' ; output;
		 comp='2' ;frq='4' ;int='' ;sev='2' ; output;
		 comp='3' ;frq='4' ;int='' ;sev='3' ; output;
		 comp='3' ;frq='4' ;int='' ;sev='4' ; output;
		 comp='0' ;frq='' ;int='0' ;sev='0' ; output;
		 comp='1' ;frq='' ;int='0' ;sev='1' ; output;
		 comp='1' ;frq='' ;int='1' ;sev='1' ; output;
		 comp='1' ;frq='' ;int='2' ;sev='1' ; output;
		 comp='2' ;frq='' ;int='3' ;sev='1' ; output;
		 comp='2' ;frq='' ;int='4' ;sev='1' ; output;
		 comp='1' ;frq='' ;int='0' ;sev='2' ; output;
		 comp='1' ;frq='' ;int='1' ;sev='2' ; output;
		 comp='2' ;frq='' ;int='2' ;sev='2' ; output;
		 comp='2' ;frq='' ;int='3' ;sev='2' ; output;
		 comp='3' ;frq='' ;int='4' ;sev='2' ; output;
		 comp='1' ;frq='' ;int='0' ;sev='3' ; output;
		 comp='2' ;frq='' ;int='1' ;sev='3' ; output;
		 comp='2' ;frq='' ;int='2' ;sev='3' ; output;
		 comp='3' ;frq='' ;int='3' ;sev='3' ; output;
		 comp='3' ;frq='' ;int='4' ;sev='3' ; output;
		 comp='2' ;frq='' ;int='0' ;sev='4' ; output;
		 comp='2' ;frq='' ;int='1' ;sev='4' ; output;
		 comp='2' ;frq='' ;int='2' ;sev='4' ; output;
		 comp='3' ;frq='' ;int='3' ;sev='4' ; output;
		 comp='3' ;frq='' ;int='4' ;sev='4' ; output;
		 comp='0' ;frq='0' ;int='0' ;sev='' ; output;
		 comp='1' ;frq='1' ;int='0' ;sev='' ; output;
		 comp='1' ;frq='1' ;int='1' ;sev='' ; output;
		 comp='1' ;frq='1' ;int='2' ;sev='' ; output;
		 comp='2' ;frq='1' ;int='3' ;sev='' ; output;
		 comp='2' ;frq='1' ;int='4' ;sev='' ; output;
		 comp='1' ;frq='2' ;int='0' ;sev='' ; output;
		 comp='1' ;frq='2' ;int='1' ;sev='' ; output;
		 comp='1' ;frq='2' ;int='2' ;sev='' ; output;
		 comp='2' ;frq='2' ;int='3' ;sev='' ; output;
		 comp='2' ;frq='2' ;int='4' ;sev='' ; output;
		 comp='1' ;frq='3' ;int='0' ;sev='' ; output;
		 comp='1' ;frq='3' ;int='1' ;sev='' ; output;
		 comp='2' ;frq='3' ;int='2' ;sev='' ; output;
		 comp='3' ;frq='3' ;int='3' ;sev='' ; output;
		 comp='3' ;frq='3' ;int='4' ;sev='' ; output;
		 comp='1' ;frq='4' ;int='0' ;sev='' ; output;
		 comp='1' ;frq='4' ;int='1' ;sev='' ; output;
		 comp='2' ;frq='4' ;int='2' ;sev='' ; output;
		 comp='3' ;frq='4' ;int='3' ;sev='' ; output;
		 comp='3' ;frq='4' ;int='4' ;sev='' ; output;
		 comp='0' ;frq='0' ;int='' ;sev='' ; output;
		 comp='1' ;frq='1' ;int='' ;sev='' ; output;
		 comp='1' ;frq='2' ;int='' ;sev='' ; output;
		 comp='2' ;frq='3' ;int='' ;sev='' ; output;
		 comp='3' ;frq='4' ;int='' ;sev='' ; output;
		 comp='0' ;frq='' ;int='' ;sev='0' ; output;
		 comp='1' ;frq='' ;int='' ;sev='1' ; output;
		 comp='2' ;frq='' ;int='' ;sev='2' ; output;
		 comp='3' ;frq='' ;int='' ;sev='3' ; output;
		 comp='3' ;frq='' ;int='' ;sev='4' ; output;
		 comp='0' ;frq='' ;int='0' ;sev='' ; output;
		 comp='1' ;frq='' ;int='1' ;sev='' ; output;
		 comp='1' ;frq='' ;int='2' ;sev='' ; output;
		 comp='2' ;frq='' ;int='3' ;sev='' ; output;
		 comp='2' ;frq='' ;int='4' ;sev='' ; output;
	run;
	data ____map_ref0;
		 length fmt $100 qset $100 whr $100;
		 fmt='frq' ;qset='16 67' ;whr='frq ^="" and sev ="" and int =""' ; output;
		 fmt='sev' ;qset='1 2 4 6 7 15 21 25 26 28 30 36 45 60 61 66 68 71 72 80' ;whr='frq ="" and sev ^="" and int =""' ; output;
		 fmt='int' ;qset='27 59' ;whr='frq ="" and sev ="" and int ^=""' ; output;
		 fmt='frq sev' ;qset='9 10 11 13 14 23 74 75 77 78' ;whr='frq ^="" and sev ^="" and int =""' ; output;
		 fmt='frq int' ;qset='18 62 63 65' ;whr='frq ^="" and sev ="" and int ^=""' ; output;
		 fmt='sev int' ;qset='3 8 19 20 39 40 41 44 46 47 52 53' ;whr='frq ="" and sev ^="" and int ^=""' ; output;
		 fmt='frq sev int' ;qset='17 22 48 49 50 51 54 55 56' ;whr='frq ^="" and sev ^="" and int ^=""' ; output;
 	run;
	proc format;
		invalue int_5_fmt (upcase)
			'NOT AT ALL' = 0
			'A LITTLE BIT' = 1
			'SOMEWHAT' = 2
			'QUITE A BIT' = 3
			'VERY MUCH' = 4
			' ' = .
			other = 100;
		invalue sev_6_fmt (upcase)
			'NONE' = 0
			'MILD' = 1
			'MODERATE' = 2
			'SEVERE' = 3
			'VERY SEVERE' = 4
			'NOT APPLICABLE' = .
			' ' = .
			other = 100;;
		invalue sev_5_fmt (upcase)
			'NONE' = 0
			'MILD' = 1
			'MODERATE' = 2
			'SEVERE' = 3
			'VERY SEVERE' = 4
			' ' = .
			other = 100;;
		invalue sev_7_fmt (upcase)
			'NONE' = 0
			'MILD' = 1
			'MODERATE' = 2
			'SEVERE' = 3
			'VERY SEVERE' = 4
			'NOT SEXUALLY ACTIVE' = .
			'PREFER NOT TO ANSWER' = .
			' ' = .
			other = 100;;
		invalue frq_5_fmt (upcase)
			'NEVER' = 0
			'RARELY' = 1
			'OCCASIONALLY' = 2
			'FREQUENTLY' = 3
			'ALMOST CONSTANTLY' = 4
			' ' = .
			other = 100;;
		invalue frq_7_fmt (upcase)
			'NEVER' = 0
			'RARELY' = 1
			'OCCASIONALLY' = 2
			'FREQUENTLY' = 3
			'ALMOST CONSTANTLY' = 4
			'NOT SEXUALLY ACTIVE' = .
			'PREFER NOT TO ANSWER' = .
			' ' = .
			other = 100;;
		invalue yn_2_fmt (upcase)
			'YES' = 1
			'NO' = 0
			' ' = .
			other = 100;;
		invalue yn_3_fmt (upcase)
			'YES' = 1
			'NO' = 0
			'NOT APPLICABLE' = .
			' ' = .
			other = 100;;
		invalue yn_4_fmt (upcase)
			'YES' = 1
			'NO' = 0
			'NOT SEXUALLY ACTIVE' = .
			'PREFER NOT TO ANSWER' = .
			' ' = .
			other = 100;;
	run;
	data ____proctcae_comp_vars;
		set ____proctcae_vars;
		num = input(compress(name,,"kd"), best8.);
	run;
	data ____proctcae_comp_vars(keep=name comp_label);
		set ____proctcae_comp_vars (rename=(name=org_name));
		by num;
		if first.num;
		call scan(short_label, -1, pos, length);
		comp_label=substr(short_label, 1, pos-2);
		name = "PROCTCAE_"||strip(num)||"_COMP";
	run;
		data PROCTCAE_table;
			set ____proctcae_vars (drop=fmt_name);
		run;
		data ____conts0;
			set ____proctcae_vars;
			qnum = input(compress(name,, "kd"), best8.);
		run;
		data ____conts1;
			set ____conts0;
			length fmt_list $30;
			by qnum;
			retain fmt_list;
			if first.qnum then do;
				rank = 0;
				fmt_list = "";
			end;
			fmt_list = catx(" ", fmt_list, fmt_name);
			rank + 1; 
		run;
		proc sql noprint;
			create table ____conts2 as
			select *, max(rank) as item_nums
			from ____conts1
			group by qnum;
		quit;
		data ____map_ref;
			set ____map_ref0 end = last_rank;
			rank + 1;
			if last_rank then do;
				call symput("max_map", rank);
			end;
		run;

/* check: apply the informats and look at the reference tables */
data work.check;
	length text $20;
	input text & ;
	sev = input(upcase(strip(text)), sev_5_fmt.);
	frq = input(upcase(strip(text)), frq_5_fmt.);
	yn  = input(upcase(strip(text)), yn_2_fmt.);
	datalines;
None
Mild
Moderate
Severe
Very severe
Never
Occasionally
Almost constantly
Yes
No
;
run;
proc print data=work.check; run;
proc print data=work.PROCTCAE_table(obs=8); run;
proc print data=work.____proctcae_comp_vars(obs=10); run;
proc print data=work.____map_ref; run;
