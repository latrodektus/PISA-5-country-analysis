# Phase-2 Case 1 (Australia) -- BH-FDR adjusted exposure family
Generated: 2026-08-06

q = Benjamini-Hochberg FDR within each family. Survives = q < 0.05.

## tech exposures (full model)
- game_collab_online_freq_z_imp: OR 1.34, p=3.15e-15, q=1.58e-14  [survives]
- game_online_social_freq_z_imp: OR 0.89, p=0.000472, q=0.00118  [survives]
- social_comm_z: OR 0.95, p=0.24, q=0.399  [ns under FDR]
- game_one_player_freq_z_imp: OR 1.02, p=0.509, q=0.636  [ns under FDR]
- total_digital_z: OR 1.02, p=0.663, q=0.663  [ns under FDR]

## tech x gender interactions
- genderMale:total_digital_z: OR 1.24, p=0.0447, q=0.223  [ns under FDR]
- genderMale:game_one_player_freq_z_imp: OR 0.91, p=0.19, q=0.326  [ns under FDR]
- genderMale:social_comm_z: OR 0.89, p=0.196, q=0.326  [ns under FDR]
- genderMale:game_collab_online_freq_z_imp: OR 1.09, p=0.457, q=0.572  [ns under FDR]
- genderMale:game_online_social_freq_z_imp: OR 1.00, p=0.987, q=0.987  [ns under FDR]

## tech exposures within Female
- game_collab_online_freq_z_imp: OR 1.24, p=0.0366, q=0.183  [ns under FDR]
- game_online_social_freq_z_imp: OR 0.87, p=0.0999, q=0.195  [ns under FDR]
- total_digital_z: OR 0.86, p=0.117, q=0.195  [ns under FDR]
- game_one_player_freq_z_imp: OR 1.10, p=0.17, q=0.212  [ns under FDR]
- social_comm_z: OR 1.05, p=0.519, q=0.519  [ns under FDR]

## tech exposures within Male
- game_collab_online_freq_z_imp: OR 1.35, p=4.08e-12, q=2.04e-11  [survives]
- game_online_social_freq_z_imp: OR 0.90, p=0.00316, q=0.00791  [survives]
- total_digital_z: OR 1.11, p=0.0773, q=0.113  [ns under FDR]
- social_comm_z: OR 0.91, p=0.0905, q=0.113  [ns under FDR]
- game_one_player_freq_z_imp: OR 1.00, p=0.93, q=0.93  [ns under FDR]

