for file in inputs/*.nii.gz; do
    subj_to_scan_affine=output/subject*/*$(basename ${file} .nii.gz)*0GenericAffine.mat
    echo $subj_to_scan_affine
    subj_to_scan_nlin=output/subject*/*$(basename ${file} .nii.gz)*1InverseWarp.nii.gz
    echo $subj_to_scan_nlin
    template_to_subject_affine=output/secondlevel/*$(basename $(dirname $subj_to_scan_affine))_template*0GenericAffine.mat
    echo $template_to_subject_affine
    template_to_subject_nlin=output/secondlevel/*$(basename $(dirname $subj_to_scan_nlin))_template*1InverseWarp.nii.gz
    echo $template_to_subject_nlin
    antsApplyTransforms -d 3 -i manual_mask.nii.gz  -t [ $subj_to_scan_affine ,1 ] -t $subj_to_scan_nlin \
        -t [ $template_to_subject_affine ,1 ] -t $template_to_subject_nlin \
            -o propagated_masks/$(basename ${file} .nii.gz)_mask.nii.gz -r $file --verbose -n GenericLabel
done
