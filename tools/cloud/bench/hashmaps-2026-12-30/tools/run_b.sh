cd /home/user/GLP-s3; GLP_SECTIONS=SGLP bash test/run_all_tests.sh > /home/user/tmp/su_sglp.txt 2>&1; echo "exit $?" >> /home/user/tmp/su_sglp.txt; bash /home/user/tmp/cas.sh /home/user/GLP-s3
