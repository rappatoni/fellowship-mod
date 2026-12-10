#!/bin/zsh
cd /tmp/g7-fable; L=/tmp/g7-fable/logs; V=$HOME/Work/Uni/fellowship-mod-kernel/.venv
while [ ! -f $L/doneb ]; do /bin/sleep 15; done
export PATH=$HOME/.cargo/bin:/opt/homebrew/bin:$PATH ACDC_FSP=/tmp/g7-fable/wrap/fellowship/fsp PYTHONPATH=/tmp/g7-fable/site:/tmp/g7-fable
$V/bin/python $L/audit_big.py > $L/audit-big.log 2>&1
date > $L/donec
