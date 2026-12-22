(library (chai plugin)
  (export
    register-provider! register-tool! register-agent! register-prompt-section! register-hook!
    register-listener! register-method! set-default-settings! load-plugin

    make-agent-tool
    call-id call-name call-arguments call-argument call-session call-folder call-environment
    call-work-folder
    intend! call-lock! call-progress! ask-user! call-cancelled?

    done failed not-run unknown ending-turn
    outcome-kind outcome-content outcome-text outcome-details

    allow deny ask

    boot-id

    session-id session-folder session-present? session-setting session-status session-records
    session-last-reply
    start-session! child-session create-child-session! send-message! cancel-session!
    wait-for-session change-session-settings!
    save-branch-data! branch-data save-session-data! session-data save-shared-data! shared-data
    ask-model show-notice! tell-clients! keep-running!)
  (import (chai engine registry) (chai engine sessions) (chai engine services)
    (only (chai engine system) boot-id)))
