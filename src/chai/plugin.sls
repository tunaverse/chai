(library (chai plugin)
  (export
    register-provider! register-tool! register-hook! register-prompt-section!
    set-default-settings! load-plugin

    make-agent-tool
    call-id call-name call-arguments call-argument call-session call-folder call-environment
    call-work-folder
    intend! call-lock! call-progress! ask-user! call-cancelled?

    done failed not-run unknown
    outcome-kind outcome-content outcome-text outcome-details

    boot-id

    allow deny ask

    session-id session-folder save-plugin-data! plugin-data
    child-session create-child-session! session-present? send-message! cancel-session!
    wait-for-session session-last-reply)
  (import (chai engine registry) (chai engine sessions) (only (chai engine system) boot-id)))
