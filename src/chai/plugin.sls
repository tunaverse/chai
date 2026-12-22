(library (chai plugin)
  (export
    register-provider! register-tool! register-agent! change-agent! define-agent change-agent register-mode!
    register-rules! register-environment! register-source! registrations register-prompt-section! register-hook!
    register-listener! register-method! set-default-settings! load-plugin

    make-agent-tool
    call-id call-name call-arguments call-argument call-session call-folder call-environment
    call-work-folder call-trait wrapped-command
    intend! call-lock! call-progress! ask-user! call-cancelled?

    done failed not-run unknown ending-turn
    outcome-kind outcome-content outcome-text outcome-details

    allow allowed-by deny ask verdict-kind verdict-text verdict-details

    boot-id

    session-id session-folder session-present? session-setting session-agent session-agents session-mode
    session-rules session-answers session-parent session-status session-records session-last-reply
    start-session! child-session create-child-session! send-message! cancel-session!
    wait-for-session change-session-settings!
    save-branch-data! branch-data save-session-data! session-data save-shared-data! shared-data
    ask! answer-to answer-approval! ask-model show-notice! tell-clients! keep-running!
    json-ref matches? condition-text)
  (import (chai engine registry) (chai engine sessions) (chai engine services)
    (only (chai engine system) boot-id) (only (chai engine json) json-ref) (chai engine patterns) (only (chai engine errors) condition-text)))
