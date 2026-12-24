(library (chai plugin)
  (export
    register-provider! register-account! register-tool! register-agent! change-agent! define-agent change-agent register-mode!
    register-rules! register-environment! register-source! registrations register-prompt-section! register-hook!
    register-listener! register-method! register-setting! set-default-settings! load-plugin load-code use-plugin without-plugin

    make-agent-tool
    call-id call-name call-arguments call-argument call-session call-folder call-environment
    call-work-folder call-trait wrapped-command
    intend! call-lock! call-progress! ask-user! ask-parent! call-cancelled? call-background! call-in-background?
    call-tool!

    done failed not-run unknown ending-turn
    outcome-kind outcome-content outcome-text outcome-details

    allow allowed-by deny ask verdict-kind verdict-text verdict-details

    boot-id

    session-id session-folder session-present? session-setting session-agent session-agents session-mode
    session-rules session-answers session-parent session-status session-records session-last-reply
    session-named session-children start-session! child-session create-child-session! send-message! cancel-session!
    wait-for-session change-session-settings!
    start-work! session-works work-output message-work! stop-work! wait-for-work plain-path
    save-secret! secret forget-secret!
    sign-in-account sign-in-show! sign-in-page! sign-in-answer sign-in-pause! sign-in-state sign-in-verifier sign-in-challenge
    save-branch-data! branch-data save-session-data! session-data save-shared-data! shared-data
    ask! answer-to answer-approval! ask-model show-notice! tell-clients! keep-running!
    json-ref matches? condition-text)
  (import (chai engine registry) (chai engine sessions) (chai engine works) (chai engine services) (chai engine secrets)
    (only (chai engine sign-ins) sign-in-account sign-in-show! sign-in-page! sign-in-answer sign-in-pause! sign-in-state sign-in-verifier
      sign-in-challenge)
    (only (chai manager) load-plugin use-plugin)
    (only (chai engine system) boot-id plain-path) (only (chai engine json) json-ref) (chai engine patterns) (only (chai engine errors) condition-text)))
