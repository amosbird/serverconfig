const toggle = document.getElementById("toggle");
const reconnectBtn = document.getElementById("reconnect");
const dismissErrorBtn = document.getElementById("dismiss-error");
const state = document.getElementById("state");
const error = document.getElementById("error");
const list = document.getElementById("workbenches");
let automationOn = true;
let stopPending = false;
let generation = 0;
async function control(action, details = {}) {
    const current = ++generation;
    toggle.disabled = action === "stop";
    if (reconnectBtn) reconnectBtn.disabled = action === "reconnect";
    if (dismissErrorBtn) dismissErrorBtn.disabled = action === "dismiss_error";
    if (action === "start") automationOn = true;
    try {
        const response = await chrome.runtime.sendMessage({control: action, ...details});
        if (current !== generation) return;
        if (typeof response?.automation_on !== "boolean") throw new Error(response?.error || "Browser integration unavailable");
        automationOn = response.automation_on;
        stopPending = response.stop_pending === true;
        toggle.textContent = stopPending ? "Retry Stop" : automationOn ? "Stop automation" : "Start automation";
        const executorPhase = response.browser_executor?.phase;
        if (reconnectBtn) reconnectBtn.hidden = executorPhase !== "unavailable";
        state.textContent = stopPending ? "Automation off locally · Stop not saved · retry before restarting" :
            response.preference_pending ? "Automation preference pending · browser work blocked" :
            !automationOn ? "Automation off · pages remain open" :
            executorPhase === "ready" ? "Automation on · work tabs open on first navigation" :
            executorPhase === "pending" ? "Automation preference on · browser executor preparing" :
            executorPhase === "secondary" ? "Automation preference on · use the configured primary browser" :
            "Automation preference on · browser executor unavailable";
        list.replaceChildren(...response.remotes.map(remote => {
            const item = document.createElement("li");
            const status = remote.creation_unknown ?
                "Error: tab creation unknown. Inspect the partial tab; no automatic retry." :
                remote.cleanup_pending ? "Error: debugger cleanup pending" :
                !automationOn ? "Off" : remote.error ? `Error: ${remote.error}` :
                remote.active_action ? `Running ${remote.active_action}` :
                remote.agreed ? "Ready" :
                remote.connected ? "Unavailable / preparing" : "Disconnected";
            item.textContent = `${remote.display}: ${status}`;
            if (typeof remote.tab_id === "number") {
                const inspect = document.createElement("button");
                inspect.textContent = "Inspect work tab";
                inspect.addEventListener("click", () => {
                    control("focus_work_tab", {remote_key: remote.remote_key});
                });
                item.append(inspect);
            }
            if (remote.creation_unknown) {
                const recover = document.createElement("button");
                recover.textContent = "Abandon unknown preparation";
                recover.addEventListener("click", () => {
                    if (confirm("Leave all partial pages open and abandon this unknown preparation? A separate fresh preparation is allowed only while automation is on.")) {
                        control("recover", {remote_key: remote.remote_key, confirmed: true});
                    }
                });
                item.append(recover);
            }
            return item;
        }));
        error.textContent = response.error || response.browser_executor?.error || "";
        if (dismissErrorBtn) {
            dismissErrorBtn.hidden = !(response.error_dismissible === true && !response.browser_executor?.error);
        }
    } catch (failure) {
        if (current === generation) {
            error.textContent = failure.message;
            if (dismissErrorBtn) dismissErrorBtn.hidden = true;
        }
    } finally {
        if (current === generation) {
            toggle.disabled = false;
            if (reconnectBtn) reconnectBtn.disabled = false;
            if (dismissErrorBtn) dismissErrorBtn.disabled = false;
        }
    }
}
toggle.addEventListener("click", () => control(automationOn || stopPending ? "stop" : "start"));
if (reconnectBtn) reconnectBtn.addEventListener("click", () => control("reconnect"));
if (dismissErrorBtn) dismissErrorBtn.addEventListener("click", () => control("dismiss_error"));
control("status");
