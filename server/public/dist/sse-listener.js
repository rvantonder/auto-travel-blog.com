// Custom element for SSE (Server-Sent Events) connection
class SseListener extends HTMLElement {
    constructor() {
        super();
        this.eventSource = null;
    }

    connectedCallback() {
        const url = this.getAttribute('url');
        if (url && !this.eventSource) {
            this.connectSSE(url);
        }
    }

    disconnectedCallback() {
        if (this.eventSource) {
            this.eventSource.close();
            this.eventSource = null;
        }
    }

    static get observedAttributes() {
        return ['url'];
    }

    attributeChangedCallback(name, oldValue, newValue) {
        if (name === 'url' && newValue && newValue !== oldValue) {
            if (this.eventSource) {
                this.eventSource.close();
            }
            this.connectSSE(newValue);
        }
    }

    connectSSE(url) {
        console.log('Connecting to SSE:', url);
        this.eventSource = new EventSource(url);

        this.eventSource.onmessage = (event) => {
            console.log('SSE message received:', event.data);
            try {
                const data = JSON.parse(event.data);
                const customEvent = new CustomEvent('sse-message', {
                    detail: data,
                    bubbles: true,
                    composed: true
                });
                this.dispatchEvent(customEvent);
            } catch (e) {
                console.error('Failed to parse SSE message:', e);
            }
        };

        this.eventSource.onerror = (error) => {
            console.error('SSE error:', error);
            this.eventSource.close();
            this.eventSource = null;

            // Dispatch error event to Elm
            const errorEvent = new CustomEvent('sse-message', {
                detail: {
                    status: 'error',
                    message: 'Connection lost'
                },
                bubbles: true,
                composed: true
            });
            this.dispatchEvent(errorEvent);
        };

        this.eventSource.onopen = () => {
            console.log('SSE connection opened');
        };
    }
}

customElements.define('sse-listener', SseListener);
