use core::error::Error;
use core::pin::Pin;
use core::task::{Context, Poll, ready};
use core::time::Duration;

use http_body::{Body, Frame, SizeHint};
use pin_project_lite::pin_project;
use tokio::time::{Sleep, sleep};

pin_project! {
    /// Body failing with an [`std::io::Error`] of kind
    /// [`std::io::ErrorKind::TimedOut`] if its inner body sends no frame
    /// within `timeout`.
    pub struct TimeoutBody<B> {
        #[pin]
        body: B,
        timeout: Duration,
        #[pin]
        timer: Option<Sleep>,
    }
}

impl<B> TimeoutBody<B> {
    pub fn new(timeout: Duration, body: B) -> Self {
        Self {
            body,
            timeout,
            timer: None,
        }
    }
}

impl<B> Body for TimeoutBody<B>
where
    B: Body,
    B::Error: Into<Box<dyn Error + Send + Sync>>,
{
    type Data = B::Data;
    type Error = Box<dyn Error + Send + Sync>;

    fn poll_frame(
        self: Pin<&mut Self>,
        cx: &mut Context<'_>,
    ) -> Poll<Option<Result<Frame<Self::Data>, Self::Error>>> {
        let mut this = self.project();
        if let Poll::Ready(frame) = this.body.poll_frame(cx) {
            this.timer.set(None);
            return Poll::Ready(frame.map(|frame| frame.map_err(Into::into)));
        }
        if this.timer.is_none() {
            this.timer.set(Some(sleep(*this.timeout)));
        }
        if let Some(timer) = this.timer.as_mut().as_pin_mut() {
            ready!(timer.poll(cx));
        }
        this.timer.set(None);
        Poll::Ready(Some(Err(Box::new(std::io::Error::new(
            std::io::ErrorKind::TimedOut,
            "timed out waiting for a body frame",
        )))))
    }

    fn is_end_stream(&self) -> bool {
        self.body.is_end_stream()
    }

    fn size_hint(&self) -> SizeHint {
        self.body.size_hint()
    }
}
