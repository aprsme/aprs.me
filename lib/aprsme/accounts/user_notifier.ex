defmodule Aprsme.Accounts.UserNotifier do
  @moduledoc false
  import Swoosh.Email

  alias Aprsme.Mailer

  # Delivers the email using the application mailer.
  defp deliver(recipient, subject, body) do
    email =
      new()
      |> to(recipient)
      |> from({"Aprs", from_email()})
      |> subject(subject)
      |> text_body(body)

    with {:ok, _metadata} <- Mailer.deliver(email) do
      {:ok, email}
    end
  end

  # The sender address is configured per environment (see config/runtime.exs)
  # so that production sends from a Resend-verified domain instead of the
  # placeholder "contact@example.com", which Resend rejects.
  defp from_email do
    Application.get_env(:aprsme, :default_from_email, "noreply@aprs.me")
  end

  @doc """
  Deliver instructions to confirm account.
  """
  def deliver_confirmation_instructions(user, url) do
    deliver(user.email, "Confirmation instructions", """

    ==============================

    Hi #{user.email},

    You can confirm your account by visiting the URL below:

    #{url}

    If you didn't create an account with us, please ignore this.

    ==============================
    """)
  end

  @doc """
  Deliver instructions to reset a user password.
  """
  def deliver_reset_password_instructions(user, url) do
    deliver(user.email, "Reset password instructions", """

    ==============================

    Hi #{user.email},

    You can reset your password by visiting the URL below:

    #{url}

    If you didn't request this change, please ignore this.

    ==============================
    """)
  end

  @doc """
  Deliver instructions to update a user email.
  """
  def deliver_update_email_instructions(user, url) do
    deliver(user.email, "Update email instructions", """

    ==============================

    Hi #{user.email},

    You can change your email by visiting the URL below:

    #{url}

    If you didn't request this change, please ignore this.

    ==============================
    """)
  end

  @doc """
  Warn the account owner about a burst of failed sign-in attempts.

  Deliberately does not lock anything or ask the owner to act — the account is
  still usable. It exists so the owner can rotate a weak password if the
  attempts are not theirs.
  """
  def deliver_failed_login_alert(user) do
    deliver(user.email, "Unusual sign-in attempts", """

    ==============================

    Hi #{user.email},

    We blocked an unusual number of failed sign-in attempts for your account.

    Your account is NOT locked and no action is required. If these attempts
    weren't you, we recommend changing your password:

    https://aprs.me/users/reset_password

    If this was you, you can ignore this message.

    ==============================
    """)
  end
end
