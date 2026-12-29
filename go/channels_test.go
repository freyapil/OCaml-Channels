package channels

import (
    "testing"
    "time"
    "sync/atomic"
)

//Testing of buffered channel
func TestBuffered(t *testing.T) {
    channel := make(chan string, 2)

    // Sending two messages to the channel
    channel <- "Message 1"
    channel <- "Message 2"

    // Receiving the messages
    message1 := <-channel
    message2 := <-channel

    // Checking if messages are received in the right order
    if message1 != "Message 1" {
        t.Fatal("Wrong message")
    }

    if message2 != "Message 2" {
        t.Fatal("Wrong message")
    }

    t.Log("Test 1: Buffered channel - OK")
}

// Testing of unbuffered channel
func TestUnbuffered(t *testing.T) {
    channel := make(chan string, 0)
    var senderDone atomic.Bool

    // Sender
    go func() {
        channel <- "Hi Hi from the sender"
        senderDone.Store(true)
    }()

    time.Sleep(500 * time.Millisecond)

    // Checking if the sender is still waiting
    if senderDone.Load() == true {
        t.Fatal("Sender is not waiting")
    }

    message := <-channel

    if message != "Hi Hi from the sender" {
        t.Fatal("Wrong message")
    }

    // Waiting for the sender to finish
    for senderDone.Load() == false {
        time.Sleep(time.Millisecond)
    }

    t.Log("Test 2: Unbuffered channel - OK")
}


// Testing if the buffered channel can resive message after they are closed
func TestCloseBuffered(t *testing.T) {
    channel := make(chan string, 2)

    channel <- "Besked 1"
    channel <- "Besked 2"

    close(channel)

    // Receiving the remaining messages
    message1 := <-channel
    message2 := <-channel

    if message1 != "Besked 1" {
        t.Fatal("Wrong message")
    }

    if message2 != "Besked 2" {
        t.Fatal("Wrong message")
    }

    // Checking if the zero value is returned
    message3 := <-channel

    if message3 != "" {
        t.Fatal("Wrong zero value")
    }

    t.Log("Test 3: Close buffered channel - OK")
}


//Testing what happens if I try to receive from a closed unbuffered channel
func TestCloseUnbuffered(t *testing.T) {
    channel := make(chan string, 0)

    close(channel)

    // Checking if the correct zero value is returned
    if <-channel != "" {
        t.Fatal("Wrong zero value")
    }

    t.Log("Test 4: Close unbuffered channel - OK")
}

// Test of send after close
func testSendAfterClose(t *testing.T, capacity int) {
    channel := make(chan string, capacity)
    close(channel)

    defer func() {
        if recover() == nil {
            t.Fatal("Expected an error")
        }
    }()

    channel <- "Hej"
}

func TestSendAfterClose(t *testing.T) {
    testSendAfterClose(t, 0)
    testSendAfterClose(t, 1)

    t.Log("Test 5: Send after close - OK")
}


// Testing what happens if I try to close the channel twic
func TestCloseChannelTwice(t *testing.T) {
    channel := make(chan string, 1)

    close(channel)

    defer func() {
        if recover() == nil {
            t.Fatal("Expected an error")
        }

        t.Log("Test 6: Double close - OK")
    }()

    close(channel)
}


// Trying to send a message without having to wait
func tryToSendMessage(channel chan string, message string) bool {
    select {
    case channel <- message:
        return true
    default:
        return false
    }
}

// Testing if I can send a message without having to wait
func TestSendWithoutWaiting(t *testing.T) {
    channel := make(chan string, 1)

    // Sending the first message
    if tryToSendMessage(channel, "Besked 1") == false {
        t.Fatal("Message was not sent")
    }

    // Trying to send another message while the buffer is full
    if tryToSendMessage(channel, "Besked 2") == true {
        t.Fatal("Buffer shoult be full")
    }

    // Receiving the first message
    message := <-channel

    if message != "Besked 1" {
        t.Fatal("Wrong message")
    }

    // Trying to send the second message again
    if tryToSendMessage(channel, "Besked 2") == false {
        t.Fatal("Message was not sent")
    }

    t.Log("Test 7: Non-blocking send - OK")
}

// Trying to receive a message without waiting
func tryReceive(channel chan string) (string, bool) {
    select {
    case message := <-channel:
        return message, true
    default:
        return "", false
    }
}

//Testing what happens if I try to receive a message without waiting

func TestReceiveWithoutWaiting(t *testing.T) {
    channel := make(chan string, 1)

    // Trying to receive from empty channel
    _, received := tryReceive(channel)

    if received == true {
        t.Fatal("Channel should be empty")
    }

    channel <- "Hej"

    // Receiving the message
    message, received := tryReceive(channel)

    if received == false {
        t.Fatal("No message received")
    }

    if message != "Hej" {
        t.Fatal("Wrong message")
    }

    // Trying to receive from an empty channel again
    _, received = tryReceive(channel)

    if received == true {
        t.Fatal("Channel should be empty")
    }

    close(channel)

    // Checking if the value zero is returned
    message, received = tryReceive(channel)

    if received == false {
        t.Fatal("Receive should be possible")
    }

    if message != "" {
        t.Fatal("Wrong zero value")
    }

    t.Log("Test 8: Non-blocking receive - OK")
}

// Testing if default is executed when both the channels are empty
func TestSelectDefault(t *testing.T) {
    channel1 := make(chan string, 1)
    channel2 := make(chan string, 1)

    var result string

    select {
    case result = <-channel1:
    case result = <-channel2:
    default:
        result = "Default"
    }

    if result != "Default" {
        t.Fatal("Default was not executed")
    }

    t.Log("Test 9: Select default - OK")
}

// Testing if select chooses the channel that contains one message
func TestSelectOneChannel(t *testing.T) {
    channel1 := make(chan string, 1)
    channel2 := make(chan string, 1)

    
    channel2 <- "Besked 2"

    var result string

    select {
    case result = <-channel1:
    case result = <-channel2:
    default:
        result = "Default"
    }

    if result != "Besked 2" {
        t.Fatal("Wrong message")
    }

    t.Log("Test 10: Select one channel - OK")
}

// Testing what happens if both channels contain a message
func TestSelectMultipleChannels(t *testing.T) {
    channel1 := make(chan string, 1)
    channel2 := make(chan string, 1)

    
    channel1 <- "Besked 1"
    channel2 <- "Besked 2"

    var result string

    select {
    case result = <-channel1:
    case result = <-channel2:
    default:
        t.Fatal("Default should not be executed")
    }

    // Checking which message was received
    if result == "Besked 1" {
        if <-channel2 != "Besked 2" {
            t.Fatal("Wrong message")
        }
    } else if result == "Besked 2" {
        if <-channel1 != "Besked 1" {
            t.Fatal("Wrong message")
        }
    } else {
        t.Fatal("Wrong result")
    }

    t.Log("Test 11: Select multiple channels - OK")
}


// Testing if I can send a message by using select
func TestSelectSend(t *testing.T) {
    channel := make(chan string, 1)

    // Trying to send a message
    select {
    case channel <- "Hej":
    default:
        t.Fatal("Message was not sent")
    }

    // Receiving the message
    message := <-channel

    if message != "Hej" {
        t.Fatal("Wrong message")
    }

    t.Log("Test 12: Select send - OK")
}