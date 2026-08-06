/// Resume accepts the operation's declared result type, not an arbitrary value.

effect N33Read = {
    function n33_read() : Int
};

handler N33WrongResume : N33Read = {
    function n33_read() = resume("not an Int")
};
