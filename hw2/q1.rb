class Person
  # Getter and setter methods for full_name and address
  attr_accessor :full_name, :address
  
  def initialize(full_name, address)
    @full_name = full_name
    @address = address
  end
  
  def to_s
    "Name: #{@full_name}, Address (PIN): #{@address}"
  end
end

class Course
  attr_accessor :course_id, :description
  
  def initialize(course_id, description)
    @course_id = course_id
    @description = description
  end
  
  def to_s
    "Course #{@course_id}: #{@description}"
  end
end

class Student < Person
  attr_accessor :roll_number, :department
  attr_reader :courses
  
  def initialize(full_name, address, roll_number, department)
    super(full_name, address)
    @roll_number = roll_number
    @department = department
    @courses = []
  end
  
  # Method to set the entire list of courses
  def courses=(course_list)
    @courses = course_list
  end
  
  # Method to add a single course to the list
  def add_course(course)
    unless @courses.any? { |c| c.course_id == course.course_id }
      @courses << course
      puts "Added #{course.description} to #{@full_name}'s courses"
    else
      puts "#{@full_name} is already enrolled in #{course.description}"
    end
  end
  
  # Method to delete a course by course_id
  def delete_course(course_id)
    course = @courses.find { |c| c.course_id == course_id }
    if course
      @courses.delete(course)
      puts "Removed #{course.description} from #{@full_name}'s courses"
    else
      puts "Course with ID #{course_id} not found in #{@full_name}'s courses"
    end
  end
  
  def to_s
    course_list = @courses.map { |c| c.description }.join(", ")
    "Student: #{@full_name}, Roll: #{@roll_number}, Dept: #{@department}, Address: #{@address}\n" +
    "  Enrolled in: #{course_list.empty? ? 'No courses' : course_list}"
  end
end

puts "="*60

course1 = Course.new("CS350", "Principles of Programming Languages")
course2 = Course.new("CS330", "Operating Systems")
course3 = Course.new("CS345", "Algorithms")
course4 = Course.new("CS425", "Computer Networks")

puts "\nCreated Courses:"
puts course1
puts course2
puts course3
puts course4

student1 = Student.new("Pragati Agrawal", 208016, 220779, "Computer Science & Engineering")
student2 = Student.new("Dhruv Gupta", 208017, 220361, "Computer Science & Engineering")

puts "\n" + "="*60
puts "Initial Students:"
puts student1
puts student2

# Enroll student1 in 3 courses (courses 1, 2, 3)
puts "\n" + "="*60
puts "Enrolling Pragati in courses..."
student1.add_course(course1)
student1.add_course(course2)
student1.add_course(course3)

# Enroll student2 in 3 courses (courses 1, 3, 4)
puts "\nEnrolling Dhruv in courses..."
student2.add_course(course1)
student2.add_course(course3)
student2.add_course(course4)

puts "\n" + "="*60
puts "Final Student Enrollments:"
puts student1
puts "\n"
puts student2

# Test delete_course method
puts "\n" + "="*60
puts "Testing delete_course method:"
student1.delete_course("CS330")  # Remove Operating Systems from Pragati
puts "\n" + student1.to_s

# Test duplicate enrollment prevention
puts "\n" + "="*60
puts "Testing duplicate enrollment prevention:"
student2.add_course(course1)  # Try to add Principles of Programming Languages again

puts "\n" + "="*60

puts "ANSWER TO PART (e):"
puts "="*60
puts <<~ANSWER
  1. Which class to modify?
     - The method should be added to the COURSE class.
     - Method signature: def enrolled_students(all_students)
  
  2. Why Course class?
     - It's more intuitive: course.enrolled_students makes semantic sense
     - The course is asking "who is enrolled in me?"
  
  3. Does this introduce redundancy/inconsistency issues?
     - YES, this introduces redundancy issue.
     - Student maintains a list of courses (@courses)
     - Course would need to maintain a list of students
     - This creates a BIDIRECTIONAL relationship that must be kept in sync
  
  4. Potential inconsistency problems:
     - If student.add_course() is called but course doesn't add the student
     - If course.add_student() is called but student doesn't add the course
     - If student.delete_course() is called but course doesn't remove the student
     - Data can become inconsistent if both sides aren't updated
  
  5. Which methods need to be modified for consistency?
     - Student.add_course() must also call course.add_student(self)
     - Student.delete_course() must also call course.remove_student(self)
     - Course.add_student() must also call student.add_course(self)
     - Course.remove_student() must also call student.delete_course(course_id)
     - We need careful implementation to avoid infinite recursion
  
  6. Better design alternatives:
     a) Keep only one-way relationship (current design is better)
        - Query by iterating through all students: more flexible, less maintenance
     
     b) Use a separate Enrollment class (best for complex systems)
        - Enrollment manages the relationship between Student and Course
        - Eliminates redundancy and inconsistency issues
        - Allows additional enrollment metadata (grade, date enrolled, etc.)
  
  7. Implementation for current design (without modifying Course class):
     - Create a helper method or use external iteration:
       def students_in_course(course_id, all_students)
         all_students.select { |s| s.courses.any? { |c| c.course_id == course_id } }
       end
ANSWER

puts "="*60
